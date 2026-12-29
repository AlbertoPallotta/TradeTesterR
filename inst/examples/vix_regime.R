# Sizing from a fictional volatility index, separate from the price series.
# A reading in (0, 15] gives 1.5 times base size, (15, 25] gives base
# size and (25, 100] gives 0.3 times base size. No market data is requested.

library(TradeTesterR)
library(quantmod)
library(data.table)
library(lubridate)
library(xts)

# Parameters --------------------------------------------------------------
trade_size_contracts <- 4
futures_multiplier   <- 50
spread               <- 0.04

# Data ---------------------------------------------------------------------
df <- readRDS(system.file("extdata", "synthetic_oil_futures_15min.rds",
                          package = "TradeTesterR", mustWork = TRUE))
price_small <- df[, .(date, Open, High, Low, Close)]
setkey(price_small, date)
price_xts <- to.period(xts(price_small[, .(Open, High, Low, Close)],
                           order.by = price_small$date),
                       period = "days", k = 1, indexAt = "startof",
                       name = NULL, drop.time = FALSE)
price <- data.table(date = index(price_xts), coredata(price_xts))
setkey(price, date)

# The synthetic session closes at 23:00 UTC. A reading is released at
# 21:00 UTC on most days. Missing releases carry the last known value.
releases <- data.table(AvailableAt = price$date + 21 * 3600,
                       VolIndex = round(20 + 9 * sin(seq_len(nrow(price)) / 7), 2))
releases <- releases[seq_len(.N) %% 11 != 1]
price[, DecisionTime := date + 23 * 3600]
price[, VolIndex := releases[price, on = .(AvailableAt = DecisionTime),
                            roll = TRUE, x.VolIndex]]

# Strategy -----------------------------------------------------------------
my_strat <- function(price, RSI_threshold = 30) {

  price[, NextOpenTime := shift(date, n = 1, type = "lead")]
  price[, NextOpen     := shift(Open, n = 1, type = "lead")]

  boll <- BBands(price[, .(High, Low, Close)], n = 20, sd = 2)
  price[, upperBB := boll[, "up"]]
  price[, lowerBB := boll[, "dn"]]
  price[, midBB   := boll[, "mavg"]]
  price[, RSI := RSI(price[, Close], n = 14, maType = "SMA")]
  price[, PrevClose := shift(Close, n = 1, type = "lag")]

  # Entries: Bollinger touch with RSI confirmation, both sides.
  # Use only readings released by the decision. Before the first, skip entry.
  price[, BuySignal := !is.na(VolIndex) & Close <= lowerBB & PrevClose > lowerBB & RSI <= RSI_threshold]
  price[, SellSignal := !is.na(VolIndex) & Close >= upperBB & PrevClose < upperBB & RSI >= (100 - RSI_threshold)]
  price[BuySignal == TRUE,  `:=`(EntryPrice = NextOpen, EntryType = "Market")]
  price[SellSignal == TRUE, `:=`(EntryPrice = NextOpen, EntryType = "Market")]

  # STAGE 1: base position size
  price[BuySignal == TRUE,  OrderSize :=  futures_multiplier * trade_size_contracts]
  price[SellSignal == TRUE, OrderSize := -1 * futures_multiplier * trade_size_contracts]

  # STAGE 2: regime-based scaling
  price[, MarketRegime := cut(VolIndex,
                              breaks = c(0, 15, 25, 100),
                              labels = c("Low Vol", "Normal", "High Vol"))]
  price[BuySignal == TRUE  & MarketRegime == "Low Vol",  OrderSize := OrderSize * 1.5]
  price[SellSignal == TRUE & MarketRegime == "Low Vol",  OrderSize := OrderSize * 1.5]
  price[BuySignal == TRUE  & MarketRegime == "High Vol", OrderSize := OrderSize * 0.3]
  price[SellSignal == TRUE & MarketRegime == "High Vol", OrderSize := OrderSize * 0.3]
  # "Normal" keeps the x1.0 base

  # Exits: mid-band target, a dollar-coherent stop (distance = $2,000/size),
  # 10-bar limit
  price[Close >= midBB, exit_long  := 1]
  price[Close <= midBB, exit_short := 1]
  price[BuySignal == TRUE,  StopLoss := EntryPrice - 2000 / abs(OrderSize)]
  price[SellSignal == TRUE, StopLoss := EntryPrice + 2000 / abs(OrderSize)]
  price[, CLOSE_CANDLES_SINCE_ENTRY := 10]

  # Entry time and execution feed
  setorder(price, date)
  price[, EntryTime := shift(date, 1, type = "lead")]
  ask <- xts(price_small[, .(Open, High, Low, Close)], order.by = price_small$date)
  bid <- ask - spread
  dat <- merge(mergeAskBid(ask, bid), price[], by = "date", all.x = TRUE)

  backtest(dat,
           exit_fun = exit_TP_SL_signal,
           AddToPosition = FALSE,
           CloseTradeOnOppositeSignal = FALSE,
           verbose = FALSE,
           TradeTimeLimit = lubridate::weeks(100000))
}

# Run and inspect ----------------------------------------------------------
bt  <- my_strat(price)
res <- bt$results

table(res$ExitReason)
cat("trades:", uniqueN(res$Order_ID),
    "| net P&L:", round(sum(res$Returns), 2), "\n")

# Average size by regime, the sizes actually traded, and how
# the sample splits across regimes
price[BuySignal == TRUE | SellSignal == TRUE,
      .(AvgSize = mean(abs(OrderSize)), Signals = .N),
      by = MarketRegime][order(MarketRegime)]
res[, table(abs(OrderSize))]
price[!is.na(MarketRegime), round(100 * prop.table(table(MarketRegime)), 1)]
