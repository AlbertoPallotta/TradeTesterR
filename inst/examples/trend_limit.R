# Futures | Trend filter and previous-range limit orders
# Start in a fresh R session. All bundled prices are synthetic.

library(TradeTesterR)
library(data.table)
library(xts)
library(TTR)

# 1. Set position size and spread ----
trade_size_contracts <- 4
futures_multiplier   <- 50
spread <- 0.04

# 2. Prepare the two timeframes ----
# Keep the prices and their timestamps together when sorting.
df <- readRDS(system.file("extdata", "synthetic_oil_futures_15min.rds",
                          package = "TradeTesterR", mustWork = TRUE))
price_small <- df[, .(date, Open, High, Low, Close)]
setkey(price_small, date)

ask <- xts(price_small[, .(Open, High, Low, Close)], order.by = price_small$date)
daily <- to.period(ask, period = "days", k = 1, indexAt = "startof",
                   name = NULL, drop.time = FALSE)
price <- data.table(date = index(daily), coredata(daily))
setkey(price, date)

# 3. Write the rules ----
my_strat <- function(price, boll_n = 20, ema_period = 20, stop_loss_amount = 2000) {

  # Yesterday's range supplies the limits. Today's close selects a direction.
  price[, PrevLow := shift(Low)]
  price[, PrevHigh := shift(High)]
  price[, Trend := EMA(Close, n = ema_period)]
  bands <- BBands(price[, .(High, Low, Close)], n = boll_n, sd = 2)
  price[, upperBB := bands[, "up"]]
  price[, lowerBB := bands[, "dn"]]

  price[, BuySignal := Close > Trend]
  price[, SellSignal := Close < Trend]
  price[Close > upperBB, exit_long := 1]
  price[Close < lowerBB, exit_short := 1]

  # Each limit is eligible for the next observed strategy session.
  price[, NextOpenTime := shift(date, type = "lead")]
  price[, NextOpen := shift(Open, type = "lead")]
  price[, EntryTime := NextOpenTime]
  price[BuySignal == TRUE, EntryType := "Limit"]
  price[BuySignal == TRUE, EntryPrice := PrevLow]
  price[BuySignal == TRUE, OrderSize := trade_size_contracts * futures_multiplier]
  price[SellSignal == TRUE, EntryType := "Limit"]
  price[SellSignal == TRUE, EntryPrice := PrevHigh]
  price[SellSignal == TRUE, OrderSize := -trade_size_contracts * futures_multiplier]

  # Only longs have a fixed stop in this rule. The budget covers all contracts.
  price[BuySignal == TRUE, StopLoss := PrevLow - stop_loss_amount / OrderSize]

  # 4. Execute the strategy ----
  # Scheduled exits use NextOpen from the ask series. Stops on longs use bids.
  bid <- ask - spread
  dat <- merge(mergeAskBid(ask, bid), price, by = "date", all.x = TRUE)

  backtest(dat,
           exit_fun = exit_TP_SL_signal,
           AddToPosition = FALSE,
           CloseTradeOnOppositeSignal = FALSE,
           verbose = FALSE,
           TradeTimeLimit = lubridate::weeks(100000))
}

# 5. Run and inspect ----
bt  <- my_strat(price)
res <- bt$results

print(table(res$ExitReason))
print(round(sum(res$Returns), 2))

# Compare submitted orders with fills on each side.
print(table(bt$orders$Side, bt$orders$Disposition))
