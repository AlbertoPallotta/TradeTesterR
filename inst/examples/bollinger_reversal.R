# Futures | Two-sided Bollinger band reversal signals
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
my_strat <- function(price, boll_n = 20) {

  # Compare both closes with the band calculated at today's close.
  bands <- BBands(price[, .(High, Low, Close)], n = boll_n, sd = 2)
  price[, lowerBB := bands[, "dn"]]
  price[, upperBB := bands[, "up"]]
  price[, PrevClose := shift(Close)]

  price[, BuySignal := Close <= lowerBB & PrevClose > lowerBB]
  price[, SellSignal := Close >= upperBB & PrevClose < upperBB]
  price[Close > upperBB, exit_long := 1]
  price[Close < lowerBB, exit_short := 1]

  # Use one opening reference for both sides in this lesson.
  # The ask-derived NextOpen does not charge a spread on a short sale.
  price[, NextOpenTime := shift(date, type = "lead")]
  price[, NextOpen := shift(Open, type = "lead")]
  price[, EntryTime := NextOpenTime]
  price[BuySignal == TRUE, EntryType := "Market"]
  price[BuySignal == TRUE, EntryPrice := NextOpen]
  price[BuySignal == TRUE, OrderSize := trade_size_contracts * futures_multiplier]
  price[SellSignal == TRUE, EntryType := "Market"]
  price[SellSignal == TRUE, EntryPrice := NextOpen]
  price[SellSignal == TRUE, OrderSize := -trade_size_contracts * futures_multiplier]

  # 4. Execute the strategy ----
  # The opposite band triggers a scheduled exit at the next opening.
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
