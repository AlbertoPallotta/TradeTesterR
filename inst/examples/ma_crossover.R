# Futures | Daily crossover, trade report and equity curve
# Start in a fresh R session. All bundled prices are synthetic.

library(TradeTesterR)
library(data.table)
library(xts)
library(TTR)

# 1. Set position size and spread ----
trade_size_contracts <- 4
futures_multiplier   <- 50
spread <- 0.04
initial_equity <- 10000  # Starting capital for the report and chart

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
my_strat <- function(price, fast_period = 20, slow_period = 50,
                     stop_loss_pct = 2) {

  # Indicators at the daily close
  price[, FastMA := SMA(Close, n = fast_period)]
  price[, SlowMA := SMA(Close, n = slow_period)]
  price[, PrevFastMA := shift(FastMA, type = "lag")]
  price[, PrevSlowMA := shift(SlowMA, type = "lag")]

  # Buy on a cross above. Exit on a cross below.
  price[, BuySignal := FastMA > SlowMA & PrevFastMA <= PrevSlowMA]
  price[FastMA < SlowMA & PrevFastMA >= PrevSlowMA, exit_long := 1]

  # Activate the order at the next daily opening.
  price[, NextOpenTime := shift(date, type = "lead")]
  price[, NextOpen := shift(Open, type = "lead")]
  price[, EntryTime := NextOpenTime]

  # Market entry and protective stop
  price[BuySignal == TRUE, EntryType := "Market"]
  price[BuySignal == TRUE, EntryPrice := NextOpen]
  price[BuySignal == TRUE, StopLoss := NextOpen * (1 - stop_loss_pct / 100)]

  # Four contracts at 50 per point give 200 per point in total.
  price[BuySignal == TRUE, OrderSize := trade_size_contracts * futures_multiplier]

  # 4. Execute the strategy ----
  # Scheduled exits use NextOpen. Long stops use the bid.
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

print(analyze_performance(bt, initial_equity = initial_equity))
equity_chart <- plotEquityCurve(bt, initial_equity = initial_equity)
if (interactive()) print(equity_chart)
