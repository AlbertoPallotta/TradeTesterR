# Daily stocks | Offline first, with optional Yahoo Finance prices
# Start in a fresh R session. All bundled prices are synthetic.

library(TradeTesterR)
library(data.table)
library(xts)
library(TTR)

# 1. Set position size and spread ----
trade_size_shares <- 100
spread <- 0.02

# 2. Choose daily data ----
# Change FALSE to TRUE only when you want to request data from Yahoo Finance.
use_yahoo <- FALSE
if (use_yahoo) {
  df <- load_data_from_yahoo("AAPL", from = "2022-01-01", to = "2025-01-01")
} else {
  intraday <- readRDS(system.file("extdata", "synthetic_stock_15min.rds",
                                  package = "TradeTesterR", mustWork = TRUE))
  setorder(intraday, date)
  df <- intraday[, .(Open = first(Open), High = max(High), Low = min(Low),
                     Close = last(Close), Volume = sum(Volume)),
                 by = .(open_time = as.POSIXct(as.Date(date, tz = "UTC"), tz = "UTC"))]
}

# Midnight labels identify trading dates. We use OHLC without mixing in Adjusted.
price <- df[, .(date = open_time, Open, High, Low, Close)]
setkey(price, date)
ask <- xts(price[, .(Open, High, Low, Close)], order.by = price$date)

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

  # A one-dollar move on 100 shares changes P&L by 100 dollars.
  price[BuySignal == TRUE, OrderSize := trade_size_shares]

  # 4. Execute the strategy ----
  # One execution bar per date. The daily range cannot tell us the intraday path.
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
