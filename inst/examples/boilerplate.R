# Futures | Band entries, partial exits and optional walk-forward analysis
# Start in a fresh session. The grid runs only if you request it below.
library(TradeTesterR)
library(quantmod)
library(data.table)
library(lubridate)
library(xts)

# 1. Choose the size and spread (edit here) ----
trade_size_contracts <- 4
futures_multiplier <- 50
spread <- 0.04

# 2. Prepare the two timeframes ----
df <- readRDS(system.file("extdata", "synthetic_oil_futures_15min.rds",
                          package = "TradeTesterR", mustWork = TRUE))
price_small <- df[, .(date, Open, High, Low, Close)]
setkey(price_small, date)
# Convert smaller timeframe to larger (daily in this case)
price_xts <- xts(price_small[, .(Open, High, Low, Close)], order.by = price_small$date)
price_xts <- to.period(price_xts, period = "days", k = 1, indexAt = "startof", name = NULL, drop.time = FALSE)
price <- data.table(date = index(price_xts), coredata(price_xts))
setkey(price, date)

# 3. Write the strategy (edit here) ----
my_strat <- function(price, stop_loss_amount = 2000, boll_n = 20) {

  # Indicators
  boll <- BBands(price[, .(High, Low, Close)], n = boll_n, sd = 2)
  price[, upperBB := boll[, "up"]]
  price[, lowerBB := boll[, "dn"]]
  price[, midBB := boll[, "mavg"]]
  price[, PrevClose := shift(Close)]

  # Buy on a close through the lower band.
  price[, BuySignal := Close <= lowerBB & PrevClose > lowerBB]
  price[, NextOpenTime := shift(date, type = "lead")]
  price[, NextOpen := shift(Open, type = "lead")]
  price[, EntryTime := NextOpenTime]
  price[BuySignal == TRUE, EntryPrice := NextOpen]
  price[BuySignal == TRUE, EntryType := "Market"]
  price[BuySignal == TRUE, OrderSize := trade_size_contracts * futures_multiplier]

  # The stop amount covers the whole position. Divide once to get points.
  price[BuySignal == TRUE, StopLoss := EntryPrice - stop_loss_amount / OrderSize]

  # The first target sells half. A later second target sells the balance.
  price[, targetorder_long_1 := midBB]
  price[, targetorder_long_1_amount := .5]
  price[, targetorder_long_2 := upperBB]
  price[, targetorder_long_2_amount := 1]
  price[, CLOSE_CANDLES_SINCE_ENTRY := 10]

  # 4. Execute the strategy ----
  # Leave this section unchanged while experimenting with the rules above.
  ask <- xts(price_small[, .(Open, High, Low, Close)], order.by = price_small$date)
  bid <- ask - spread

  # Create a data.table from the ask/bid prices
  lower_timeframe <- mergeAskBid(ask, bid)

  dat <- merge(lower_timeframe, price[], by = "date", all.x = TRUE)

  # The default exit function handles the fixed stop, numbered targets
  # and time limit. Inspect ?exit_TP_SL_signal for their timing.

  # Backtest
  bt <- backtest(dat,
                 exit_fun=exit_TP_SL_signal,
                 AddToPosition = FALSE,
                 CloseTradeOnOppositeSignal = FALSE,
                 verbose=FALSE,
                 TradeTimeLimit = lubridate::weeks(100000))
  return(bt)
}

# 5. Run the base strategy ----
base_price <- copy(price)
bt <- my_strat(base_price)
res <- bt$results
print(table(res$ExitReason))
# The row selector shows one exit leg. Inspect all legs of the first trade.
print(res[Order_ID == Order_ID[1L], .(ExitTime, ExitAmount, CurrentPosSize, Returns)])
cash_chart <- plotCumReturns(bt)
first_exit <- plotSingleTrade(bt, base_price, trade_num = 1,
                              indicators = c("upperBB", "lowerBB", "midBB"))
if (interactive()) {
  print(cash_chart)
  print(first_exit)
}
print(paste("Base strategy P&L", round(sum(res$Returns), 4)))

# Set options(TradeTesterR.run_grids = TRUE) before sourcing to run both grids.
if (isTRUE(getOption("TradeTesterR.run_grids"))) {
  # 6. Single Parameter Optimization (Stop Loss Only)
  initial_equity <- 100000

  opt_params_single <- data.table(
    stop_loss_amount = seq(100, 600, by = 100)
  )
  print("Single parameter optimization grid:")
  print(opt_params_single)

  # Run optimization
  optimize_on <- "net_profit"
  train_set_weeks <- 52
  test_set_weeks <- 26

  bt_test <- optimizeStrategy(price, opt_params_single, initial_equity,
                              optimize_on, train_set_weeks, test_set_weeks, strategy = my_strat)

  # 7. Analyze single parameter results
  results_single <- rbindlist(lapply(bt_test$test_results, function(x) x$results))
  plotCumReturns(list(results = results_single))

  # 8. Multi-Parameter Optimization parameters
  opt_params_multi <- expand.grid(
    boll_n = seq(20, 100, by = 10),
    stop_loss_amount = seq(1000, 4000, by = 1000)
  )
  print("Multi-parameter optimization grid:")
  print(paste("Total parameter combinations:", nrow(opt_params_multi)))
  print(head(opt_params_multi, 10))

  bt_test <- optimizeStrategy(price, opt_params_multi, initial_equity,
                              optimize_on, train_set_weeks, test_set_weeks,
                              return_optimization_details = TRUE, strategy = my_strat)

  first_window <- bt_test$optimization_history[[1]]
  # Create a surface plot and a heatmap
  plots <- plotMultiParameter(
    first_window,
    first_window$net_profit,
    "boll_n",
    "stop_loss_amount",
    "Net Profit"
  )

  # Inspect the plots in RStudio
  plots$surface  # 3D surface plot
  plots$heatmap  # 2D heatmap

  # Run the IS/OS comparison
  isos_comparison <- compareISOS(bt_test)

  # View results
  print(isos_comparison$summary_stats)
  print(isos_comparison$performance_comparison)

  # View plots
  isos_comparison$plots$scatter
  isos_comparison$plots$time_series
  isos_comparison$plots$degradation
}
