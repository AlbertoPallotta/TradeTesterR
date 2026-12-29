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

# Convert to daily timeframe for strategy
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

  # Define exit signals (partial exits supported)
  price[, targetorder_long_1 := midBB]  # First target at middle band
  price[, targetorder_long_1_amount := .5]  # Close 50% of position
  price[, targetorder_long_2 := upperBB]  # Second target at upper band
  price[, targetorder_long_2_amount := 1]  # Close remaining position
  price[, CLOSE_CANDLES_SINCE_ENTRY := 10]  # Use the daily strategy clock

  # 4. Execute the strategy ----
  # Leave this section unchanged while experimenting with the rules above.
  ask <- xts(price_small[, .(Open, High, Low, Close)], order.by = price_small$date)
  bid <- ask - spread
  lower_timeframe <- mergeAskBid(ask, bid)
  dat <- merge(lower_timeframe, price[], by = "date", all.x = TRUE)

  # Run backtest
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

# Display results summary
print("Exit reasons:")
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
  # 6. SINGLE PARAMETER OPTIMIZATION ----
  print("\n========== SINGLE PARAMETER OPTIMIZATION ==========")
  initial_equity <- 100000

  # Define parameter grid
  opt_params_single <- data.table(
    stop_loss_amount = seq(500, 3000, by = 500)
  )
  print("Testing stop loss values:")
  print(opt_params_single)

  # Set optimization parameters
  optimize_on <- "net_profit"
  train_set_weeks <- 52  # Train for 52 weeks
  test_set_weeks <- 26   # Test on the next 26 weeks

  # Run optimization
  bt_test_single <- optimizeStrategy(price, opt_params_single, initial_equity,
                                     optimize_on, train_set_weeks, test_set_weeks, strategy = my_strat)

  print(paste("Single parameter optimization complete.",
              "Tested", nrow(opt_params_single), "parameter combinations."))
  # Results are stored in bt_test_single$test_results for further analysis

  # 7. MULTI-PARAMETER OPTIMIZATION ----
  print("\n========== MULTI-PARAMETER OPTIMIZATION ==========")

  # Define parameter grid
  opt_params_multi <- expand.grid(
    boll_n = seq(20, 100, by = 20),
    stop_loss_amount = seq(1000, 3000, by = 1000)
  )
  print(paste("Testing", nrow(opt_params_multi), "parameter combinations"))
  print(head(opt_params_multi, 10))

  # Run optimization with detailed results
  bt_test_multi <- optimizeStrategy(price, opt_params_multi, initial_equity,
                                    optimize_on, train_set_weeks, test_set_weeks,
                                    return_optimization_details = TRUE, strategy = my_strat)

  print(paste("Multi-parameter optimization complete.",
              "Tested", nrow(opt_params_multi), "parameter combinations."))
  # Results in bt_test_multi$test_results, optimization history in bt_test_multi$optimization_history

  # 8. VISUALIZE OPTIMIZATION RESULTS ----
  print("\n========== OPTIMIZATION VISUALIZATION ==========")

  # Get first training window results
  first_window <- bt_test_multi$optimization_history[[1]]

  # Create 3D surface and heatmap plots
  plots <- plotMultiParameter(
    first_window,
    first_window$net_profit,
    "boll_n",
    "stop_loss_amount",
    "Net Profit"
  )

  # Select a plot to view it in the console.
  plots$surface  # 3D surface plot
  plots$heatmap  # 2D heatmap

  # 9. IN-SAMPLE/OUT-OF-SAMPLE COMPARISON ----
  print("\n========== IS/OS PERFORMANCE ANALYSIS ==========")

  # Compare in-sample vs out-of-sample performance
  isos_comparison <- compareISOS(bt_test_multi)

  # Display results
  print("Summary Statistics:")
  print(isos_comparison$summary_stats)
  print("\nPerformance Comparison:")
  print(isos_comparison$performance_comparison)

  # Display diagnostic plots
  isos_comparison$plots$scatter
  isos_comparison$plots$time_series
  isos_comparison$plots$degradation
}
