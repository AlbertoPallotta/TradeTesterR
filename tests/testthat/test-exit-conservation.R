# Regression tests for the v0.1.1 partial-exit ledger fix.
# The same two strategy rules now run on the bundled synthetic bars.

library(data.table)
library(xts)
library(TTR)

make_prices <- function() {
  df <- readRDS(system.file("extdata", "synthetic_oil_futures_15min.rds",
                            package="TradeTesterR", mustWork=TRUE))
  price_small <- df[, .(date, Open, High, Low, Close)]
  setkey(price_small, date)
  px <- to.period(xts(price_small[, .(Open, High, Low, Close)],
                      order.by = price_small$date),
                  period = "days", k = 1, indexAt = "startof",
                  name = NULL, drop.time = FALSE)
  price <- data.table(date = index(px), coredata(px))
  setkey(price, date)
  list(df = df, price_small = price_small, price = price)
}

run_boilerplate <- function() {
  d <- make_prices(); df <- d$df; price_small <- d$price_small; price <- d$price
  spread <- 0.04; tsc <- 4; fm <- 50
  price[, NextOpenTime := shift(date, 1, type = "lead")]
  price[, NextOpen := shift(Open, 1, type = "lead")]
  b <- BBands(price[, .(High, Low, Close)], n = 20, sd = 2)
  price[, upperBB := b[, "up"]]; price[, lowerBB := b[, "dn"]]; price[, midBB := b[, "mavg"]]
  price[, PrevClose := shift(Close, 1, type = "lag")]
  price[, BuySignal := Close <= lowerBB & PrevClose > lowerBB]
  price[BuySignal == TRUE, `:=`(EntryPrice = NextOpen, EntryType = "Market",
        StopLoss = NextOpen - (2000 / (tsc * fm)))]
  price[, targetorder_long_1 := midBB];  price[, targetorder_long_1_amount := 0.5]
  price[, targetorder_long_2 := upperBB]; price[, targetorder_long_2_amount := 1]
  price[, CLOSE_CANDLES_SINCE_ENTRY := 10]
  price[BuySignal == TRUE, OrderSize := fm * tsc]
  setorder(price, date); price[, EntryTime := shift(date, 1, type = "lead")]
  ask <- xts(price_small[, .(Open, High, Low, Close)], order.by = price_small$date)
  dat <- merge(mergeAskBid(ask, ask - spread), price[], by = "date", all.x = TRUE)
  backtest(dat, exit_fun = exit_TP_SL_signal, AddToPosition = FALSE,
           CloseTradeOnOppositeSignal = FALSE, verbose = FALSE,
           TradeTimeLimit = lubridate::weeks(100000))$results
}

run_stop_bracket <- function() {
  d <- make_prices(); df <- d$df; price_small <- d$price_small; price <- d$price
  spread <- 0.04; tsc <- 4; fm <- 50
  price[, NextOpenTime := shift(date, 1, type = "lead")]
  price[, NextOpen := shift(Open, 1, type = "lead")]
  b <- BBands(price[, .(High, Low, Close)], n = 20, sd = 2)
  price[, upperBB := b[, "up"]]; price[, lowerBB := b[, "dn"]]
  price[, PrevLowerBB := shift(lowerBB, 1, type = "lag")]
  price[, SellSignal := TRUE]
  price[SellSignal == TRUE, `:=`(EntryPrice = PrevLowerBB, EntryType = "Stop",
        StopLoss = PrevLowerBB + (2000 / (tsc * fm)),
        TakeProfit = PrevLowerBB - (2000 / (tsc * fm)),
        CLOSE_CANDLES_SINCE_ENTRY = 5, OrderSize = -fm * tsc)]
  setorder(price, date); price[, EntryTime := shift(date, 1, type = "lead")]
  ask <- xts(price_small[, .(Open, High, Low, Close)], order.by = price_small$date)
  dat <- merge(mergeAskBid(ask, ask - spread), price[], by = "date", all.x = TRUE)
  backtest(dat, exit_fun = exit_TP_SL_signal, AddToPosition = FALSE,
           CloseTradeOnOppositeSignal = FALSE, verbose = FALSE,
           TradeTimeLimit = lubridate::weeks(100000))$results
}

test_that("partial-exit trades conserve position size (the v0.1.1 fix)", {
  res <- run_boilerplate()
  viol <- res[, .(exited = sum(abs(ExitAmount)),
                  entered = first(abs(OrderSize))), by = Order_ID][exited != entered]
  expect_equal(nrow(viol), 0)
  expect_true(all(res[, .(f = last(CurrentPosSize)), by = Order_ID]$f == 0))
})

test_that("boilerplate retains its trades with audited protective opening prices", {
  res <- run_boilerplate()
  expect_equal(nrow(res), 28)
  expect_equal(uniqueN(res$Order_ID), 20)
  expect_equal(sum(res$Returns), -4759.7710705867812, tolerance=1e-8)
  expect_equal(sum(res$ExitReason == "Candle time limit"), 15)
  stops <- res[ExitReason=="StopLoss"]
  quotes <- make_prices()$price_small
  expect_equal(nrow(stops), 3)
  expect_equal(stops$ExitPrice, pmin(stops$StopLoss, quotes$Open[match(stops$ExitTime,quotes$date)] - 0.04))
})

test_that("chronological next-bar stop entries conserve size and use ask terminal closes", {
  res <- run_stop_bracket()
  expect_equal(uniqueN(res$Order_ID), nrow(res))          # one leg per trade
  expect_equal(uniqueN(res$Order_ID), 48)
  timed <- res[ExitReason=="Candle time limit"]
  expect_equal(nrow(timed), 43)
  quotes <- make_prices()$price_small
  expect_equal(timed$ExitPrice, quotes$Close[match(timed$ExitTime-900,quotes$date)])
  expect_equal(sum(res$Returns), -2175.7788814559053, tolerance=1e-8)
  viol <- res[, .(exited = sum(abs(ExitAmount)),
                  entered = first(abs(OrderSize))), by = Order_ID][exited != entered]
  expect_equal(nrow(viol), 0)
})
