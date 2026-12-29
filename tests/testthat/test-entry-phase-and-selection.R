library(data.table)

t0 <- as.POSIXct("2024-01-01 10:00:00", tz="UTC")
bars <- function(bid, spread=0) {
  data.table(date=t0+(seq_along(bid)-1), OrderSize=0,
             Open.a=bid+spread, High.a=bid+spread, Low.a=bid+spread, Close.a=bid+spread,
             Open.b=bid, High.b=bid, Low.b=bid, Close.b=bid)
}
ledger <- function(d) backtest(d, verbose=FALSE)$results

test_that("extra columns and future quotes cannot change a default market fill", {
  for (side in c(1,-1)) for (later in c(-5,-15)) {
    d <- bars(100 + side*c(0,5,later,0))
    d[1, OrderSize:=side]
    plain <- ledger(d)
    d[, at:=3L]
    r <- ledger(d)
    expect_equal(r$EntryTime, t0+1)
    expect_equal(r$EntryPrice, 100+side*5)
    expect_equal(r$Returns, -5)
    expect_equal(r$EntryPrice, plain$EntryPrice)
    expect_equal(r$at, 3L)
  }
  d <- bars(c(100,105,95))
  d[, at:=3L]
  d[1, OrderSize:=1]
  expect_equal(ledger(d)$Returns, -10)
})

test_that("opening fills use the execution row even with like-named columns", {
  for (side in c(1,-1)) for (kind in c("Stop","Limit")) {
    d <- bars(100 + side*c(0,5,-15,0), spread=0.5)
    threshold <- 100 + side*if (kind=="Limit") 6 else 4
    d[, `:=`(at=3L, fill=3L, hi=3L)]
    d[1, `:=`(OrderSize=side, EntryTime=t0+1, EntryType=kind, EntryPrice=threshold)]
    b <- backtest(d, verbose=FALSE)
    expect_equal(b$orders$EntryPrice, threshold)
    expect_equal(b$results$EntryTime, t0+1)
    expect_equal(b$results$EntryPrice, if (side==1) 105.5 else 95)
    expect_equal(b$results$Returns, -5.5)
  }
})

test_that("a missed opening exit leaves the same column available for a later sale", {
  for (side in c(1,-1)) {
    d <- bars(100 + side*c(0,0,-8))
    d[1, `:=`(OrderSize=side, EntryTime=t0+1, EntryPrice=100-5*side, EntryType="Limit")]
    if (side==1) d[2, `:=`(Low.a=94, Low.b=94)] else d[2, `:=`(High.a=106, High.b=106)]
    exit_col <- if (side==1) "exit_long" else "exit_short"
    d[2, `:=`(NextOpenTime=date, NextOpen=100)]
    set(d, i=2L, j=exit_col, value=1)
    r <- ledger(d)
    expect_equal(r$EntryPrice, 100-5*side)
    expect_equal(r$ExitTime, t0+3)
    expect_equal(r$Returns, -3)
    d[3, `:=`(NextOpenTime=date, NextOpen=Open.b)]
    set(d, i=3L, j=exit_col, value=1)
    later <- ledger(d)
    expect_equal(later$ExitTime, t0+2)
    expect_equal(later$Returns, -3)
  }
})

test_that("scheduled openings distinguish stop touches, opening fills and held positions", {
  for (side in c(1,-1)) {
    d <- bars(100 + side*c(0,0,6,8))
    d[1, `:=`(OrderSize=side, EntryTime=t0+1, EntryPrice=100+5*side, EntryType="Stop")]
    d[2, `:=`(NextOpenTime=date, NextOpen=100)]
    if (side==1) d[2, `:=`(High.a=106, High.b=106, exit_long=1)] else
      d[2, `:=`(Low.a=94, Low.b=94, exit_short=1)]
    expect_equal(ledger(d)$Returns, 3)
    for (offset in 0:1) {
      d[1, `:=`(EntryTime=t0+offset, EntryType="Market", EntryPrice=100)]
      r <- ledger(d)
      expect_equal(r$ExitTime, t0+1)
      expect_equal(r$Returns, 0)
    }
  }
})

test_that("both reports identify undefined overrides and retain all valid windows", {
  scores <- data.table(model=c("net","ratio"), net_profit=c(10,6), profit_factor=c(3,4),
                       sharpe=c(1,2), sortino=c(2,1))
  obj <- list(optimization_history=list("2024-01-01"=scores,
                                        "2024-01-08"=copy(scores)[, sortino:=NA_real_]),
              test_results=rep(list(list(results=data.table(Order_ID=1, Returns=6))),2),
              test_metrics=rep(list(data.table(net_profit=6, profit_factor=Inf, sharpe=1, sortino=2)),2),
              optimize_on="profit_factor", selected_rows=c(2L,2L),
              windows=data.table(train_start=as.Date(t0)+c(-7,0), train_end=as.Date(t0)+c(0,7),
                                 test_start=as.Date(t0)+c(0,7), test_end=as.Date(t0)+c(7,14)))
  for (report in list(compareISOS, analyzeParameterStability)) {
    expect_error(report(obj, "sortino"), "No defined.*sortino.*2024-01-08")
    expect_error(report(obj, "bad_metric"), "absent.*bad_metric.*2024-01-01")
  }
  obj$optimization_history[[2]][, sortino:=c(1,2)]
  s <- analyzeParameterStability(obj, "sortino")
  expect_equal(s$summary$n_windows, 2)
  expect_equal(s$selected_parameters$model, c("net","ratio"))
  expect_equal(compareISOS(obj, "sortino")$performance_comparison$IS_NetProfit, c(10,6))
  obj$optimization_history[[1]][, profit_factor:=Inf]
  obj$optimization_history[[2]][2, profit_factor:=Inf]
  expect_equal(analyzeParameterStability(obj)$selected_parameters$model, c("ratio","ratio"))
  expect_equal(compareISOS(obj)$performance_comparison$IS_NetProfit, c(6,6))
  expect_equal(analyzeParameterStability(obj, "profit_factor")$selected_parameters$model, c("net","ratio"))
  expect_equal(compareISOS(obj, "profit_factor")$performance_comparison$IS_NetProfit, c(10,6))
})
