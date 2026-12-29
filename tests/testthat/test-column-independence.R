library(data.table)

origin <- as.POSIXct("2024-01-01", tz="UTC")
quotes <- function(seconds, bid, spread=0) {
  data.table(date=origin+seconds, OrderSize=0,
             Open.a=bid+spread, High.a=bid+spread, Low.a=bid+spread, Close.a=bid+spread,
             Open.b=bid, High.b=bid, Low.b=bid, Close.b=bid)
}

test_that("a column name cannot change the exit quote, time, reason or input table", {
  for (side in c(1,-1)) {
    d <- quotes(0:2, c(99,100,105), 2)
    d[1, OrderSize:=side]
    d[, `:=`(mid_quote=(Open.a+Open.b)/2, stamp=date, note=1L)]
    for (field in c("plain","price","when","terminal_reason","exit","this.entry")) {
      x <- copy(d)
      if (field=="price") setnames(x,"mid_quote",field)
      if (field=="when") setnames(x,"stamp",field)
      if (field %in% c("terminal_reason","exit","this.entry")) setnames(x,"note",field)
      original <- copy(x)
      r <- backtest(x,verbose=FALSE)$results
      expect_identical(x, original)
      expect_equal(r$ExitTime, origin+3)
      expect_equal(r$ExitReason, "End of data")
      expect_equal(r$ExitPrice, 106-side)
      expect_equal(r$Returns, 5*side-2)
      if (field!="plain") expect_equal(r[[field]], x[[field]][1])
    }
  }
})

test_that("candidate and remaining legs use their own amounts and closing quotes", {
  d <- quotes(0:3, c(100,110,120,90))
  d[1, `:=`(OrderSize=2, EntryTime=date)]
  d[2:3, `:=`(NextOpenTime=date, NextOpen=Open.b)]
  d[2, exit_long:=0.5]
  d[3, exit_long_2:=0.5]
  d[, `:=`(j=1L, c=1L, row=1L, remaining=10, amount=10, price=101, when=date)]
  r <- backtest(d,verbose=FALSE)$results
  expect_equal(r$ExitTime, origin+c(1,2,4))
  expect_equal(r$ExitAmount, c(-1,-0.5,-0.5))
  expect_equal(r$CurrentPosSize, c(1,0.5,0))
  expect_equal(r$Returns, c(10,10,-5))
  for (side in c(1,-1)) {
    d <- quotes(0:4, 100+side*c(0,0,0,10,10), 1)
    d[1, `:=`(OrderSize=side*2, EntryTime=date)]
    d[2, `:=`(NextOpenTime=origin+3, NextOpen=if(side==1) 110 else 91)]
    set(d, 2L, if(side==1) "exit_long" else "exit_short", 0.5)
    d[, `:=`(amount=10, remaining=10, price=100, when=date)]
    for (cut in c(3,3.5,4)) {
      r <- backtest(d, TradeTimeLimit=3, end_time=origin+cut, verbose=FALSE)$results
      expect_equal(r$Returns, if(cut==4) c(9,9) else -2)
      expect_true(all(r$ExitTime==origin+3))
      expect_equal(sum(r$ExitAmount), -2*side)
    }
  }
})

test_that("daily cash and completions use the requested reporting dates", {
  day <- as.Date(origin)
  d <- data.table(Order_ID=1:2, EntryTime=origin+c(0,86400), ExitTime=origin+c(1,86401),
                  Returns=c(10,-20), start=day, end=day+1, res=1L, in_window=TRUE)
  for (j in 0:1) {
    m <- analyze_performance(list(results=d), initial_equity=100, start=day+j, end=day+j)
    expect_equal(m$total_pnl, d$Returns[j+1])
    expect_equal(m$n_trades, 1)
    expect_equal(m$total_return, d$Returns[j+1]/100)
  }
  d[, `:=`(Order_ID=1, CurrentPosSize=c(1,0))]
  expect_equal(analyze_performance(list(results=d),end=day)$n_trades, 0)
  expect_equal(analyze_performance(list(results=d),start=day+1)$n_trades, 1)
})

test_that("walk-forward callbacks receive only the correct half-open windows", {
  week <- 7*86400
  seconds <- c(0:99,week+0:99)
  bids <- rep(100,200)
  bids[c(100,101,200)] <- c(102,170,106)
  d <- quotes(seconds,bids)
  d[99, `:=`(Close.a=98,Close.b=98,Low.a=98,Low.b=98)]
  d[, `:=`(Open=Open.b, High=High.b, Low=Low.b, Close=Close.b, Volume=10)]
  strategy <- function(x,side) {
    end <- attr(x,"execution_end")
    expect_equal(x$date, end-week+0:99)
    x[date==end-week+98, `:=`(OrderSize=side,EntryTime=date)]
    backtest(x, verbose=FALSE)
  }
  for (boundary in c(99,week+100)) {
    d[, `:=`(note=origin+boundary,train_start=origin-1,test_start=origin,
             test_end=origin+2*week, train_rows=TRUE, test_rows=TRUE)]
    for (name in c("note","train_end")) {
      x <- copy(d)
      if (name=="train_end") setnames(x,"note",name)
      o <- optimizeStrategy(x,data.frame(side=c(1,-1)),strategy=strategy,
                            train_set_weeks=1,test_set_weeks=1,verbose=FALSE)
      expect_equal(o$optimization_history[[1]]$net_profit, c(2,-2))
      expect_equal(o$selected_rows, 1L)
      expect_equal(o$test_results[[1]]$results$Returns, 6)
    }
  }
})

test_that("parameter names cannot replace the selected score, window or metric", {
  scores <- data.table(period=c(2,1), i=c(2,1), best_idx=c(2,1), net_profit=c(3,1),
                       profit_factor=2, sharpe=1, sortino=2)
  obj <- list(optimization_history=list("2024-01-01"=scores,"2024-01-08"=copy(scores)),
              test_results=list(list(),list()), selected_rows=c(1L,1L), optimize_on="net_profit")
  s <- analyzeParameterStability(obj)$selected_parameters
  expect_equal(s$WindowIndex, 1:2)
  expect_equal(s$InSampleMetric, c(3,3))
  expect_equal(s$period, c(2,2))
  for (report in list(analyzeParameterStability,compareISOS))
    expect_error(report(obj,"period"), "Unsupported.*period.*2024-01-01")
})

test_that("raw and normalised charts retain their individual parameter values", {
  scores <- data.table(fast=c(5,10),slow=c(50,20),net_profit=c(3,1),
                       profit_factor=2,sharpe=1,sortino=2)
  obj <- list(optimization_history=list("2024-01-01"=scores,
                                        "2024-01-08"=copy(scores)[,net_profit:=c(1,3)]),
              test_results=list(list(),list()),selected_rows=c(1L,2L),optimize_on="net_profit")
  s <- analyzeParameterStability(obj)
  traces <- function(p) plotly::plotly_build(p)$x$data
  expect_equal(as.numeric(traces(s$plots$fast)[[1]]$y), c(5,10))
  expect_equal(as.numeric(traces(s$plots$slow)[[1]]$y), c(50,20))
  both <- traces(s$plots$combined)
  expect_equal(vapply(both, function(x) x$name, character(1)), c("fast","slow"))
  expect_equal(as.numeric(both[[1]]$y), c(0,1))
  expect_equal(as.numeric(both[[2]]$y), c(1,0))
})

test_that("chart dates and rule alignment ignore unrelated input fields", {
  d <- quotes(0:2,rep(100,3))
  d[1,OrderSize:=1]
  bt <- backtest(d,verbose=FALSE)
  p <- data.table(date=origin+(-15:15)*86400,Open=100,Low=98,High=102,Close=100)
  candles <- function(plot) plotly::plotly_build(plot)$x$data[[1]]$x
  expected <- candles(plotTrades(bt,p,trades=1))
  expect_length(expected,20)
  p[, `:=`(start_date=origin,end_date=origin,window_days=0,trade=0,plot_rows=TRUE)]
  expect_equal(candles(plotTrades(bt,p,trades=1)),expected)
  expect_equal(candles(plotSingleTrade(bt,p,window_days=10)),expected)
  rules <- data.table(RuleTime=origin,AvailableAt=origin,ValidUntil=origin+3,
                      Signal=20,OrderSize=1)
  x <- data.table(date=origin+0:3,r=1L,nm=1L)
  aligned <- TradeTesterR:::.align_daily_rules(x,rules,"Signal","OrderSize")$data
  expect_equal(aligned$Signal,c(20,20,20,NA))
  expect_equal(aligned$OrderSize,c(1,0,0,0))
})
