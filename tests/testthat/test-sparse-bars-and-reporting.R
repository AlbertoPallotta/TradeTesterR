library(data.table)

origin <- as.POSIXct("2024-01-01 10:00:00",tz="UTC")
quotes <- function(bid, spread=0, seconds=seq_along(bid)-1) {
  data.table(date=origin+seconds, OrderSize=0,
    Open.a=bid+spread, High.a=bid+spread, Low.a=bid+spread, Close.a=bid+spread,
    Open.b=bid, High.b=bid, Low.b=bid, Close.b=bid)
}

test_that("later sparse bars cannot complete or erase a previous quarter hour", {
  trial <- function(present, last_minute) {
    minute <- c(0:13, if (present) 14, seq(16,last_minute,2))
    p <- 101+minute
    x <- xts::xts(cbind(Open=p,High=p+1,Low=p-1,Close=p), origin+60*minute)
    z <- mergeHighLowTimes(x,"m15","m5",fun=function(v) {colnames(v)<-"signal"; v})
    d <- mergeAskBid(z[,1:4],z[,1:4])
    d[,OrderSize:=0]
    if (isTRUE(as.numeric(z$signal[3])>=114)) d[3,OrderSize:=1]
    b <- backtest(d,end_time=origin+25*60,verbose=FALSE)
    list(observed=z[zoo::index(z)<origin+25*60],orders=b$orders,results=b$results)
  }
  for (present in c(FALSE,TRUE)) {
    a <- trial(present,24)
    b <- trial(present,60)
    expect_identical(a,b)
    expect_equal(as.numeric(a$observed$signal[3]),if (present) 115 else NA_real_)
    expect_equal(nrow(a$orders),as.integer(present))
    expect_equal(sum(a$results$Returns),if (present) 8 else 0)
  }
})

test_that("ordinary strategy fields cannot set the execution horizon", {
  d <- quotes(c(100,110,90,999))
  d[1,`:=`(OrderSize=1,EntryTime=date)]
  d[,spacing:=2]
  r <- backtest(d,end_time=origin+3,verbose=FALSE)$results
  expect_equal(r$Returns,-10)
  expect_equal(r$ExitTime,origin+3)
  expect_equal(r$spacing,2)
  d <- quotes(c(100,100,100,110,90,90))
  d[1,`:=`(OrderSize=1,EntryTime=date,TakeProfit=105)]
  for (v in list(copy(d)[,end_time:=date+1],copy(d)[,spacing:=0],
                 copy(d)[,`:=`(spacing=0,end_time=date+1,keep=TRUE)])) {
    b <- backtest(v,end_time=origin+3.5,verbose=FALSE)
    expect_equal(b$data$date,origin+0:2)
    expect_equal(b$results$ExitTime,origin+3)
    expect_equal(b$results$ExitPrice,100)
    expect_equal(b$results$Returns,0)
  }
})

test_that("equity and interest fields are selected by meaning, not column order", {
  r <- data.table(ExitTime=origin+86400*0:1,Returns=c(10,-20))
  days <- as.Date(r$ExitTime)
  score <- function(ec,rf=NULL) analyze_performance(list(results=r,equity_curve=ec),100,rf)
  ec <- data.table(date=days,Equity=c(110,90))
  rf <- data.table(date=days,rate=.03)
  expected <- score(ec,rf)
  expect_equal(expected$total_return,-.1)
  expect_equal(expected$max_dd,-20/110)
  ec[,ValueAtRisk:=c(40,50)]
  rf[,strategy:=c(10,20)]
  expect_equal(score(ec,rf),expected)
  expect_equal(score(ec[,.(ValueAtRisk,Date=date,EQUITY=Equity)],
                     rf[,.(strategy,Date=date,Rate=rate)]),expected)
  expect_equal(score(ec[,.(day=date,NAV=Equity)],rf[,.(date,Adjusted=rate)]),expected)
  expect_error(score(ec[,.(date,ValueAtRisk)]),"equity_curve")
  expect_error(score(ec,rf[,.(date,strategy)]),"risk_free")
  expect_error(score(ec[,.(date,NAV=Equity,Value=Equity)]),"unambiguous")
  expect_error(score(ec,rf[,.(date,Adjusted=rate,RF=rate)]),"unambiguous")
})

test_that("crossing bars cannot supply a scheduled opening", {
  for (side in c(1,-1)) {
    d <- quotes(c(100,100,100,110,110),1)
    d[1,`:=`(OrderSize=2*side,EntryTime=date)]
    d[2,`:=`(NextOpenTime=origin+3,NextOpen=if (side>0) 110 else 111)]
    if (side>0) d[2,exit_long:=.5] else d[2,exit_short:=.5]
    for (ttl in c(3,10)) {
      exit <- function(end) backtest(d,TradeTimeLimit=ttl,end_time=origin+end,verbose=FALSE)$results
      a <- exit(3)
      expect_equal(exit(3.5),a)
      expect_equal(a$ExitTime,origin+3)
      expect_equal(a$ExitAmount,-2*side)
      expect_equal(a$Returns,-2)
      expect_equal(exit(4)$ExitAmount,c(-side,-side))
      expect_equal(sum(exit(4)$Returns),20*side-2)
    }
    d[2,NextOpenTime:=origin+1.5]
    expect_error(exit(3.5),"observed opening")
  }
})

week <- 7*86400
midnight <- as.POSIXct("2024-01-01",tz="UTC")
weekly <- function(strategy, models=1, metric="net_profit") {
  p <- data.table(date=midnight+c(0,week+0:99,2*week+0:99))
  optimizeStrategy(p,data.frame(model=models),strategy=strategy,optimize_on=metric,
                   train_set_weeks=1,test_set_weeks=1,verbose=FALSE)
}

test_that("external equity uses the latest balance per UTC day, including terminal midnight", {
  f <- function(window,model) {
    end <- attr(window,"execution_end")
    list(results=data.table(EntryTime=end-2,ExitTime=end,Returns=6),
         equity_curve=data.table(date=end-86400*(0:7),Equity=c(1006,rep(1000,7))))
  }
  out <- weekly(f)
  expect_equal(out$test_metrics[[1]]$sharpe,sqrt(365/7))
  expect_equal(out$optimization_history[[1]]$sharpe,sqrt(365/7))
  expect_equal(out$test_results[[1]]$results$ExitTime,midnight+2*week)
  r <- data.table(ExitTime=origin+86400*0:1,Returns=c(10,-20))
  eq <- data.table(date=as.Date(r$ExitTime),Equity=c(110,90))
  score <- function(e) analyze_performance(list(results=r,equity_curve=e),100)
  expect_equal(score(eq[c(1,1,2)]),score(eq))
  expect_error(score(rbind(eq,eq[1,.(date,Equity=80)])),"conflicting")
  eq[,date:=r$ExitTime]
  later <- rbind(eq,eq[2,.(date=date+10,Equity=95)])
  expect_equal(score(later[3:1])$total_return,-.05)
  expect_equal(score(later)$period_days,2)
  expect_error(score(rbind(eq,eq[1,.(date,Equity=80)])),"conflicting")
})

test_that("exit instructions cannot act before the row that supplies them", {
  for (side in c("long","short")) for (kind in c("exit","target","stop")) {
    sign <- if (side=="long") 1 else -1
    move <- if (kind=="stop") -15 else 10
    d <- quotes(100+sign*c(0,0,move,0,-10,-10))
    d[1,`:=`(OrderSize=sign,EntryTime=date,OrderRuleTime=origin-30)]
    col <- if (kind=="exit") paste0("exit_",side) else paste0(kind,"order_",side,"_1")
    instruction <- function(rows) {
      x <- copy(d)
      x[rows,`:=`(NextOpenTime=origin+2,NextOpen=d$Open.b[3])]
      if (kind=="exit") x[rows,(col):=1] else {
        x[rows,(col):=100+sign*move/2]
        x[rows,(paste0(col,"_amount")):=1]
      }
      backtest(x,verbose=FALSE)$results
    }
    expect_equal(instruction(2)$Returns,move)
    expect_equal(instruction(3)$ExitTime,origin+2)
    expect_error(instruction(5),"NextOpenTime")
    expect_error(instruction(c(2,5)),"NextOpenTime")
  }
})

test_that("open remainders affect cash and do not count as winners", {
  legs <- data.table(Order_ID=1,EntryTime=origin,ExitTime=origin+1:2,
                     CurrentPosSize=c(1,0),Returns=c(10,-20))
  b <- list(results=legs[1])
  expect_equal(analyze_performance(b)$n_trades,0)
  expect_equal(analyze_performance(b)$total_pnl,10)
  expect_equal(as.numeric(plotly::plotly_build(plotCumReturns(b))$x$data[[1]]$y),10)
  for (chart in list(plotReturnsDistribution,plotReturnsHistogram,plotWinLossPie))
    expect_error(chart(b),"No completed trades")
  completed <- list(results=rbind(legs,copy(legs[1])[,Order_ID:=2]))
  expect_equal(as.numeric(plotly::plotly_build(plotReturnsHistogram(completed))$x$data[[1]]$x),-10)
  expect_equal(as.numeric(plotly::plotly_build(plotWinLossPie(completed))$x$data[[1]]$values),c(0,1,0))
  f <- function(window,model) {
    t <- window$date[1]
    list(results=data.table(Order_ID=1,EntryTime=t,ExitTime=t+1,Returns=10,CurrentPosSize=1))
  }
  cmp <- compareISOS(weekly(f))$performance_comparison
  expect_equal(cmp$OOS_NumTrades,c(0,0))
  expect_equal(cmp$OOS_NetProfit,c(10,10))
  expect_true(all(is.na(cmp$OOS_WinRate)))
  b$results[,CurrentPosSize:=NULL]
  expect_equal(analyze_performance(b)$n_trades,1)
})

test_that("categorical parameter choices survive without numeric stability statistics", {
  f <- function(window,model) {
    t <- window$date[1]
    list(results=data.table(EntryTime=t,ExitTime=t+1:2,
                            Returns=if (model=="net") c(15,-5) else c(8,-2)))
  }
  out <- weekly(f,c("net","ratio"),"profit_factor")
  s <- analyzeParameterStability(out)
  expect_equal(s$selected_parameters$model,c("ratio","ratio"))
  expect_equal(analyzeParameterStability(out,"net_profit")$selected_parameters$model,c("net","net"))
  expect_equal(compareISOS(out)$performance_comparison$IS_NetProfit,c(6,6))
  expect_equal(nrow(s$stability_metrics),0)
  expect_equal(s$summary$n_windows,2)
  expect_true(is.na(s$summary$most_stable_param))
  expect_true(is.na(s$summary$least_stable_param))
})
