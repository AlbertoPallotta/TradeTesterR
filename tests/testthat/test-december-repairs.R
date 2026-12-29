library(data.table)

start_utc <- as.POSIXct("2024-01-01",tz="UTC")
bars_at <- function(seconds, price=100, spread=0) {
  data.table(date=start_utc+seconds, OrderSize=0,
    Open.a=price+spread, High.a=price+spread, Low.a=price+spread, Close.a=price+spread,
    Open.b=price, High.b=price, Low.b=price, Close.b=price)
}
run_bars <- function(d, ...) backtest(d, ..., verbose=FALSE)

test_that("excluded observations cannot change earlier fills or training selection", {
  week <- 7*86400
  d <- bars_at(week-6+0:5, c(100,100,100,100,90,90))
  d[1, `:=`(OrderSize=2, EntryTime=date, StopLoss=95)]
  feed <- rbindlist(list(d,bars_at(week+3*(1:8),90)),fill=TRUE)
  x <- run_bars(d,end_time=start_utc+week)
  y <- run_bars(feed,end_time=start_utc+week)
  expect_equal(x$results$Returns,-20)
  expect_identical(x$orders,y$orders)
  expect_identical(x$results,y$results)

  dates <- data.table(date=start_utc+c(0,week+0:99))
  strategy <- function(w,take) {
    if (!take || w$date[1]>start_utc) return(list(results=data.table(),chosen=take))
    run_bars(feed)
  }
  opt <- optimizeStrategy(dates,data.frame(take=c(TRUE,FALSE)),strategy=strategy,
                          train_set_weeks=1,test_set_weeks=1,verbose=FALSE)
  expect_false(opt$test_results[[1]]$chosen)
  expect_equal(opt$optimization_history[[1]]$net_profit,c(-20,0))
})

test_that("reserved exits and backdated instructions cannot rewrite execution", {
  d <- bars_at(0:4,c(100,100,110,100,90))
  d[5, `:=`(OrderSize=1,EntryTime=start_utc+1)]
  expect_error(run_bars(d),"EntryTime")
  d[5, `:=`(EntryTime=date,OrderRuleTime=start_utc+1)]
  expect_equal(run_bars(d)$orders$SourceTime, start_utc+1)
  for (field in c("ExitTime","ExitPrice","ExitAmount","CurrentPosSize","ExitReason"))
    expect_error(run_bars(copy(d)[,(field):=110]),field)
})

test_that("admitted partial at expiry and excluded horizon use distinct quotes", {
  for (gap in c(3,5)) {
    d <- bars_at(c(0:2,gap+0:2),rep(c(100,110),each=3))
    d[1, `:=`(OrderSize=2,EntryTime=date)]
    d[2, `:=`(exit_long=.5,NextOpenTime=start_utc+gap,NextOpen=110)]
    r <- run_bars(d,TradeTimeLimit=gap)$results
    expect_equal(r$ExitPrice,c(110,110))
    expect_equal(sum(r$Returns),20)
    expect_equal(r$CurrentPosSize,c(1,0))
    # Both legs share the opening. Their display order cannot change completion.
    expect_equal(analyze_performance(list(results=r[2:1]))$n_trades,1)
    r <- run_bars(d,end_time=start_utc+gap,TradeTimeLimit=gap)$results
    expect_equal(r$ExitPrice,100)
    expect_equal(r$ExitAmount,-2)
    expect_equal(r$ExitTime,start_utc+3)
    if (gap==3) {
      expect_equal(run_bars(d,end_time=start_utc+2)$results$ExitPrice,100)
      expect_equal(run_bars(d,end_time=start_utc+4)$results$ExitPrice,c(110,110))
    }
    d[2,NextOpen:=111]
    expect_error(run_bars(d),"observed opening")
  }
  d <- bars_at(0:5,rep(c(100,90),each=3),.5)
  d[1, `:=`(OrderSize=-2,EntryTime=date)]
  d[2, `:=`(exit_short=.5,NextOpenTime=start_utc+3,NextOpen=90)]
  r <- run_bars(d,TradeTimeLimit=3)$results
  expect_equal(r$ExitPrice,c(90,90.5))
  expect_equal(sum(r$Returns),19.5)
})

test_that("one scheduled exit per column and position, fractions of the balance", {
  d <- bars_at(0:5,c(100,100,110,120,90,90))
  d[1, `:=`(OrderSize=4,EntryTime=date)]
  d[2:3, `:=`(NextOpenTime=date+1,NextOpen=c(110,120),exit_long=.5)]
  a <- run_bars(d)$results
  expect_equal(a$ExitAmount,c(-2,-2))
  expect_equal(sum(a$Returns),0)
  d[3, `:=`(exit_long=0,exit_long_2=.5)]
  b <- run_bars(d)$results
  expect_equal(b$ExitAmount,c(-2,-1,-1))
  expect_equal(sum(b$Returns),30)
})

test_that("coarse closes do not insert execution bars or leak incomplete periods", {
  minutes <- function(n,t=start_utc) {
    x <- 100+seq_len(n)
    xts::xts(cbind(Open=x,High=x+1,Low=x-1,Close=x),t+60*(seq_len(n)-1))
  }
  series <- function(x,large="m15",small="m1",...) {
    mergeHighLowTimes(x,large,small,fun=function(z) {colnames(z)<-"signal"; z},...)
  }
  x <- minutes(30)
  out <- series(x,small="m5")
  fine <- xts::to.minutes(x,k=5,indexAt="startof",name=NULL)
  expect_equal(zoo::index(out),zoo::index(fine))
  expect_equal(zoo::coredata(out[,1:4]),zoo::coredata(fine))
  expect_equal(as.numeric(out$signal),c(NA,NA,115,115,115,130))
  d <- mergeAskBid(out[,1:4],out[,1:4])
  d[,OrderSize:=as.numeric(seq_len(.N)==3)]
  r <- run_bars(d)$results
  expect_equal(r$EntryTime,start_utc+900)
  expect_equal(r$EntryPrice,116)
  expect_equal(r$Returns,14)
  expect_true(all(is.na(series(x[-15,])$signal[1:28])))
  x[15,"Close"] <- NA_real_
  expect_warning(with_gap <- series(x),"incomplete price")
  expect_equal(zoo::index(with_gap),zoo::index(x[-15,]))
  expect_true(all(is.na(with_gap$signal[1:28])))
  expect_equal(as.numeric(tail(series(minutes(15))$signal,1)),115)
  for (n in 44:46) {
    z <- series(minutes(n,start_utc+1800))
    expect_equal(as.numeric(tail(z$signal,1)),if (n==44) 130 else 145)
  }
  expect_equal(as.numeric(tail(series(minutes(44,start_utc+1800),onlyComplete=FALSE)$signal,1)),144)
  expect_equal(as.numeric(tail(series(minutes(180,start_utc+22*3600),"h1")$signal,1)),280)
  expect_true(all(is.na(series(minutes(60),"d1")$signal)))
  expect_true(isLastCandleFinished(minutes(1440),"d1"))
  expect_false(isLastCandleFinished(minutes(60),"d1"))
  expect_equal(as.numeric(tail(series(minutes(20160),"w1")$signal,1)),20260)
})

test_that("cash follows each exit, completed statistics follow the full order", {
  legs <- data.table(Order_ID=1,ExitTime=start_utc+c(1,86400),Returns=c(10,-20),
                     CurrentPosSize=c(1,0))
  a <- analyze_performance(list(results=legs),100,end=as.Date(start_utc))
  expect_equal(a$total_pnl,10)
  expect_equal(a$n_trades,0)
  expect_true(all(is.na(c(a$profit_factor,a$win_rate,a$expectancy))))
  b <- analyze_performance(list(results=legs),100,start=as.Date(start_utc)+1)
  expect_equal(b$total_pnl,-20)
  expect_equal(b$n_trades,1)
  expect_equal(b$avg_loss,-10)
  expect_equal(b$profit_factor,0)
  expect_equal(analyze_performance(list(results=legs[1]))$n_trades,0)
  legs[,Returns:=0]
  expect_true(is.na(analyze_performance(list(results=legs))$profit_factor))
  legs[,Returns:=1]
  expect_equal(analyze_performance(list(results=legs))$profit_factor,Inf)
})

test_that("optional inputs cannot turn dates into money or duplicate a day", {
  z <- data.table(ExitTime=start_utc+86400*0:1,Returns=c(10,-20))
  ec <- data.table(date=as.Date(z$ExitTime),Balance=c(110,90))
  score <- function() analyze_performance(list(results=z,equity_curve=ec),100)
  expect_error(score(),"equity_curve")
  setnames(ec,"Balance","Equity")
  expect_equal(score()$total_return,-.1)
  ec[2,Equity:=NA_real_]
  expect_error(score(),"finite equity")
  rf <- data.table(date=as.Date(z$ExitTime)[c(1,2,2)],rate=.03)
  expect_error(analyze_performance(list(results=z),risk_free=rf),"one rate")
  expect_error(analyze_performance(list(results=z),risk_free=rf[,.(date)]),"risk_free")
})

test_that("walk-forward reports the recorded winner and exactly seven UTC days", {
  w <- 7*86400
  d <- data.table(date=start_utc+c(0,w+0:99))
  run <- function(model) optimizeStrategy(d,data.frame(model=model),strategy=f,
    train_set_weeks=1,test_set_weeks=1,optimize_on="profit_factor",verbose=FALSE)
  f <- function(x,model) {
    cash <- switch(model,net=c(15,-5),profit=c(8,-2),flat=0,early=6,midnight=6)
    time <- x$date[1]+if (model=="midnight") w else seq_along(cash)
    list(results=data.table(EntryTime=x$date[1],ExitTime=time,Returns=cash))
  }
  opt <- run(c("net","flat","profit"))
  expect_equal(opt$selected_rows,3L)
  expect_equal(opt$optimize_on,"profit_factor")
  cmp <- compareISOS(opt)$performance_comparison
  expect_equal(cmp$IS_NetProfit,6)
  expect_equal(cmp$OOS_NetProfit,6)
  expect_equal(compareISOS(opt,"net_profit")$performance_comparison$IS_NetProfit,10)
  expect_error(run("flat"),"No defined")
  for (m in c("early","midnight")) {
    out <- run(m)
    expect_equal(out$test_metrics[[1]]$sharpe,sqrt(365/7))
    expect_equal(out$optimization_history[[1]]$sharpe,sqrt(365/7))
    expect_equal(out$test_metrics[[1]]$net_profit,6)
  }
  expect_equal(out$test_results[[1]]$results$ExitTime,start_utc+2*w)
  d[,date:=date+3600]
  expect_equal(run("early")$test_metrics[[1]]$sharpe,sqrt(365/8))
})

test_that("simultaneous cash and unknown exits are reported consistently", {
  z <- data.table(Order_ID=1:2,ExitTime=start_utc,Returns=c(-50,50))
  for (r in list(z,z[2:1])) {
    b <- list(results=r)
    expect_equal(analyze_performance(b,100)$max_trade_dd,0)
    expect_equal(as.numeric(plotly::plotly_build(plotCumReturns(b))$x$data[[1]]$y),0)
    expect_equal(as.numeric(plotly::plotly_build(plotEquityCurve(b,100))$x$data[[1]]$y),100)
    expect_equal(nrow(b$results),2L)
  }
  d <- bars_at(0:2)
  d[1, `:=`(OrderSize=1,StopLoss=95,TakeProfit=105)]
  d[2, `:=`(High.a=110,High.b=110,Low.a=90,Low.b=90)]
  msgs <- capture.output(b <- backtest(d),type="message")
  expect_true(any(grepl("Trade 1: NA | Total: NA",msgs,fixed=TRUE)))
  expect_error(plotCumReturns(b),"unknown")
})

test_that("each indicator retains its values and each title identifies the exit leg", {
  p <- data.table(date=start_utc+0:2,Open=100,High=102,Low=98,Close=100,U=101:103,L=90:92)
  b <- list(results=data.table(Order_ID=7,EntryTime=start_utc,EntryPrice=100,
    ExitTime=p$date[2:3],ExitPrice=c(104,84),ExitReason="Signal",Returns=c(4,-16),Side=1))
  for (cols in list("U",c("U","L"),c("L","U"))) {
    traces <- plotly::plotly_build(plotTrades(b,p,indicators=cols))$x$data
    for (nm in cols) {
      trace <- Filter(function(z) identical(z$name,nm),traces)
      expect_length(trace,1)
      expect_equal(as.numeric(trace[[1]]$x),as.numeric(p$date))
      expect_equal(as.numeric(trace[[1]]$y),p[[nm]])
    }
  }
  for (i in 1:2) {
    title <- plotly::plotly_build(plotSingleTrade(b,p,i))$x$layout$title
    if (is.list(title)) title <- title$text
    expect_match(title,paste0("Order 7 | Exit leg ",i," | Leg P&L ",c("+4.00","-16.00")[i]),fixed=TRUE)
  }
})
