# TradeTesterR Guide

In TradeTesterR you write the rules of a strategy in a single R function, `my_strat()`. Each rule adds a column to the price table. You can read across any row to see the indicators, the trading signal and the order it generated.

[README](../../README.md) · [All examples](#all-examples) · [Reference](#reference) · [Function index](#function-index)

| Writing a strategy | Managing and evaluating trades |
|---|---|
| 1. [Backtesting with online prices](#backtesting-with-online-market-data-yahoo-finance) | 7. [Exit rules](#exit-rules) |
| 2. [Writing a strategy](#writing-a-strategy) | 8. [Partial exits and moving levels](#partial-exits) |
| 3. [Prices and timeframes](#preparing-prices) | 9. [How orders are filled](#how-orders-are-filled) |
| 4. [Indicators and signals](#indicators-and-signals) | 10. [Evaluating strategy performance](#evaluating-strategy-performance) |
| 5. [Entry orders](#entry-orders) | 11. [Walk-forward optimisation](#walk-forward-evaluation) |
| 6. [Position sizing](#position-sizing) | 12. [All examples](#all-examples) |

## Backtesting with online market data (Yahoo Finance)

**The trading rule**

- Buy 100 shares of Apple at the next open when the 20-day simple moving average crosses above the 50-day average.
- Place a protective stop 2% below the entry price.
- If the fast average crosses back below the slow one, sell at the next open.

<details>
<summary>Install TradeTesterR 0.2.1 from GitHub or a source archive</summary>

On GitHub, choose **Code → Download ZIP** and extract the folder. In RStudio, set your working directory to the extracted folder containing `DESCRIPTION`. Install the dependencies once, then install TradeTesterR.

```r
install.packages(c("data.table", "xts", "zoo", "lubridate", "plotly",
                   "tidyquant", "quantmod", "htmltools", "TTR"))
install.packages(".", repos = NULL, type = "source")
```

If you already have `TradeTesterR_0.2.1.tar.gz`, set your working directory to the folder containing it and use `install.packages("TradeTesterR_0.2.1.tar.gz", repos = NULL, type = "source")` for the second command.

</details>

Run the complete block in RStudio. It downloads daily AAPL prices, defines `my_strat()` and displays the trades and orders.

```r
library(TradeTesterR)
library(data.table)
library(xts)
library(TTR)

# 1. Set position size and spread ----
trade_size_shares <- 100
spread <- 0.02

# 2. Download daily prices ----
df <- load_data_from_yahoo("AAPL", from = "2022-01-01", to = "2025-01-01")
price <- df[, .(date = open_time, Open, High, Low, Close)]
setkey(price, date)
ask <- xts(price[, .(Open, High, Low, Close)], order.by = price$date)

# 3. Write the trading rules ----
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
bt <- my_strat(price)
res <- bt$results

res
bt$orders
table(res$ExitReason)
```

[Complete R script](../examples/yahoo_daily.R) · Change `use_yahoo` to `TRUE` in your working copy to request prices online. Leave it at `FALSE` to run the same strategy on the bundled synthetic stock without an internet connection.

### Read the results

Start with `res`. The entry and exit columns describe the trade. `ExitReason` tells you whether a stop, a signal or the end of the data closed it. For this stock strategy, `Returns` is the profit or loss in dollars on the shares sold.

To see the days on which the rule called for a purchase, type `price[BuySignal == TRUE]`. Compare those rows with `bt$orders`. The order table includes instructions that never led to a trade.

### Plot a trade

After a position has closed, plot its entry and exit against the two moving averages.

```r
plotSingleTrade(bt, price, trade_num = 1,
                indicators = c("FastMA", "SlowMA"))
```

The chart below uses the **bundled synthetic stock**. Running the command above after the Yahoo example plots your AAPL trade.

![A daily crossover on simulated prices. The long entry follows the crossover and the protective stop closes the trade.](figures/stocks.png)

### Change the trading rule

To compare the original strategy with a faster crossover and a wider stop, save the first set of trades.

```r
original <- res
```

Now try 10 and 30 days with a 3% stop. Since `:=` writes directly to the price table, start with a fresh copy of the prices you downloaded. This keeps orders from the first run out of the second.

```r
price <- df[, .(date = open_time, Open, High, Low, Close)]
setkey(price, date)
bt <- my_strat(price, fast_period = 10, slow_period = 30, stop_loss_pct = 3)
res <- bt$results

table(original$ExitReason)
table(res$ExitReason)
```

The two tables show how often each exit rule closed a trade. You can reuse `ask` while the symbol and date range stay the same.

## Writing a strategy

Choose the template for [stocks](../examples/boilerplate_stocks.R), [futures](../examples/boilerplate_futures.R) or [Forex](../examples/boilerplate_forex.R). Each uses a daily crossover with intraday execution. When you adapt a template to a new trading idea, you will usually change **steps 1 and 3**.

| Step | What you decide |
|---|---|
| 1. Set the position size | How many shares, contracts or currency units will you trade? What spread will you assume? |
| 2. Prepare the prices | Which bars will you use to calculate signals and which to simulate trades? |
| 3. Write the rules | What conditions trigger a trade? When, at what price and in what quantity? How will you exit? |
| 4. Execute the strategy | The template joins the instructions to the quotes and calls `backtest()`. Keep this block when the data and execution conventions stay the same. |
| 5. Examine the trades | Run `bt <- my_strat(price)` and inspect `bt$orders` and `bt$results`. |

### From a condition to an order

*When the buy signal is true, buy the specified number of shares at the next opening price.*

```r
price[BuySignal == TRUE, EntryType := "Market"]
price[BuySignal == TRUE, EntryPrice := NextOpen]
price[BuySignal == TRUE, OrderSize := trade_size_shares]
```

The condition to the left of the comma selects the rows. The expression to the right supplies the instruction for those rows. This is the English-like convention the examples use throughout.

A useful way to write `my_strat()` is to work in four parts. Calculate your indicators, use them to define signals, specify the orders, then pass the prepared table to the backtest. The stock template already handles the last part. To try a different entry condition, keep the order instructions and change how you calculate `BuySignal`.

The sections below show the relevant lines from each strategy. Follow the links to run the complete files. All remaining examples use **synthetic data**.

## Preparing prices

### Using separate signal and execution timeframes

A strategy can make decisions once a day and check orders throughout the next session. For example, a moving average needs only the daily closes. A protective stop can be reached between those closes.

Keep the crossover rule and change the bars used to simulate execution. Both scripts below start from the same **synthetic stock prices**.

| Strategy timeframe | Execution timeframe | Complete strategy |
|---|---|---|
| Daily | Daily | [Stock crossover](../examples/yahoo_daily.R) with `use_yahoo <- FALSE` |
| Daily | 15 minutes | [Stock crossover with intraday execution](../examples/boilerplate_stocks.R) |

If a daily bar reaches both a stop and a target, its high and low cannot establish the order of events. Finer bars can resolve the sequence when the two prices are reached in different bars.

In the [intraday stock template](../examples/boilerplate_stocks.R), `price_small` contains the 15-minute observations in time order. Step 2 keeps these prices in `ask` and creates a second table, `price`, for the daily rules.

```r
ask <- xts(price_small[, .(Open, High, Low, Close)], order.by = price_small$date)
daily <- to.period(ask, period = "days", k = 1, indexAt = "startof",
                   name = NULL, drop.time = FALSE)
price <- data.table(date = index(daily), coredata(daily))
setkey(price, date)
```

The daily row carries the time of its first bar. Its closing price becomes available at the **end** of the session. A rule using that close schedules its order for the next observed open.

### Prices and spreads

The Yahoo example uses the downloaded open, high, low and close. It keeps `Adjusted` separate and does not add dividends. The midnight UTC timestamp identifies the trading date. Check how your provider treats adjustments and missing sessions before comparing sources.

Where only one price series is available, the templates treat it as the ask and calculate the bid by subtracting an assumed spread. Yahoo supplies the prices in the opening example. The spread is an input you choose.

### Using your own bid and ask prices

If you have both sides of the market, use them directly. Prepare two tables with the same interval and time zone. Each needs a unique `date` of class `POSIXct` for the bar opening and numeric `Open`, `High`, `Low` and `Close` columns.

Build `ask` and `bid` in the setup. Once you have written the rules into `price`, use the last two lines inside `my_strat()` in place of the fixed-spread calculation and merge.

```r
ask <- dt_to_xts(ask_bars)
bid <- dt_to_xts(bid_bars)
quotes <- mergeAskBid(ask, bid)
dat <- merge(quotes, price, by = "date", all.x = TRUE)
```

`mergeAskBid()` keeps opening times present on both sides. The second join keeps those execution bars even when there is no new strategy decision. Leave `OrderSize` empty between decisions. Repeating it on every intraday row would send the order repeatedly.

### Combining indicators from different timeframes

Suppose you trade on five-minute bars and want the latest completed 15-minute close. With a one-minute quote series called `minutes`, use the following call.

```r
bars <- mergeHighLowTimes(minutes, lgTP = "m15", smTP = "m5",
                          cols = "Close", fun = function(x) {
                            colnames(x) <- "Close15"
                            x
                          })
```

The five-minute bar labelled 10:10 ends at 10:15. It can show the 15-minute close when it finishes. The earliest opening at which the strategy can use that value is 10:15. See [timeframe conventions](#timeframe-conventions) for incomplete bars.

## Indicators and signals

### Enter on a crossover

*Generate a buy signal when the fast average crosses above the slow one.*

```r
price[, FastMA := SMA(Close, n = fast_period)]
price[, SlowMA := SMA(Close, n = slow_period)]
price[, PrevFastMA := shift(FastMA, type = "lag")]
price[, PrevSlowMA := shift(SlowMA, type = "lag")]
price[, BuySignal := FastMA > SlowMA & PrevFastMA <= PrevSlowMA]
```

The comparison `FastMA > SlowMA` can remain true for several days. The previous day's comparison restricts the signal to the crossing day. Inspect the two averages and their previous values in `price`. During the initial lookback period some readings will be missing.

### Enter on a reversal

In the [Bollinger Band strategy](../examples/bollinger_reversal.R), buy when the close is at or below the lower band and the preceding close was above that level. Reverse the comparisons for the short side.

```r
price[, BuySignal := Close <= lowerBB & PrevClose > lowerBB]
price[, SellSignal := Close >= upperBB & PrevClose < upperBB]
price[Close > upperBB, exit_long := 1]
price[Close < lowerBB, exit_short := 1]
```

Here both closes are compared with **today's band**. If your rule compares each close with the band on its own date, calculate `PrevLowerBB` and `PrevUpperBB` with `shift()` and use them in the previous-close comparisons. That change defines a different signal.

### Use information when it becomes available

`shift(Close)` gives the preceding close. The first strategy also uses `shift(Open, type = "lead")` to record the next opening price for execution. Keep that future price out of `BuySignal` and `SellSignal`.

The [volatility regime strategy](../examples/vix_regime.R) illustrates the same principle for a second data source. It uses the latest fictional index reading released before the decision. On a day without a release it retains the last available reading. Before the first release it places no orders.

## Entry orders

### Buy at the next open

The [stock crossover](../examples/boilerplate_stocks.R) records the opening time and price of the next session on the row that generated the signal.

```r
price[, NextOpenTime := shift(date, type = "lead")]
price[, NextOpen := shift(Open, type = "lead")]
price[, EntryTime := NextOpenTime]
price[BuySignal == TRUE, EntryType := "Market"]
price[BuySignal == TRUE, EntryPrice := NextOpen]
price[BuySignal == TRUE, OrderSize := trade_size_shares]
```

`EntryTime` says when the order becomes active. A nonzero `OrderSize` submits the instruction. A row containing only a buy or sell signal creates no order.

### Trading with limit orders

*When the close is above its 20-day exponential moving average, place a buy limit at the previous day's low. When it is below the average, place a sell limit at the previous day's high.*

The [complete strategy](../examples/trend_limit.R) calculates the trend and yesterday's range inside `my_strat()`. It places each limit for the following session.

```r
my_strat <- function(price, boll_n = 20, ema_period = 20, stop_loss_amount = 2000) {

  price[, PrevLow := shift(Low)]
  price[, PrevHigh := shift(High)]
  price[, Trend := EMA(Close, n = ema_period)]
  bands <- BBands(price[, .(High, Low, Close)], n = boll_n, sd = 2)
  price[, upperBB := bands[, "up"]]
  price[, lowerBB := bands[, "dn"]]

  price[, BuySignal := Close > Trend]
  price[, SellSignal := Close < Trend]
  price[Close > upperBB, exit_long := 1]
  price[Close < lowerBB, exit_short := 1]

  price[, NextOpenTime := shift(date, type = "lead")]
  price[, NextOpen := shift(Open, type = "lead")]
  price[, EntryTime := NextOpenTime]
  price[BuySignal == TRUE, EntryType := "Limit"]
  price[BuySignal == TRUE, EntryPrice := PrevLow]
  price[BuySignal == TRUE, OrderSize := trade_size_contracts * futures_multiplier]
  price[SellSignal == TRUE, EntryType := "Limit"]
  price[SellSignal == TRUE, EntryPrice := PrevHigh]
  price[SellSignal == TRUE, OrderSize := -trade_size_contracts * futures_multiplier]

  price[BuySignal == TRUE, StopLoss := PrevLow - stop_loss_amount / OrderSize]
  # ...
}
```

The order can expire without a fill. A long position has a fixed stop. The script also schedules a long exit on a close above the upper band and a short exit on a close below the lower band.

### Trading with stop orders

*Place a sell stop at the previous lower Bollinger Band. If the order fills, protect the short with a stop above the entry level and a target below it.*

In the [breakout strategy](../examples/stop_bracket_breakout.R), `SellSignal := TRUE` requests a new order each day. The stop price determines whether the market has moved far enough to enter.

```r
my_strat <- function(price, boll_n = 20) {

  price[, NextOpenTime := shift(date, n = 1, type = "lead")]
  price[, NextOpen     := shift(Open, n = 1, type = "lead")]

  boll <- BBands(price[, .(High, Low, Close)], n = boll_n, sd = 2)
  price[, upperBB := boll[, "up"]]
  price[, lowerBB := boll[, "dn"]]
  price[, PrevLowerBB := shift(lowerBB, n = 1, type = "lag")]

  price[, SellSignal := TRUE]
  price[SellSignal == TRUE, EntryPrice := PrevLowerBB]
  price[SellSignal == TRUE, EntryType := "Stop"]

  price[SellSignal == TRUE,
        StopLoss   := EntryPrice + (2000 / (trade_size_contracts * futures_multiplier))]
  price[SellSignal == TRUE,
        TakeProfit := EntryPrice - (2000 / (trade_size_contracts * futures_multiplier))]
  price[SellSignal == TRUE, CLOSE_CANDLES_SINCE_ENTRY := 5]

  price[SellSignal == TRUE, OrderSize := -1 * futures_multiplier * trade_size_contracts]

  setorder(price, date)
  price[, EntryTime := shift(date, 1, type = "lead")]
  # ...
}
```

The stop **entry** opens the short position. `StopLoss` closes it if the market rises. `TakeProfit` closes it if the market falls to the target. A five-bar time exit limits the holding period.

### Order validity

A pending limit or stop normally lasts for the strategy bar in which it becomes active. A Monday signal for Tuesday's session expires before Wednesday's opening if it has not filled. You do not have to issue a replacement order to make it expire.

To give an order **two observed sessions**, add the following line beside `EntryTime` in a daily strategy that activates at the next opening.

```r
price[, EntryValidUntil := shift(date, n = 3, type = "lead")]
```

The next two sessions are eligible. The third opening is the exclusive cutoff. This counts observed sessions across weekends. If you also issue fresh orders each day, several may be waiting at once.

To withdraw unfilled orders at 16:00 UTC each day in the [futures limit strategy](../examples/trend_limit.R), add this line after the merge and before `backtest()`.

```r
dat[format(date, "%H:%M", tz = "UTC") == "16:00", CancelOrder := TRUE]
```

The cancellation takes effect on the 16:00 bar. It leaves the protective stop on an open position in place. See [order priority](#order-priority) for competing instructions.

### Why did a signal produce no trade?

Run the [limit example](../examples/trend_limit.R). It generates signals in both directions. Start by checking the buy signals in `price` and the instructions sent to the engine.

```r
price[BuySignal == TRUE]
bt$orders[, .N, by = .(Side, Disposition)]
```

Look at the row for `Side = 1`. Every buy order is marked `ignored_holding`. The strategy was already short when those orders became active, and `AddToPosition = FALSE` allows only one open position.

| What you see | Where to look next |
|---|---|
| No signal | Inspect the indicators and previous values on the date in question. |
| Signal without an order | Check that the row has a nonzero `OrderSize`. |
| `invalid_instruction` | Check the activation time and requested price. The final row may have no following open. |
| `ignored_holding` | Check whether a position was still open, including a partially closed one. |
| `expired_entry_bar` | Check the bid or ask during the eligible session in `bt$data`. |
| `filled` | Find the same `Order_ID` in `bt$results` to see how the position closed. |

## Position sizing

Choose the unit in which you want to measure a price change. A positive `OrderSize` opens a long position. A negative size opens a short.

| Market | Long position | Expression for `OrderSize` |
|---|---|---|
| [Stocks](../examples/boilerplate_stocks.R) | 100 shares | `trade_size_shares` |
| [Futures](../examples/boilerplate_futures.R) | 4 contracts at 50 per point | `trade_size_contracts * futures_multiplier` |
| [Forex](../examples/boilerplate_forex.R) | 0.10 lot of 100,000 units | `trade_size_lots * units_per_lot` |

### Shares

For a fixed number of shares, use the quantity directly.

```r
price[BuySignal == TRUE, OrderSize := trade_size_shares]
```

If the rule specifies a cash amount, `getOrderSize(EntryPrice, trade_size_dollars, type = "Stocks")` divides that amount by the entry price. Decide how to round the result if you require whole shares.

### Futures contracts

*Buy four contracts. Each contract is worth 50 per point.*

```r
trade_size_contracts <- 4
futures_multiplier <- 50
price[BuySignal == TRUE, OrderSize := trade_size_contracts * futures_multiplier]
```

A one-point move changes the position's value by 200. The multiplier is already included in `OrderSize`. Apply it only once. If you use `getOrderSize()` for futures, it gives a contract count.

### Forex

*Trade one tenth of a standard lot of EUR/USD.*

```r
trade_size_lots <- 0.10
units_per_lot <- 100000
price[BuySignal == TRUE, OrderSize := trade_size_lots * units_per_lot]
```

The position is 10,000 EUR. A move of 0.0010 changes its value by 10 USD. The result is in the quote currency. The example makes no account-currency conversion.

### Adjust the size as volatility changes

The [ATR example](../examples/volatility_scaling.R) starts with the usual contract size and halves it when the current ATR exceeds a multiple of its five-bar average. The [volatility target example](../examples/volatility_target.R) varies the quantity inversely with estimated volatility and caps the amount invested.

## Exit rules

### Exit on a signal

*Close the long position at the next opening after a reverse crossover.*

```r
price[FastMA < SlowMA & PrevFastMA >= PrevSlowMA, exit_long := 1]
```

The value `1` closes all remaining units. Use `exit_short` for a short position. The signal uses the following `NextOpenTime` and `NextOpen` supplied by the strategy.

### Set a protective stop or a profit target

In the crossover, the percentage stop is calculated from the next opening price.

```r
price[BuySignal == TRUE, StopLoss := NextOpen * (1 - stop_loss_pct / 100)]
```

For a fixed cash budget on a long position, divide the amount by the position's value per point. In [boilerplate.R](../examples/boilerplate.R) the size is set before calculating the stop.

```r
price[BuySignal == TRUE, StopLoss := EntryPrice - stop_loss_amount / OrderSize]
```

With a fixed cash budget, reducing the position size allows a wider stop. A percentage stop keeps the same distance at a given entry price.

### Limit the holding period

To exit after ten strategy bars, put the following instruction on the entry row.

```r
price[BuySignal == TRUE, CLOSE_CANDLES_SINCE_ENTRY := 10]
```

The [multiple-exit strategy](../examples/multi_exit_conditions.R) combines a fixed stop, a target, a maximum holding period and an exit signal. The earliest eligible exit closes the position. `table(res$ExitReason)` shows which rules actually closed trades.

`TradeTimeLimit` is a separate elapsed-time limit from activation. Its default is four weeks. The crossover uses `lubridate::weeks(100000)` to put that limit beyond the sample so that it does not interrupt the trading rule.

## Partial exits

### Close half the position and let the rest run

When you sell half a position, the next exit applies to the quantity still held. Set `exit_long := 0.5` on the first signal row and `exit_long_2 := 1` on the later row. Use a new numbered column for each additional signal.

The [scheduled exits example](../examples/csv_demo_setup.R) prepares two-unit positions and closes them in two stages at the following bid openings. Run this block in a fresh session.

```r
library(TradeTesterR)
source(system.file("examples", "csv_demo_setup.R", package = "TradeTesterR"))

bt <- backtest(ex$dat, exit_fun = exit_TP_SL_signal,
               CloseTradeOnOppositeSignal = FALSE,
               AddToPosition = FALSE, verbose = FALSE)
res <- bt$results
res[, .(Order_ID, ExitTime, ExitAmount, CurrentPosSize, Returns)]
```

Each `Order_ID` appears twice. After the first sale, `CurrentPosSize` is one. After the second, it is zero. Both sales contribute to realised profit or loss. Together they count as one completed trade.

```r
plotTrades(bt, ex$price, trades = 1:3,
           indicators = c("upperBB", "lowerBB"))
```

![The first two exits belong to one position. The third belongs to the next position.](figures/legs.png)

`trades = 1:3` selects three exit rows. The bands are displayed for context. The setup schedules the exits independently of the bands.

### Set more than one profit target

*Sell half at the middle Bollinger Band and the rest at the upper band.*

```r
price[, targetorder_long_1 := midBB]
price[, targetorder_long_1_amount := .5]
price[, targetorder_long_2 := upperBB]
price[, targetorder_long_2_amount := 1]
```

In [the long strategy](../examples/boilerplate.R), each numbered level has a corresponding fraction of the remaining quantity. The [long and short version](../examples/mean_reversion_long_short.R) closes the entire short position at the middle band.

### Move a stop or target

A fixed `StopLoss` is set on the order row. To revise a level as the market changes, calculate a numbered stop or target on each decision row. The [dynamic exit strategy](../examples/dynamic_exits_trailing.R) follows the upper band with its target and places its moving stop below the previous low.

```r
price[, targetorder_long_1 := upperBB]
price[, targetorder_long_1_amount := 1]     # close the full position
price[, stoporder_long_1 := PrevLow - 0.8 * ATR]
price[, stoporder_long_1_amount := 1]       # close the full position
```

The stop in this rule can fall as well as rise. A separate fixed stop remains active. The revised levels take effect at `NextOpenTime`.

## How orders are filled

### Which price applies?

| Order | Execution price |
|---|---|
| Market entry | The price specified by the strategy. If the column is absent, the matched opening ask for a buy or bid for a short. |
| Buy limit or buy stop | The ask. An order already executable at the open fills at that opening quote. A later touch uses the specified level. |
| Sell limit or sell stop | The bid, with the same opening and touch rules. |
| Stop or target on a long position | The bid. A stop uses the low and a target uses the high. |
| Stop or target on a short position | The ask. A stop uses the high and a target uses the low. |
| Scheduled exit | The supplied `NextOpen` at `NextOpenTime`. It must match an observed bid or ask opening. |
| End of the simulation | The last eligible closing bid for a long or closing ask for a short. |

The crossover uses ask-derived `NextOpen` for market entries and reverse-cross exits, and the bid for a long protective stop. The [two-sided reversal](../examples/bollinger_reversal.R) also uses that next ask for short entries. Its short entry therefore has no spread deduction. Commissions, financing and additional slippage are excluded.

### What happens if the market opens beyond the order price?

Suppose a sell stop is set at 100 and the next eligible bid opens at 98. The short fills at 98. If the strategy specified its protective stop at 105, the distance to that stop is now seven points. The fixed level remains at 105.

Compare `EntryPrice` in `bt$orders` with the same field in `bt$results` for a given `Order_ID`. The former is the requested price and the latter is the simulated fill. Protective stops and targets that are already executable at an eligible opening also use the opening quote.

### What if both the stop and target are reached?

Opening events precede later touches. A trade opened within a bar cannot exit at that bar's earlier opening. When both fixed levels qualify in the same phase, the default is to mark `AmbiguousBar` and leave the exit price unknown. Charts and performance reports require a resolved result.

You can supply finer bars or test an explicit stop-first assumption. For the latter, add `exit_args = list(ambiguity = "stop_first")` to the existing `backtest()` call. This sets a simulation convention. The observed bar alone cannot establish the sequence.

### End a simulation on a specified date

To exclude the next year, add `end_time = as.POSIXct("2024-01-01", tz = "UTC")` to `backtest()` in the stock example. Only bars completed by the cutoff can contribute prices. Any remaining position is valued and closed at the last permitted close. See [time limits](#time-limits) for the distinction between the last close and the next opening.

## Evaluating strategy performance

Run the [futures crossover and report](../examples/ma_crossover.R). It sets starting capital to 10,000 and creates `price`, `bt` and `res`. Use these objects for the rest of this section.

### Examine a trade

Start with the individual trades before comparing summary statistics.

```r
res <- bt$results
table(res$ExitReason)
plotSingleTrade(bt, price, trade_num = 1,
                indicators = c("FastMA", "SlowMA"))
```

![The futures crossover enters at the opening after the signal and exits at the protective stop.](figures/trade.png)

Read the chart from the crossover to the entry, then follow the stop across the subsequent bars. For a trade with partial exits, `trade_num` selects an exit row. Use `plotTrades()` to display several rows.

### Inspect orders and fills

| Question | R object |
|---|---|
| Did the signal occur? | `price` contains the indicators and conditions. |
| Was an order sent? | `bt$orders` has one row per instruction, including expired and cancelled orders. |
| Which prices were available? | `bt$data` contains the execution bars and strategy fields. |
| How did the trade close? | `bt$results` has one row per exit, including partial exits. |

For a particular instruction, look up its `Order_ID` in both tables.

```r
bt$orders[Order_ID == 1]
res[Order_ID == 1]
```

An order without a fill has no matching exit. Order numbers start again in each backtest, so keep the window number when combining results.

### Profit and loss

```r
plotCumReturns(bt)
```

![Cumulative realised profit and loss for the synthetic futures strategy](figures/cash.png)

Each exit changes the total by `Side * (ExitPrice - EntryPrice) * abs(ExitAmount)`. The futures template has already included the multiplier in the position size. The result is a cash amount.

### Equity and drawdown

```r
analyze_performance(bt, initial_equity = 10000)
plotEquityCurve(bt, initial_equity = 10000)
```

![Realised equity and its percentage drawdown from the previous peak](figures/equity.png)

The upper panel adds realised gains and losses to the starting capital. The lower panel shows how far equity has fallen from its previous peak. For example, a position that loses value and recovers before it closes will show no interim drawdown on this curve.

Use `plotDashboard(bt)` for an overview or `plotReturnsDistribution(bt)` to examine the distribution of completed trades. For a report covering selected dates, pass the full backtest and specify `start` and `end` in `analyze_performance()`. This preserves earlier partial exits when a trade finishes in the reporting period.

## Walk-forward evaluation

A walk-forward test uses one period of prices to choose the strategy parameters and the following period to evaluate them. In the Bollinger Band example we vary the lookback period and the cash amount used to set the protective stop.

### Choose the parameters

The [worked example](../examples/boilerplate.R) starts with a 20-bar lookback and a stop amount of 2,000. The first search varies only the stop amount. The second varies both inputs. Give each column in the grid the name of the corresponding argument to `my_strat()`.

```r
opt_params_multi <- expand.grid(
  boll_n = seq(20, 100, by = 10),
  stop_loss_amount = seq(1000, 4000, by = 1000)
)
```

For example, to investigate a smaller range of band periods, change the sequence for `boll_n` in your working copy. The [smaller grid](../examples/boilerplate2.R) illustrates this with fewer values of both parameters.

### Fit the rule and test it on later prices

Pass the price table, the grid and `my_strat` to `optimizeStrategy()`. Here is the second search from `boilerplate.R` with the settings written out.

```r
bt_test <- optimizeStrategy(
  price, opt_params_multi, initial_equity = 100000,
  optimize_on = "net_profit",
  train_set_weeks = 52, test_set_weeks = 26,
  return_optimization_details = TRUE, strategy = my_strat
)
```

TradeTesterR selects the combination with the highest net profit over 52 weeks and uses those settings for the next 26 weeks. It then advances by 26 weeks and repeats the procedure. To select by a different objective, set `optimize_on` to `"profit_factor"`, `"sharpe"` or `"sortino"` before running the search.

### Run the complete example

The grid searches are optional because they run many backtests. To reproduce the figures, run the following block in a fresh session. It runs both searches and uses the result of the second one for the reports.

```r
library(TradeTesterR)
options(TradeTesterR.run_grids = TRUE)
source(system.file("examples", "boilerplate.R", package = "TradeTesterR"))
options(TradeTesterR.run_grids = FALSE)

bt_test$windows
isos_comparison$performance_comparison
isos_comparison$plots$time_series
plots$heatmap

stability <- analyzeParameterStability(bt_test)
stability$selected_parameters
stability$stability_metrics
```

In `boilerplate.R` the final result is `bt_test`. In `boilerplate2.R` it is `bt_test_multi`.

### Examine neighbouring settings

![Training net profit for combinations of the band period and protective stop amount](figures/training-grid.png)

The heatmap from `plotMultiParameter()` shows the training score for each combination. Read across a row to change one parameter while holding the other fixed. Look at nearby settings as well as the best cell. The selected values for successive periods are in `stability$selected_parameters`.

### Compare training and test periods

![Training and test profit per calendar day across successive walk-forward periods](figures/walk-forward.png)

`compareISOS()` pairs each training period with the subsequent test. The two periods have different lengths, so the chart compares profit per calendar day. A point above zero for training and below zero for testing means the selected settings lost money when applied to later prices. Use `bt_test$windows` to identify the dates and `bt_test$test_results` to inspect the trades for that period.

## All examples

All 16 strategies and the partial-exit setup run offline with synthetic prices by default. Choose a file, save a working copy and run it in RStudio. The two optimisation scripts run the base strategy until you [enable the parameter search](#walk-forward-evaluation).

| What you want to do | R scripts |
|---|---|
| Backtest with daily prices | [Stocks with optional Yahoo Finance download](../examples/yahoo_daily.R) |
| Use separate signal and execution timeframes | [Stocks](../examples/boilerplate_stocks.R) · [Futures](../examples/boilerplate_futures.R) · [Forex](../examples/boilerplate_forex.R) |
| Produce a trade report and equity curve | [Futures crossover](../examples/ma_crossover.R) |
| Trade in both directions | [Bollinger Band reversals](../examples/bollinger_reversal.R) · [Mean reversion](../examples/mean_reversion_long_short.R) |
| Place orders at specified prices | [Limit orders](../examples/trend_limit.R) · [Stop orders](../examples/stop_bracket_breakout.R) |
| Combine exits | [Fixed levels, time and signals](../examples/multi_exit_conditions.R) · [Moving targets and stops](../examples/dynamic_exits_trailing.R) |
| Vary the size of a position | [ATR scaling](../examples/volatility_scaling.R) · [Volatility target](../examples/volatility_target.R) · [Volatility regime](../examples/vix_regime.R) |
| Optimise a strategy | [Full parameter grid](../examples/boilerplate.R) · [Smaller parameter grid](../examples/boilerplate2.R) |
| Prepare a partial-exit example | [Scheduled exits, setup only](../examples/csv_demo_setup.R) · [Run the backtest](#partial-exits) |

## Reference

[Strategy fields](#strategy-fields) · [Timeframes](#timeframe-conventions) · [Order priority](#order-priority) · [Time limits](#time-limits) · [Performance](#performance-measures) · [Optimisation](#optimisation-settings) · [Function index](#function-index)

### Strategy fields

Each row submitted to `backtest()` represents one execution bar. Prepare a unique `POSIXct` opening time in `date` and the open, high, low and close for each quote side. `mergeAskBid()` names these `Open.a` through `Close.a` for the ask and `Open.b` through `Close.b` for the bid.

| Field | Use |
|---|---|
| `OrderSize` | A signed, nonzero quantity creates one instruction. Zero or `NA` creates none. One row can carry one entry. |
| `EntryType` | `"Market"`, `"Limit"` or `"Stop"`. The default is `"Market"`. |
| `EntryTime` | Requested activation, at or after the row time. Defaults to the next strategy boundary, or the next execution time where there is no strategy clock. |
| `EntryPrice` | Supply the trigger for a limit or stop. A market order can use the appropriate opening quote when the column is absent. |
| `EntryValidUntil` | Optional exclusive end for a pending order. |
| `CancelOrder` | Set to `TRUE` to cancel pending entries on that row. |
| `StopLoss`, `TakeProfit` | Fixed price levels attached to a filled position. Omit a column to omit that exit. |
| `NextOpenTime`, `NextOpen` | Time and price of the following observed opening. Set them on strategy rows only. |
| `exit_long`, `exit_short` | Fraction to close at the scheduled opening. Use suffixes such as `_2` for later reductions. |
| `targetorder_long_1`, `stoporder_long_1` | Updated levels with matching `_amount` columns and `NextOpenTime`. Use `short` for short positions. |
| `CLOSE_CANDLES_SINCE_ENTRY` | Maximum holding period counted using the strategy's `NextOpen` markers. |

Defaults for entry fields apply when a whole column is absent. An `NA` in a supplied column is a missing value. Use `OrderRuleTime` if an instruction originates from an earlier observation. A scheduled exit or an updated level cannot take effect before the row carrying it.

<details>
<summary>Names reserved for the backtest results</summary>

Keep `ExitTime`, `ExitPrice`, `ExitAmount`, `ExitReason`, `ExitPerc`, `CurrentPosSize`, `CurrentSize`, `OrigOrder`, `AmbiguousBar` and `AmbiguousEntry` out of the strategy inputs. See `?backtest` and `?exit_TP_SL_signal`.

</details>

### Timeframe conventions

**Strategy dates.** In the templates, `to.period()` groups observations into sessions and labels each daily row by its first observation. When a market reopens on Sunday evening, grouping by UTC date may give that session only a few hours. A Friday order for the next bar can then expire at midnight. Use exchange-session boundaries or an explicit `EntryValidUntil` if the order should cover Monday.

**Availability.** When combining sources, carry an indicator forward only while it is valid. For rules with release times, use the most recent release at or before the decision. A new entry is an event and should appear once. Keep the strategy's `NextOpenTime` and `NextOpen` markers on their original rows.

**Incomplete bars.** With `onlyComplete = TRUE`, `mergeHighLowTimes()` requires the final constituent observation at each UTC boundary. The helper infers the interval from the shortest spacing seen so far and assumes one minute for a lone first observation. Check the opening observations for gaps. Missing price rows are omitted with a warning. A partially formed final value may change with `onlyComplete = FALSE`. Weeks start on Monday. Supply the session convention for early closes yourself.

<details>
<summary>Trading sessions in the synthetic examples</summary>

The [futures generator](../generators/make_synthetic_oil_futures.R) produces 15-minute bars from 00:00 through 22:45 UTC on weekdays in 2016–2018, excluding 1 January and 25 December. The session closes at 23:00.

The [stock and Forex generator](../generators/make_synthetic_markets.R) covers weekdays in 2022–2024. The stock trades from 09:00 to 15:30 UTC and EUR/USD covers 24 hours. These fictional sessions omit holiday and daylight-saving adjustments. Each strategy sets its own spread.

</details>

### Order priority

**Activation and expiry.** `SourceTime` identifies the row that generated the order, or the supplied `OrderRuleTime`. A daily row can be labelled by its opening even when the signal uses its closing price. `ActivationTime` is the requested start. The order table records the price specified in the rule. In the results, `EntryTime` and `EntryPrice` record the fill.

If activation falls between execution bars, the next observed opening is the earliest opportunity to trade. Where only the execution clock exists, the instruction gets that bar. A supplied strategy boundary, explicit expiry, cancellation, time limit or simulation end can prevent the fill. The default expiry is the end of the eligible strategy bar.

**Competing entries.** With `AddToPosition = FALSE`, the first eligible fill cancels the other active alternatives. Expiry and cancellation occur before new activations at the same time. An opening fill precedes a later touch. If entries tie in the same phase, instruction order decides. Check `AmbiguousEntry`, `CompetingOrderIDs` and `WinnerOrder_ID` in `bt$orders`.

**Re-entry.** New entries are ignored while a position remains open, including after a partial exit. A protective exit prevents re-entry on the same execution bar even when filled at its open. A scheduled exit at an opening can permit a new entry there. With `AddToPosition = TRUE`, entries are evaluated independently. The engine does not combine them into a single account position.

**Opposite signals.** With the default `CloseTradeOnOppositeSignal = TRUE`, a sell instruction can close a long position or cancel a pending buy when the sell becomes active. The engine uses the sign of `OrderSize` and the activation time, even if the new entry price is missing. The crossover sets this option to `FALSE` and specifies the exit separately.

**Dynamic exits.** Numbered levels are evaluated within the trade. A level issued before the position opens may lie outside that interval. One dynamic exit can execute per bar. Openings take priority. Within the same phase the later evaluated level wins, with stops evaluated after targets. Each fraction is applied to the remaining quantity.

### Time limits

| Control | What it limits |
|---|---|
| `EntryValidUntil` | The time available to enter. The fixed stop and target remain active once the order fills. |
| `TradeTimeLimit` | Elapsed time since activation, including time spent waiting for a fill. |
| `CLOSE_CANDLES_SINCE_ENTRY` | Strategy bars from the fill. For a limit of N bars, the (N + 1)th available `NextOpen` marker at or after the fill is excluded. If that marker is missing, earlier observed exits still apply. |
| `end_time` | The entire simulation. The opening at this boundary is excluded. |

A bar crossing `end_time` is excluded. A close can carry the boundary timestamp because the preceding bar finishes then. The engine estimates bar duration from the median spacing of openings before the cutoff. Check this estimate for irregular observations.

An exit scheduled across a market closure can use the next observed opening within the simulation. If the series ends first, the remaining position closes on the final eligible bar. When a scheduled partial exit occurs exactly at the trade time limit and is admitted, the remaining units close at the same opening, on the bid for a long or ask for a short.

Custom exit functions must account for the full position and use observed execution times or a permitted closing boundary. If the function omits `CurrentPosSize`, the engine derives it from the exit quantities in time order.

### Performance measures

**Trades and dates.** In `analyze_performance()`, `start` and `end` include both UTC dates. Each partial exit contributes cash on its own date. The trade enters trade statistics once, on completion, with the combined profit or loss of all its exits. A custom ledger without `CurrentPosSize` treats the last supplied exit for an order as its completion. With no `Order_ID`, rows are counted separately.

**Equity and drawdown.** The daily series starts with the initial capital and includes weekends. Cash flows at the same time are combined before measuring drawdown. The default annualisation is 365 days. The [volatility sizing example](../examples/volatility_target.R) uses 252 sessions for its sizing calculation. For your own equity series use `bt$equity_curve` with `date` and `Equity`. The latest balance on a UTC date is used. Resolve conflicting balances at the same instant before analysis.

**Risk and return.** Profit factor is infinite with gains and no losses. It is undefined when both are zero. Sortino uses the root mean square of downside excess returns over all days, with zero downside on nonnegative days. At zero or negative equity, `nonpositive_equity` flags the result and CAGR, volatility, Sharpe and Sortino are unavailable. Cash profit, terminal return and drawdown remain available. The engine does not model liquidation or margin.

**Interest rates.** Set `risk_free` to an annual decimal rate or supply one annual rate per date in `date` and `rate`. The default `NULL` means zero. If any magnitude in a rate table exceeds one, the entire series is interpreted as percentages. Use consistent units.

### Optimisation settings

**Windows.** Each test follows its training period. The next window advances by the test length. The search stops when the test set has fewer than 100 rows. Positions are settled inside each window. If an exclusive end falls at midnight, the previous bar's terminal cash is counted once on the preceding day. The transaction timestamp is retained.

**Selection.** The first maximum in grid order wins a tie. A window without trades has zero net profit. If no value of the chosen metric is defined, the search reports an error. The detailed output records `optimize_on` and `selected_rows`. Pass `strategy = my_strat` explicitly. You can also supply a fixed `risk_free` series.

**Reports.** `compareISOS()` and `analyzeParameterStability()` use the saved selection by default. Older results default to net profit. Changing the metric in a report selects another training row only. Rerun the optimisation to test a different selection rule on subsequent data.

- `NetProfit_Degradation` and `Performance_Ratio` compare profit per calendar day. Fields beginning with `Raw_` retain the original totals. Missing durations prevent a daily comparison.
- Training net profit is reported even if selection used another metric. Out-of-sample Sharpe uses the recorded performance settings.
- Selected categorical values appear in the parameter table. Rankings and stability plots use numeric parameters. For a constant parameter, read the raw table or individual plot. A constant can retain its original units on the combined 0–1 chart.

<details>
<summary>Using a separate execution series in an optimisation</summary>

Each strategy call receives a copy of the window with an exclusive `execution_end` attribute. Within that call, `backtest()` applies the boundary even when the strategy uses a longer execution series. If you supply a different simulator or launch your own parallel workers, apply the same boundary there.

</details>

### Function index

Use R help for arguments and examples, for instance `?backtest`.

| Task | Functions |
|---|---|
| Download and convert prices | `load_data_from_yahoo()`, `dt_to_xts()`, `xts_to_dt()` |
| Prepare quotes and timeframes | `mergeAskBid()`, `mergeHighLowTimes()`, `getTimeFrameMins()`, `isLastCandleFinished()` |
| Size and execute orders | `getOrderSize()`, `backtest()`, `exit_TP_SL_signal()` |
| Measure performance | `analyze_performance()`, `calculateTradeMetrics()` |
| Inspect trades | `plotSingleTrade()`, `plotTrades()`, `plotReturnsTimeline()` |
| Examine profits and losses | `plotCumReturns()`, `plotReturnsDistribution()`, `plotReturnsHistogram()`, `plotWinLossPie()` |
| Review account performance | `plotEquityCurve()`, `plotPerformanceTable()`, `plotDashboard()` |
| Evaluate parameters | `optimizeStrategy()`, `plotMultiParameter()`, `compareISOS()`, `analyzeParameterStability()`, `getMode()` |

[Back to the first strategy](#backtesting-with-online-market-data-yahoo-finance) · [All examples](#all-examples) · [Installed Guide for 0.2.1](GUIDE.md) · [AGPL-3](../licenses/AGPL-3.txt)
