<p align="center"><img src="man/figures/logo.png" width="305" alt="TradeTesterR"></p>

<p align="center"><a href="#installation">Install</a> &nbsp; · &nbsp; <a href="#quick-start"><strong>Quick start</strong></a> &nbsp; · &nbsp; <a href="inst/guides/GitHub.md"><strong>TradeTesterR Guide</strong></a> &nbsp; · &nbsp; <a href="#all-examples">All examples</a> &nbsp; · &nbsp; <a href="#scope">Supported features</a></p>

**TradeTesterR** is an R package for writing and backtesting trading strategies. Its English-like syntax lets you express a trading rule in much the same way you would describe it. Inside `my_strat()`, each indicator, signal and order becomes a column you can inspect alongside the prices.

You can generate signals on one timeframe and simulate trades on another, for example by applying a daily strategy to intraday prices.

## Installation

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

## Quick start

### Backtesting with online market data (Yahoo Finance)

**Buy 100 shares of Apple** at the next open when the 20-day moving average crosses above the 50-day moving average. Sell at the next open after a reverse crossover, or sooner if the price reaches a 2% stop.

Run the following block in RStudio. It downloads daily AAPL prices from Yahoo Finance and uses them for both signals and execution. An internet connection is required.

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

The `price` table shows when the averages crossed. `bt$orders` shows which orders filled. In `res` you can see how each position closed and the profit or loss on each exit.

[Open the complete R script](inst/examples/yahoo_daily.R) · The saved script runs offline on simulated prices by default. Change `use_yahoo` to `TRUE` to use Yahoo Finance as above.

### Plot a trade

After a position has closed, plot its entry and exit against the two moving averages.

```r
plotSingleTrade(bt, price, trade_num = 1,
                indicators = c("FastMA", "SlowMA"))
```

The chart below uses the **bundled synthetic stock**. Running the command above after the Yahoo example plots your AAPL trade.

![A daily crossover on simulated prices. The long entry follows the crossover and the protective stop closes the trade.](inst/guides/figures/stocks.png)

### Change the trading rule

To try a faster crossover and a wider stop, replace the call to `my_strat()` with the one below. Run the whole example again so each set of rules starts with a fresh price table.

```r
bt <- my_strat(price, fast_period = 10, slow_period = 30, stop_loss_pct = 3)
```

[How to write your own strategy](inst/guides/GitHub.md#writing-a-strategy) · [Prices and spread assumptions](inst/guides/GitHub.md#prices-and-spreads)

## Using separate signal and execution timeframes

A strategy can make decisions once a day and check orders throughout the next session. For example, a moving average needs only the daily closes. A protective stop can be reached between those closes.

Keep the crossover rule and change the bars used to simulate execution. Both scripts below start from the same **synthetic stock prices**.

| Strategy timeframe | Execution timeframe | Complete strategy |
|---|---|---|
| Daily | Daily | [Stock crossover](inst/examples/yahoo_daily.R) with `use_yahoo <- FALSE` |
| Daily | 15 minutes | [Stock crossover with intraday execution](inst/examples/boilerplate_stocks.R) |

If a daily bar reaches both a stop and a target, its high and low cannot establish the order of events. Finer bars can resolve the sequence when the two prices are reached in different bars.

[Prepare your own data](inst/guides/GitHub.md#preparing-prices) · [Combine timeframes](inst/guides/GitHub.md#using-separate-signal-and-execution-timeframes)

## Trading with limit orders

A crossover tells you when to trade. A limit order also specifies the price you are prepared to accept.

In this futures example the trend determines the direction of the trade. When the close is above the 20-day exponential moving average, place a buy limit at the previous day's low. Below the average, place a sell limit at the previous day's high.

[Open the complete limit strategy](inst/examples/trend_limit.R) · [How long an order remains active](inst/guides/GitHub.md#order-validity)

<details>
<summary>View the entry rules in my_strat()</summary>

The long and short orders use the same contract size. Only a long position has a protective stop in this strategy.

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

</details>

## Trading with stop orders and multiple exit conditions

To trade a downward breakout, place a sell stop at the previous lower Bollinger Band. Attach a protective stop and a profit target. Close the remaining position after five strategy bars.

[Open the complete stop strategy](inst/examples/stop_bracket_breakout.R) · [Combine exit rules](inst/guides/GitHub.md#exit-rules)

<details>
<summary>View the short entry and exits in my_strat()</summary>

The negative `OrderSize` opens a short position. Its protective stop is above the entry level and its target is below.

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

</details>

## Evaluating strategy performance

The [futures crossover](inst/examples/ma_crossover.R) includes a trade report and an equity curve. After running that script, use the same starting capital for the report and the chart.

```r
analyze_performance(bt, initial_equity = 10000)
plotEquityCurve(bt, initial_equity = 10000)
```

![Realised equity and drawdown for the synthetic futures crossover](inst/guides/figures/equity.png)

Equity changes as trades close, including partial exits. Drawdown here measures declines in realised equity. Price fluctuations in open positions are excluded.

[Inspect individual trades](inst/guides/GitHub.md#evaluating-strategy-performance) · [Walk-forward optimisation](inst/guides/GitHub.md#walk-forward-evaluation)

## Position sizing across different markets

The three templates use the same crossover rule. Choose a template and set the quantity in the formula for `OrderSize`.

| Market | Long position | Expression for `OrderSize` |
|---|---|---|
| [Stocks](inst/examples/boilerplate_stocks.R) | 100 shares | `trade_size_shares` |
| [Futures](inst/examples/boilerplate_futures.R) | 4 contracts at 50 per point | `trade_size_contracts * futures_multiplier` |
| [Forex](inst/examples/boilerplate_forex.R) | 0.10 lot of 100,000 units | `trade_size_lots * units_per_lot` |

[Long and short positions, multipliers and variable sizing](inst/guides/GitHub.md#position-sizing)

## All examples

All 16 strategies and the partial-exit setup run offline with synthetic prices by default. Choose a file, save a working copy and run it in RStudio. The two optimisation scripts run the base strategy until you [enable the parameter search](inst/guides/GitHub.md#walk-forward-evaluation).

| What you want to do | R scripts |
|---|---|
| Backtest with daily prices | [Stocks with optional Yahoo Finance download](inst/examples/yahoo_daily.R) |
| Use separate signal and execution timeframes | [Stocks](inst/examples/boilerplate_stocks.R) · [Futures](inst/examples/boilerplate_futures.R) · [Forex](inst/examples/boilerplate_forex.R) |
| Produce a trade report and equity curve | [Futures crossover](inst/examples/ma_crossover.R) |
| Trade in both directions | [Bollinger Band reversals](inst/examples/bollinger_reversal.R) · [Mean reversion](inst/examples/mean_reversion_long_short.R) |
| Place orders at specified prices | [Limit orders](inst/examples/trend_limit.R) · [Stop orders](inst/examples/stop_bracket_breakout.R) |
| Combine exits | [Fixed levels, time and signals](inst/examples/multi_exit_conditions.R) · [Moving targets and stops](inst/examples/dynamic_exits_trailing.R) |
| Vary the size of a position | [ATR scaling](inst/examples/volatility_scaling.R) · [Volatility target](inst/examples/volatility_target.R) · [Volatility regime](inst/examples/vix_regime.R) |
| Optimise a strategy | [Full parameter grid](inst/examples/boilerplate.R) · [Smaller parameter grid](inst/examples/boilerplate2.R) |
| Prepare a partial-exit example | [Scheduled exits, setup only](inst/examples/csv_demo_setup.R) · [Run the backtest](inst/guides/GitHub.md#partial-exits) |

## Scope

TradeTesterR simulates historical orders using the bars and quotes you supply. The examples specify a spread. They exclude commissions, financing and additional slippage. See [order execution](inst/guides/GitHub.md#how-orders-are-filled) for the pricing rules.

<details>
<summary>Supported features and limitations</summary>

| Theoretical method or capability | Package interface | Status | Boundary / evidence |
|---|---|---|---|
| Market orders | `backtest()`, `EntryType="Market"` | **Implemented and tested** | Execution uses supplied or next-bar price; no liquidity model. |
| Limit orders | `backtest()`, `EntryType="Limit"` | **Implemented with stated limitations** | bid/ask bar threshold; unfilled/cancelled instructions retained in `orders`. Default next-strategy-bar expiry. No order-book or fill-quantity model. |
| Stop orders | `backtest()`, `EntryType="Stop"` | **Implemented and tested** | Crossed eligible openings use ask for buys and bid for sells; later intrabar touches use the threshold approximation. No order-book or general slippage model. |
| Stop-limit orders | No dedicated branch | **Not implemented** | No stop-limit branch. Such orders must not be passed to the current engine. |
| Next-bar activation | `EntryTime`; sparse `NextOpenTime`/`NextOpen` clock | **Implemented with stated limitations** | Default uses the next strategy boundary when supplied, otherwise the next execution timestamp. Explicit strategy timestamps remain the caller's responsibility. |
| Dual-timeframe execution | Execution table passed to `backtest()`; `mergeHighLowTimes()` | **Implemented with stated limitations** | Engine consumes a prepared table. Indicators from `mergeHighLowTimes()` are available at the fine bar close. Act at the next eligible opening. |
| Ask/bid spread treatment | `mergeAskBid()` and ask/bid OHLC fields | **Implemented and tested** | Exact same-frequency intersection; the spread series must be supplied. |
| Commissions | No commission argument in `backtest()` | **Future extension** | `Returns = Side * (ExitPrice - EntryPrice) * abs(ExitAmount)` has no commission deduction. |
| Slippage | No slippage model | **Not implemented** | The observed-opening convention for crossed stops is implemented; additional slippage, liquidity and market impact are not modelled. |
| Market impact | No interface | **Future extension** | No participation, liquidity, or price-impact function in execution. |
| Partial exits | `exit_TP_SL_signal()` | **Implemented and tested** | Positions can close in multiple exit legs; partial exits do not establish partial entry fills. |
| Partial fills | No entry-fill quantity interface | **Not implemented** | Partial position exits do not establish partial entry fills. |
| Order rejection | Instruction audit in `bt$orders` | **Not implemented as a broker model** | Records invalid, ignored, cancelled and unfilled instructions, but does not model exchange/broker rejection. |
| Multiple profit targets | Numbered `targetorder_*_N` and amount fields | **Implemented and tested** | Numbered targets are conditional exit instructions, not guaranteed fills. Ledger rows record executed exit legs rather than declared targets or necessarily whole trades. |
| Trailing stops | Numbered `stoporder_*_N` fields | **Implemented with stated limitations** | `R/exit_strategies.R` consumes caller-created levels and shifts via `NextOpenTime`; causal input preparation is required. |
| Time exits | `TradeTimeLimit`, `CLOSE_CANDLES_SINCE_ENTRY` | **Implemented with stated limitations** | Candle counting uses nonmissing `NextOpen` rows, so this marker must remain sparse. Time, horizon and data-end exits have separate labels; missing future markers no longer discard observed exits. |
| Pyramiding | `AddToPosition=TRUE` | **Implemented with stated limitations** | Allows overlapping entry processing; no consolidated account exposure/margin ledger. |
| Stock sizing | `getOrderSize(type="Stocks")` | **Implemented with stated limitations** | Dollar amount / price; fractional result, without rounding/lot validation or account-aware allocation. |
| Futures contract sizing/multiplier | `getOrderSize(type="Futures", contract_multiplier=...)` | **Implemented with stated limitations** | Sizing arithmetic exists; backtest P&L has no separate contract-multiplier parameter. Scripts must state the units encoded in `OrderSize`; the crossover example already includes its multiplier of 50. |
| Percentage-of-equity sizing | No dedicated interface | **Not implemented** | Caller can compute an order size, but the engine does not update it automatically from equity. |
| Volatility-based sizing | `inst/examples/volatility_target.R`, `volatility_scaling.R` | **Implemented with stated limitations** | Script arithmetic using ATR/volatility and fixed budgets; not a general account-level sizing API. |
| Kelly sizing | No exported or internal implementation found | **Not implemented** | Kelly theory is outside the implemented API. |
| Leverage and margin accounting | `getOrderSize(leverage=...)` only | **Not implemented** | Leverage enters sizing arithmetic; no borrow funding, margin requirement, liquidation or margin-call ledger. |
| Short positions | Negative `OrderSize` | **Implemented and tested** | Negative orders represent short positions; no stock borrow or funding costs. |
| Walk-forward optimisation | `optimizeStrategy()` | **Implemented with stated limitations** | Explicit strategy and frozen risk-free inputs; recorded contiguous windows. See the [window rules](inst/guides/GUIDE.md#entry-exit-and-window-policies). |
| Parameter-stability diagnostics | `analyzeParameterStability()`, `compareISOS()` | **Implemented with stated limitations** | `compareISOS()` groups partial-exit legs sharing an `Order_ID` and counts them as one trade within each backtest; IS/OOS use the same metrics and profit per calendar day. Descriptive only, without statistical guarantees. Without an `Order_ID` column, custom-ledger rows are counted separately; distinguish IDs by run/window when pooling ledgers (see [GUIDE.md](inst/guides/GUIDE.md)). |
| Monte Carlo simulation | No interface found | **Not implemented** | Monte Carlo research is outside the implemented API. |
| Live brokerage/exchange connectivity | No interface | **Future extension** | Historical simulation only. |
| Tick-level/queue-priority execution | No queue/order-book model | **Future extension** | Accepting finer timestamps does not implement queue priority or tick-level fill mechanics. |

</details>

## Licence and citation

Copyright © 2025–2026 Alberto Pallotta. TradeTesterR 0.2.1 is distributed under the [GNU Affero General Public License, version 3](inst/licenses/AGPL-3.txt).

Use `citation("TradeTesterR")` in R for the installed package's citation and BibTeX entry. Record the version you ran. For 0.2.1, the package title is *TradeTesterR: Educational Backtesting Framework for Quantitative Trading Strategies* by Alberto Pallotta.
