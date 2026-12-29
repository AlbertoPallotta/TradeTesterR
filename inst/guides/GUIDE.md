# TradeTesterR Guide

Write your trading rules in `my_strat()`. Each rule adds a column to
`price`, so you can read the signal, the order and the position size
alongside the prices that generated them.

**Moving-average crossover.** Buy four futures contracts at the next open
when the 20-day average crosses above the 50-day average. Exit at the next
open after a reverse cross, or sooner if the 2% stop is hit.

The [complete futures script](../examples/boilerplate_futures.R) uses
daily signals and 15-minute execution bars. To run it unchanged, open the
script in RStudio and choose **Source** in a fresh session. To adapt it,
change the size in step 1 and the rules in step 3.

## 1. Set position size and spread

```r
trade_size_contracts <- 4
futures_multiplier   <- 50
spread <- 0.04
```

Each contract earns or loses 50 per point. Four contracts give an
`OrderSize` of 200. The spread is in price units. These are assumptions
for a simulated contract.

## 2. Prepare the prices

Use `price` for the daily rules and `ask` for the 15-minute execution
prices. Both come from the same synthetic series. The script keeps each
bar's price and timestamp together and labels each day by its first bar.

<details>
<summary>Show the R setup for the two timeframes</summary>

If you are copying the example into a new script, run this block before
defining `my_strat()`. The complete script already includes it.

```r
library(TradeTesterR)
library(data.table)
library(xts)
library(TTR)

df <- readRDS(system.file("extdata", "synthetic_oil_futures_15min.rds",
                          package = "TradeTesterR", mustWork = TRUE))
price_small <- df[, .(date, Open, High, Low, Close)]
setkey(price_small, date)

ask <- xts(price_small[, .(Open, High, Low, Close)], order.by = price_small$date)
daily <- to.period(ask, period = "days", k = 1, indexAt = "startof",
                   name = NULL, drop.time = FALSE)
price <- data.table(date = index(daily), coredata(daily))
setkey(price, date)
```

</details>

## 3. Write the rules

Read the buy condition from left to right. The fast average is above the
slow average today and was at or below it yesterday. Only the crossing
day generates a buy signal.

```r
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

  # Four contracts at 50 per point give 200 per point in total.
  price[BuySignal == TRUE, OrderSize := trade_size_contracts * futures_multiplier]

  # 4. Execute the strategy ----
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
```

`BuySignal` records the decision at the daily close. `EntryTime` schedules
the order. `EntryPrice` supplies the next opening price for the market
entry. Keep `NextOpen` out of the signal because it is unknown at the
close. The stop is set from that opening.

## 4. Execute the strategy

The last block of `my_strat()` constructs the bid, joins the daily
instructions to the 15-minute bars and calls `backtest()`. You can leave
that block unchanged when editing the trading rules.

```r
bt  <- my_strat(price)
res <- bt$results
```

The reverse crossover closes the long through `exit_long`. Here a scheduled
exit uses the ask-derived `NextOpen` and a protective stop uses the bid.
The simulated spread therefore applies differently to the two exits.
The example includes no commission, financing or general slippage charge.

## 5. Inspect the results

Type `res` in the console or open it with `View(res)` in RStudio.
To see how the trades closed and how much they earned or lost, run

```r
table(res$ExitReason)
sum(res$Returns)
```

With the bundled futures prices, eight trades hit the stop and one closed
on the reverse crossover. The nine trades total **-1,655.08**.

| First trade | Value |
|---|---|
| Signal | 21 March 2016, after the daily close |
| Entry | 22 March at 56.88 |
| Stop | `56.88 * (1 - 2 / 100)` = 55.7424 |
| Exit | 14 April, in the 15-minute bar beginning at 16:30 UTC |
| Realised P&L | `(55.7424 - 56.88) * 200` = **-227.52** |

`OrderSize` already includes the multiplier. Changing four contracts to
two halves this loss to 113.76 and leaves the stop price unchanged.
Run the whole script again after changing the inputs. The rules write to
`price` by reference, so rebuilding the table clears the previous signals.

To see the first trade against both averages, run

```r
plotSingleTrade(bt, price, trade_num = 1,
                indicators = c("FastMA", "SlowMA"))
```

**When a signal produces no trade**, start with `price` to check the
condition. Then look at `bt$orders` for the instruction and its
`Disposition`. The exit ledger `res` only shows positions that had an
exit. Use `bt$data` to check the execution prices.

## Futures, stocks and Forex

The three crossover scripts use the same entry and exit rules. Set
the units in the parameter block and write the calculation in the order.

| Market | Expression after `OrderSize :=` | Example long position |
|---|---|---|
| [Futures](../examples/boilerplate_futures.R) | `trade_size_contracts * futures_multiplier` | Four contracts at 50 per point earn 400 on a two-point rise. |
| [Stocks](../examples/boilerplate_stocks.R) | `trade_size_shares` | 100 shares earn 200 USD on a move from 50 to 52. |
| [Forex](../examples/boilerplate_forex.R) | `trade_size_lots * units_per_lot` | 0.10 lot of 100,000 EUR earns 10 USD when EUR/USD moves from 1.1000 to 1.1010. |

A positive size buys. A negative size sells short. In the Forex script
the quantity is in base currency and P&L is in quote currency. The script
does not convert account currencies or model financing or margin.

## Daily stocks and Yahoo Finance

Use [boilerplate_stocks.R](../examples/boilerplate_stocks.R) for daily
signals with 15-minute execution. Use [yahoo_daily.R](../examples/yahoo_daily.R)
to run the same strategy with daily execution. Both scripts start with the
same synthetic stock prices. Run them separately and inspect `res` after
each run.

| Execution bars | First stop price | What the timestamp tells you |
|---|---|---|
| 15 minutes | 114.8854 | The stop was reached in the bar beginning at 12:00 UTC on 8 April 2022. |
| Daily | 114.8854 | The stop was reached on 8 April 2022. The time within the day is unknown. |

A daily bar can contain both a target and a stop. Its high and low alone
cannot tell you which came first. You can keep the daily signal and use
finer execution bars when the order of those events matters.

### Use a different data source

For an optional free daily source, open `yahoo_daily.R` and change
`use_yahoo <- FALSE` to `use_yahoo <- TRUE`. Run the full script with an
internet connection. It requests one symbol using the existing loader.

```r
df <- load_data_from_yahoo("AAPL", from = "2022-01-01", to = "2025-01-01")
```

Change the symbol or dates in that line. The script uses the returned
OHLC prices, keeps `Adjusted` separate and assumes a spread of 0.02 for
100 shares. It does not add dividends. Check coverage, splits, missing
dates and the provider's terms. Set `use_yahoo` back to `FALSE` for the
offline run. No provider history is bundled.

## Other trading rules

### Bollinger Band reversals

In [bollinger_reversal.R](../examples/bollinger_reversal.R), a close
through the lower band generates a buy. A close through the upper band
generates a short entry. Both comparisons use today's band levels.

```r
price[, BuySignal := Close <= lowerBB & PrevClose > lowerBB]
price[, SellSignal := Close >= upperBB & PrevClose < upperBB]

price[Close > upperBB, exit_long := 1]
price[Close < lowerBB, exit_short := 1]
```

A close above the upper band exits a long. A close below the lower band
exits a short. The new entry must qualify separately. The script uses
the same ask-derived `NextOpen` for both market entries and scheduled
exits, so it charges no spread on a short sale at entry.

### Trend-following limit orders

In [trend_limit.R](../examples/trend_limit.R), the close relative to
the 20-day exponential average sets the direction. Use yesterday's low
as the buy limit and yesterday's high as the sell limit. The following
lines from the strategy specify the long entry.

```r
price[BuySignal == TRUE, EntryType := "Limit"]
price[BuySignal == TRUE, EntryPrice := PrevLow]
price[BuySignal == TRUE, OrderSize := trade_size_contracts * futures_multiplier]
price[BuySignal == TRUE, StopLoss := PrevLow - stop_loss_amount / OrderSize]
```

Each limit is eligible for the next observed session. The long stop
is `2000 / (4 * 50) = 10` points below the requested limit. The 2,000
covers the entire position. Gaps can change the realised loss. The short
rule has a band exit and no fixed stop.

The synthetic run generates orders on both sides, yet all 26 fills are
short. Inspect `bt$orders`. Every buy becomes active during an open
position (`ignored_holding`). Other limits expire untouched
(`expired_entry_bar`). The last signal lacks a next opening
(`invalid_instruction`).

### Partial exits and parameter search

[boilerplate.R](../examples/boilerplate.R) and
[boilerplate2.R](../examples/boilerplate2.R) combine a band entry,
a cash stop and two targets. With a fixed cash budget, reducing the
number of contracts widens the stop distance. A percentage stop keeps
the same distance at a given entry price.

Inspect `base_price`, `bt$orders` and `res` before running a grid. Set
`options(TradeTesterR.run_grids = TRUE)` before sourcing either script
to run the parameter searches. Set it back to `FALSE` afterwards.
`first_window` contains training scores and
`isos_comparison$performance_comparison` shows the later tests.

## Data and execution reference

### Choosing data for your backtest

The fictional futures instrument trades
from 00:00 to 23:00 UTC on weekdays, with breaks over weekends, 1 January
and 25 December. Each session contains 92 opening-labelled 15-minute bars
from 00:00 through 22:45. The dates span 2016 through 2018. Both prices and
volume are simulated. The examples treat prices as asks and subtract 0.04
for bids. The simulated stock has 26 bars from 09:00 to 15:15 UTC and
EUR/USD has 96 from 00:00 to 23:45 UTC each weekday in 2022-2024. The
assumed spreads are 0.02 and 0.0001 respectively. These invented schedules
omit exchange holidays and daylight-saving adjustments for stocks and FX.

Choose a resolution that lets you test the decisions your strategy makes.
TradeTesterR accepts different bar intervals. A daily moving-average rule can
use daily closes and enter at the next observed open. If a daily bar opens at
100, reaches 110 and 90, and closes at 102, both a 105 target and a 95 stop
were within reach. The daily record leaves their order unknown. Finer execution
bars can narrow that uncertainty while you keep your daily signal rules.

The [Yahoo Finance example](#daily-stocks-and-yahoo-finance) uses `tidyquant`
for optional daily requests. Other sources may provide finer execution bars.

The returned `open_time` is a UTC midnight label for the date. Do not assume
the exchange opened then or that the close was available then. Establish the
session times and publication times before joining sources. Keep the separate
`Adjusted` column distinct from the OHLC fields. The wrapper supplies no
historical bid/ask spread. Specify the quotes or spread assumption yourself.

In [vix_regime.R](../examples/vix_regime.R) the second series is a fictional
volatility index. A reading released at 21:00 is available for the 23:00
decision. The join uses the most recent release by `DecisionTime`, carries it
over a missing day and skips entries before the first release. The next opening
is the earliest entry. This example uses no external index history.

### Partial exits

The [scheduled example](../examples/csv_demo_setup.R) uses the first 160
synthetic futures bars. Each position starts with two units. The first
signal, `exit_long = 0.5`, closes half. A later `exit_long_2 = 1` closes
the balance. Three entries therefore produce six rows in `res`.

<details>
<summary>Run the scheduled partial exits in a fresh R session</summary>

```r
library(TradeTesterR)
library(TTR)
source(system.file("examples", "csv_demo_setup.R", package = "TradeTesterR"))

bt <- backtest(ex$dat, exit_fun = exit_TP_SL_signal,
               CloseTradeOnOppositeSignal = FALSE,
               AddToPosition = FALSE, verbose = FALSE)
res <- bt$results

analyze_performance(bt, initial_equity = 10000)
plotEquityCurve(bt, initial_equity = 10000)
plotSingleTrade(bt, ex$price, trade_num = 1, window_days = 10,
                indicators = c("upperBB", "lowerBB"))
```

</details>

The assumed spread is 0.04. Each signal column acts once per position,
even if the condition stays true. A second 50% signal in another column
would close half the balance. The same rule applies to `exit_short`.
Here the bands are displayed for context and the first 19 bars are
warm-up observations. The entries are scheduled independently of the
bands. Annualised statistics have little meaning for such a short run.

### Fields and defaults

Use the fields appropriate to your strategy.

| Role | Fields and behaviour |
|---|---|
| Core prepared input | Unique, nonmissing POSIXct `date`, signed `OrderSize`, and the ask/bid OHLC fields needed by the entry and exit rules (`Open.a` through `Close.a`, and `.b` counterparts). Supply both complete OHLC sides for the default workflow. Raw OHLC alone is not this execution table. |
| Entry events | Nonzero `OrderSize` emits an instruction; zero or `NA` does not. Positive size buys, negative size sells short. Do not forward-fill it across execution rows. |
| Defaults when entire columns are absent | `EntryType` defaults to `"Market"`; `EntryTime` uses the next strategy boundary or execution timestamp; `EntryPrice` is derived from the appropriate ask/bid opening. These defaults do not repair missing values within an explicitly supplied column. Supply the intended threshold for a limit or stop order. |
| Optional fixed exits | `TakeProfit` and `StopLoss` are price levels; omitting these columns disables the corresponding fixed bracket. `TradeTimeLimit`, signal exits and the run boundary are separate mechanisms. |
| Conditional exit inputs | Scheduled `exit_long`/`exit_short` fractions use `NextOpenTime` and a matching observed opening price in `NextOpen`. Numbered target/stop columns require their corresponding `_amount` and `NextOpenTime` fields. `CLOSE_CANDLES_SINCE_ENTRY` needs the sparse `NextOpen` clock. |
| Optional timing controls | `EntryValidUntil`, `CancelOrder` and `end_time` define additional expiry/cancellation/horizon rules; see the [clock and execution conventions](#instructions-states-and-clocks). |

The **strategy clock** defines when rules become available; the **execution clock**
contains the bars on which orders can fill. The moving-average example
uses daily strategy bars and the supplied 15-minute execution bars; the clocks
coincide in the supplementary scheduled example.
For coarser strategy rules joined to finer bars, keep `NextOpenTime`/`NextOpen`
as sparse clock markers and do not forward-fill them. Any state alignment must
respect availability; finer execution bars cannot make future inputs available.
The [clock and execution conventions](#instructions-states-and-clocks) explain default expiry,
same-bar assumptions and why entry instructions differ from persistent state.

`OrderSize` fixes the P&L units: the engine computes
`Side * (ExitPrice - EntryPrice) * abs(ExitAmount)` without a separate contract
multiplier. The main example uses 4 × 50 = 200 price-unit exposure; the
supplementary scheduled example uses two price-unit quantities. For futures, state
whether the multiplier is encoded in quantity or applied once in post-processing;
do not apply it twice. `getOrderSize(type="Futures")` returns contract-count
arithmetic, not automatic engine multiplier or margin handling. See
[units and performance](#units-and-performance).

The crossover strategy explicitly disables opposite-signal closure; the public default
is `TRUE`. `AddToPosition=FALSE` is the default, and the default time limit is four
weeks from activation. The crossover uses
`TradeTimeLimit = lubridate::weeks(100000)` to keep that four-week limit
out of this example. The example reports realised exit P&L. Unrealised
drawdowns between exits are excluded. Follow `Order_ID` and remaining
quantities to group partial exits into a trade.

### Reading the plots

`plotTrades(trades=...)` and `plotSingleTrade(trade_num=...)` index rows of the
exit ledger. Partial exits therefore give multiple rows for one `Order_ID`, and
the single-row title describes that leg's P&L. In the supplementary scheduled example,
`trade_num=1` displays
the first half exit. To see both exits from the first order and the first
exit from the next order on a chart, run
`plotTrades(bt, ex$price, trades = 1:3, indicators = c("upperBB", "lowerBB"))`.
Each overlay uses its own values. Read the P&L in the quantity units above.

## Instructions, states and clocks

An order instruction is an event. `OrderSize`, entry fields and attached fixed TP/SL are emitted once. The engine then copies that fixed bracket over the bars evaluated for the trade. A missing ATR on other bars is not, by itself, evidence of wrong execution.

The internal `.align_daily_rules()` has a separate state allowlist. It selects the last rule with `AvailableAt <= execution date` and retains it only before `ValidUntil`. Its state behaviour is a bounded backward as-of join. It never applies LOCF to `OrderSize`. It preserves the execution timestamps and rejects duplicate or overlapping rules. The fields `RuleTime` and `OrderRuleTime` identify the source observation; `EntryTime` is the actual activation/fill timestamp, and `ExitTime` is used for realised P&L.

Unfilled entries expire at the end of the strategy bar in which they become eligible, even when no new signal appears. A new signal creates a new instruction at its newly calculated level. Sparse `NextOpenTime` or `NextOpen` markers define the strategy clock; with neither, execution bars are the only available clock. With no supplied strategy clock, an activation between execution timestamps is eligible from the first observed opening at or after activation and expires at the following execution boundary. This fallback never extends a supplied strategy boundary or `EntryValidUntil`, and never overrides cancellation, opposite-signal closure, TTL or the run horizon. The audit retains the original activation time. Do not forward-fill these clock markers. Four-hour and weekly clocks are tested as well as daily clocks. The optional `EntryValidUntil` timestamp supplies an explicit exclusive expiry; the alignment helper sets it from `ValidUntil`. Entry expiry and `CancelOrder` never remove the fixed protection of a filled position. An instruction without any observed execution bar in its interval remains unfilled or is reported unplaced by the alignment helper.

A row carrying an instruction cannot activate it before its own timestamp.
For example, a scheduled exit or numbered target or stop written at 10:04
cannot take effect at 10:02. Its `NextOpenTime` must be at least 10:04.
An earlier `OrderRuleTime` can record the origin of a rule. Use `EntryTime`
for activation and keep engine output names such as `ExitPrice` and `ExitTime`
out of strategy inputs. See `?backtest` for the reserved names.

`mergeHighLowTimes()` keeps the fine execution rows. It attaches an indicator
at the close of a fine bar once the larger bar has ended. For example, a
15-minute close from minutes 10:00 through 10:14 can be displayed on the
five-minute bar labelled 10:10. Use it from the 10:15 opening, never at 10:10.
Keep `onlyComplete = TRUE` to require the final constituent at each UTC
boundary. For a regular feed with gaps, the helper estimates the interval
from the shortest spacing seen by the end of each larger bar. It assumes
one minute for a lone initial observation. Missing observations at the
start can make the inferred interval too long. Check your input grid.
Later gaps cannot revise an earlier completed period. Incomplete price
rows are omitted with a warning. UTC weeks start on Monday. The helper
cannot infer an exchange's early close.
For the synthetic 23:00 close the scripts explicitly group observed sessions
with `to.period()`. The daily date label marks the first observation.

A Sunday reopening can form a short strategy bar ending at midnight. A Friday
order eligible on Sunday can therefore expire before Monday. Use an appropriate
session clock or explicit `EntryValidUntil` if the rule should also cover Monday.

## Entry, exit and window policies

Market entries use a supplied price or a matched opening price. A buy stop already crossed at an eligible opening fills at ask open; a sell stop fills at bid open. A stop first touched later inside the execution bar retains the threshold-price approximation. A buy limit already marketable at an eligible opening fills at ask open at or below its limit; a sell limit uses bid open at or above its limit. Later intrabar touches retain the limit threshold. There is no general slippage, commission, liquidity, partial-entry-fill, broker rejection or margin model. The model does not infer the order of all movements within an OHLC bar.

For a held long position, fixed/dynamic protective stops and targets use bid prices for both triggering and closing; for a short position, they use ask prices. An order already executable at an eligible opening uses that opening quote. This gives crossed targets opening-price improvement as well as crossed stops their available opening fill. This is the package's explicit quote-based trigger convention; live brokers and exchanges may instead use last-trade or other trigger methods. Updating a dynamic level only after a strategy bar closes remains a deliberate strategy rule. The update takes effect at its supplied `NextOpenTime`; it never applies retrospectively. A separate fixed `StopLoss`, if supplied, remains attached to its trade. An earlier intrabar stop touch is not postponed to the next opening. A position first entered intrabar cannot receive a protective exit at that same bar's earlier opening. This convention models immediate execution of an already-crossed eligible stop; it does not simulate broker acceptance or rejection.

Use execution data sufficiently fine for the strategy's order sequencing. Finer bars reduce, but do not eliminate, unresolved intrabar movement; finer data cannot eliminate actual price jumps or make a new instruction effective before its inputs were available. The limit/stop entry threshold remains in `bt$orders$EntryPrice`, while `bt$results$EntryPrice` records the actual modelled fill. Fixed protective price levels are not rebased to a changed entry fill, so a monetary amount used to construct them is not a guaranteed realised loss.

In single-position mode (`AddToPosition=FALSE`), entries compete while flat. The first eligible fill in chronological execution-bar order wins and cancels the other active alternatives. New entry activations while a position remains open are ignored, including while it is partially closed. Future fills cannot retrospectively remove earlier completed trades. At a shared timestamp, expiry/cancellation is processed before new activation, opening fills before touches, and an unresolved same-phase tie uses stable instruction order. The selected trade has `AmbiguousEntry=TRUE`; `bt$orders` records the other candidate IDs and the winning order. This tie rule is an assumption, not observed price chronology.

A protective exit prevents re-entry on that same execution bar, including when it is priced at the opening; a new instruction on a later bar can enter. Opening-versus-touch ordering does not relax this entry restriction. Scheduled signal and boundary exits retain their existing admission rules. The legacy opposite-signal option can close at a boundary and permit the opposite entry there. An opposite signal is identified by signed nonzero size and finite activation time, independently of whether its entry price is executable: an invalid opposite entry can therefore close the current trade when this option is TRUE. Set it to FALSE to disable that behaviour, as the bundled recipes do. Public defaults remain `CloseTradeOnOppositeSignal=TRUE` and `AddToPosition=FALSE`. `AddToPosition=TRUE` evaluates overlapping entries independently, without an aggregate position or competing-entry cancellation.

`bt$orders` has one row per nonzero entry instruction, including runs with no fills. It records source/activation times, expiry, disposition, disposition time, winner and ambiguity. It is an instruction audit, not an exchange execution report. `bt$results` remains the exit-leg ledger and `bt$data` remains the inspection table. A strategy table still supplies at most one instruction per timestamp.

If a fixed stop and target are touched in the same phase, the default
`ambiguity="unknown"` records `AmbiguousBar=TRUE` and an unknown exit price.
Progress messages retain the unknown. Performance analysis and charts stop
until you resolve it. To assume the stop went first, explicitly pass
`exit_args=list(ambiguity="stop_first")`. This choice makes no claim about
the actual path. An eligible opening event precedes a later touch.

Long fixed/trailing stops trigger on bid low and short stops on ask high. Fixed/dynamic targets use bid high for long and ask low for short. A trigger-side change can advance an exit and change later trade selection; its total P&L effect is not bounded by one spread. These are explicit bar-based conventions, not a general broker fill model. Terminal short closes now use ask close, and terminal long closes use bid close.

Scheduled signal exits use an actually observed opening timestamp and the supplied `NextOpen`, checked against that opening's ask/bid quotes. Exits are ordered by execution time and then opening before touch, before remaining quantities are calculated. An earlier protective hit therefore precedes a later scheduled signal. A valid next-session opening survives a weekend gap; an unavailable future opening cannot contribute its price beyond an exclusive run horizon. Numbered dynamic exits retain the existing remaining-fraction convention and one dynamic exit per execution bar: an opening precedes a later touch; within the same phase, later declared components replace earlier ones, with stops processed after targets. Dynamic levels before a filled trade's evaluated slice are not automatically reconstructed; this remains a limitation to inspect.

`CLOSE_CANDLES_SINCE_ENTRY=N` uses the `(N+1)`th nonmissing daily marker in the post-fill subset as an exclusive cutoff, preserving the existing counting convention. If that marker is beyond the data horizon, already observed TP/SL hits are still evaluated. If a position remains, it closes on the last available bar, with a distinct end reason. Ordinary full terminal exits are timestamped at the estimated bar close (median execution spacing), capped by the explicit horizon. A directly called exit function without engine terminal metadata uses the last supplied timestamp.

`TradeTimeLimit` is measured from scheduled entry activation, including pending time. `end_time` is an exclusive bar-selection boundary. A terminal close may be timestamped exactly at that boundary using the previous complete bar's close; the opening price at the boundary is excluded. The engine estimates duration from openings strictly before the cutoff and excludes crossing bars. A scheduled exit at the cutoff or on a bar crossing it uses no price from that excluded bar. Any remaining units close at the last permitted close. When a scheduled partial exit is admitted at the trade time limit, the balance closes at the same opening, at bid for a long or ask for a short. This also applies when the previous close shares its timestamp. Callbacks must return observed execution times or the permitted terminal boundary and conserve quantity. Missing `CurrentPosSize` is derived; supplied values are checked. Fractional-second timestamps can be represented, but median bar duration is an approximation, especially with irregular tick observations.

Walk-forward runs settle positions within each window. A midnight UTC
exclusive end adds no extra reporting day. Cash from the preceding bar's
terminal close at that instant counts once on the preceding date. Ledger
timestamps stay unchanged. Windows ending during a day can include two
partial calendar days.

## Units and performance

Four contracts gaining two points each produce eight contract-points if
`OrderSize = 4`. At 50 per point the cash result is 400. With the multiplier
already included in `OrderSize = 200` the reported result is 400 directly.

Pass the full ledger to `analyze_performance()`. Its public `start` and `end`
dates are inclusive UTC days. Each realised leg contributes cash on its own
exit day. The full trade contributes once to trade statistics on completion.
For example, a gain of 10 on Monday and a final loss of 20 on Tuesday give
Monday cash of +10 and zero closed trades. Tuesday has cash of -20 and one
closed trade worth -10. A pre-truncated ledger cannot recover earlier legs.
The histogram, win/loss chart and out-of-sample counts also use completed
trades. If only an open remainder is present, use `plotCumReturns()` to
see realised cash. The trade charts require at least one completed trade.
Without `CurrentPosSize` the last supplied leg implies completion. IDs are
local to each run, so keep the window identifier when combining results.

Profit factor is undefined if gains and losses are both zero. Gains with no
losses give infinity. Equity plots and `max_trade_dd` add simultaneous cash
flows together before updating equity. Individual exit legs remain visible
in `bt$results`. The daily grid starts from initial capital, includes weekends
and uses 365 days per year. The volatility-target example uses 252 sessions
for sizing. Supply finite balances in `date` and `Equity` and one annual
rate per UTC date in `date` and `rate`. These names take precedence regardless
of column order or case. For multiple POSIXct timestamps in a reporting
day, the latest balance wins. Identical duplicates count once. Conflicting
balances at one instant or under a date-only label need correction. If any rate magnitude exceeds one, the rate table is treated as
percentages throughout.

Sortino uses the root mean square of downside excess returns over the complete daily grid, including zero downside on nonnegative days. These equity statistics are based on realised P&L unless a genuine equity curve is supplied; they do not measure intervening unrealised drawdowns or exposure. If equity reaches zero or becomes negative, `nonpositive_equity=TRUE` and CAGR, volatility, Sharpe and Sortino are NA. Cash P&L, terminal-capital return and drawdowns remain available. This does not implement liquidation, margin or continued-trading feasibility. Irregular external equity curves and mixed/inconsistent risk-free units remain outside the demonstrated validation cases.

`optimizeStrategy()` accepts a strategy callback and frozen risk-free data. NULL risk-free means zero; it no longer downloads Treasury yields on every call. A legacy `my_strat` in the calling environment remains a compatibility fallback. The callback receives a copy of its window with an `execution_end` attribute. During its synchronous call, `backtest()` also inherits that exclusive end, so legacy strategies using a global full execution feed are bounded without changing their function grammar. The context restores after nested calls or errors; it does not propagate into user-created parallel workers. Custom engines must honour the attribute. Out-of-window returned trades raise an error. Empty results score zero net profit; a window with no defined selected metric fails explicitly. Equal maxima select the first grid row.

The detailed result stores `optimize_on` and `selected_rows`. Both
`compareISOS()` and `analyzeParameterStability()` use that selection by
default. Older results default to net profit. An explicit metric override
reselects the training row only. The saved test run stays the same.
A grid of model names still returns the selected names in each window.
Numeric stability statistics, rankings and plots require numeric parameters.
A constant parameter can retain its original value on the combined chart
labelled 0-1. Read that parameter from the raw table or its individual plot.

`compareISOS()` reports actual IS net profit even when another metric selected the parameters, counts completed trades rather than partial legs, and uses the same recorded performance calculation for OOS Sharpe. `NetProfit_Degradation` and `Performance_Ratio` now compare profit per calendar day. The old unequal-duration raw totals are retained under `Raw_` names. Missing duration metadata gives NA normalised fields. Neither normalisation nor the correlation establishes robustness or removes selection bias.
