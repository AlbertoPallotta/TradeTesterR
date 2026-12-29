# TradeTesterR 0.2.1

* The README now links to the licence, guide and synthetic data generators
  included in the source archive. Trading rules and calculations are unchanged.

# TradeTesterR 0.2.0

* Start with a futures, stocks or Forex crossover. The examples show each
  position size in the strategy table. Both parameter-search examples now
  use the same explicit futures units for exposure and stop distance.
* Explore two-sided band signals and trend-following limit orders. Compare
  daily and intraday fills with the same synthetic share series. The daily
  lesson can request one Yahoo Finance symbol if you choose to connect.
* Open the TradeTesterR Guide from an installed package. The three bundled
  price series are synthetic and their generation scripts are in the source.
* This release uses the GNU Affero General Public License version 3 (AGPL-3).
  Earlier releases retain their original terms.
* Includes the execution, measurement and reporting corrections detailed
  below. The strategy syntax and execution conventions of 0.1.2.9005 are
  unchanged.

# TradeTesterR 0.1.2.9005 (development)

## Calculations

* Keep the training and test samples separate even when input fields have
  the same names as the window boundaries.
* Use the computed exit time, quote and quantity for scheduled, protective
  and remaining exits. Fields such as `price` and `when` stay available to
  the strategy without changing the ledger.
* Keep rule alignment and performance window selection independent of
  unrelated columns. Count completed trades using the full available ledger.

## Reporting

* Bind each stability chart to its own parameter values. Preserve the
  selected score, window number and requested trade chart dates.
* Reject a parameter name passed as a score in either optimisation report.
  The four supported scores and the default saved selections are unchanged.

# TradeTesterR 0.1.2.9004 (development)

## Calculations

* A strategy column called `at` no longer changes the opening quote used
  for a market entry with no supplied price. Columns named `fill` and `hi`
  no longer interfere with the execution rows.
* A scheduled opening exit cannot close a position first filled later in
  that bar. A later signal in the same column remains eligible.

## Reporting

* `analyzeParameterStability()` and `compareISOS()` identify the metric and
  window when an override is absent or has no defined scores. This prevents
  the stability report from silently dropping a window.

# TradeTesterR 0.1.2.9003 (development)

## Calculations

* Use only previously observed spacing to confirm larger bars. Keep strategy
  columns named `spacing` or `end_time` independent of the execution cutoff.
* Exclude scheduled openings on incomplete terminal bars.
* Prefer exact equity and rate fields and retain one final balance per
  UTC reporting date, including a terminal close at midnight.

## Validation and reporting

* Reject scheduled and dynamic exits dated before their instruction rows.
* Count only completed trades in trade charts and out-of-sample statistics.
  Partial exits still contribute to cash.
* Return the selected labels for categorical parameter grids. Rank numeric
  parameters only. Document how to run examples in a separate environment.

# TradeTesterR 0.1.2.9002 (development)

## Calculations

* Infer execution spacing inside the horizon. Exclude the opening at the
  cutoff. When an admitted partial sale coincides with expiry, use the
  closing-side opening quote for the remaining quantity.
* Align higher-timeframe indicators to actual fine bars. Check completion
  across hour, day and week boundaries.
* Count completed orders using their full P&L while recording each exit
  in its own cash window. Sum simultaneous cash flows before drawdown.
  A flat ledger has undefined profit factor.
* Exclude the extra midnight date from walk-forward metrics. Retain the
  training selection for comparison and stability analysis.

## Input validation

* Reject backdated instructions and reserved exit fields, unsupported
  equity columns, nonfinite balances and duplicate daily rates.

## Examples and reporting

* Use synthetic prices and a fictional volatility index with release times.
  Match execution prices to their own dates and leave workspace objects intact.
* Describe one scheduled exit per column and position. Preserve unknown
  returns in progress messages. Label exit legs and bind each plot indicator
  to its own values. Map optional daily Yahoo fields by name.

# TradeTesterR 0.1.2.9001

## Opening-pricing extension (14 October 2026)

* Extend eligible opening-quote pricing to limit entries and fixed/dynamic targets.
  Preserve original thresholds in the order audit and each trade's fixed levels.
* Trigger and fill protective stops on bid for longs and ask for shorts. Exit
  timing and subsequent trade selection can change, not just execution prices.
* For an inferred execution clock only, permit an off-grid activation to use its
  first observed execution bar. Explicit boundaries, expiry, TTL and cancellation
  remain binding; the recorded activation time is unchanged.
* Document and test existing opposite-signal semantics; retain calendar-day
  aggregation and disclose short Sunday validity. Public strategy calls stay valid.
* Repair portable example-manifest paths and check metadata. The previous records
  below remain historical; later full reruns have separate execution records.

## Stop-pricing extension (14 October 2026)

* Use observed opening quotes for eligible stop entries and fixed/dynamic stop
  exits already crossed at that opening. Retain intrabar threshold approximations,
  strategy syntax, instruction audit thresholds and fixed protective price levels.
* Distinguish opening exits from later touches when resolving protective orders.
  Do not apply an earlier opening to a position entered intrabar, or admit a new
  entry on the same execution bar as a protective exit.
* Document the model and add focused long/short, dynamic-update, expiry, timing
  and quantity checks. Revise two audited CL regression totals; historical
  reproduction records remain evidence for the previous source snapshot, not this patch.

## Execution and performance

* Process entry fills chronologically, expire unfilled entries after their next
  strategy bar and preserve each filled trade's fixed protection. Record all
  instructions, cancelled alternatives and unresolved entry ties in an audit.
* Order opening fills before intrabar touches. Ignore new entries while holding
  and prevent same-bar re-entry after an intrabar close in single-position mode.
* Order exit legs by execution time; validate scheduled opening prices and
  horizons across session gaps. Preserve legacy dynamic-exit collision priority.
* Bound synchronous legacy strategy calls during optimisation without changing
  their function grammar. Restore the bound after errors and nested calls.
* Correct Sortino's downside denominator. Flag nonpositive equity and suppress
  percentage risk metrics that are undefined after capital exhaustion.
* Batch sorted-clock searches to avoid repeatedly scanning full execution feeds.
* Add regression fixtures, instruction ledgers, complete example/optimisation
  runs and broader technical-indicator checks. Existing example source files
  retain their syntax. Revised results differ materially from the old engine;
  the recorded comparisons document those differences.

# TradeTesterR 0.1.2.9000

* Add internal bounded state/event alignment and a pinned ES reproduction.
* Preserve observed exits when the future candle cutoff is unavailable; enforce
  explicit execution horizons and exit conservation; distinguish terminal reasons.
* Add an opt-in fixed-bracket stop-first collision policy and use ask prices for
  terminal short closes. Preserve the public unknown-collision default.
* Reject unresolved returns in performance and plots; anchor initial returns and
  drawdowns at initial capital. Use a 365-day calendar grid including weekends.
* Use trade-level plot summaries and consistent IS/OOS metrics; expose raw and
  duration-adjusted profit comparisons without claims of statistical robustness.
* Accept explicit optimisation callbacks and frozen risk-free inputs, with no
  automatic yield download. Preserve the legacy callback lookup as a fallback.
* Narrow scope claims, declare TTR for examples/tests, remove conflicting broad
  imports, and adopt runnable offline help fixtures for students.

# TradeTesterR 0.1.2

* analyze_performance(): trade statistics are now computed per trade
  (partial-exit legs aggregate to a single trade). The equity curve is
  padded onto a daily grid before annualization, correcting period length,
  CAGR, volatility and Sharpe figures. Walk-forward optimization metrics
  inherit these corrections (net_profit is unchanged).
* Removed duplicate definitions of xts_to_dt() and calculateTradeMetrics()
  (behavior unchanged).
* Example cleanups: a development loader line removed from
  mean_reversion_long_short.R; a dead commented dependency deleted from
  boilerplate.R.

# TradeTesterR 0.1.1

* Fixed: exit_TP_SL_signal() synthesized a phantom closing leg for any trade
  with two or more genuine exit legs (residual position was inferred from a
  per-row rather than cumulative figure). On the packaged boilerplate this
  removes 8 phantom rows (+$1,156 of spurious P&L) and recovers one
  previously suppressed trade; the example's net changes from -1427.39 to
  -1899.92 while all genuine trade legs are unchanged.
* New regression tests enforce exit-amount conservation per trade.
