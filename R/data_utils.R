#' Read daily prices for one symbol from Yahoo Finance
#' @return A data.table with open_time, Open, High, Low, Close, Volume and Adjusted.
#' @details Requires an internet connection. The UTC midnight timestamp labels
#' a date. It gives neither an exchange opening nor a closing price release time.
#' The daily range cannot establish the order of intraday touches.
#' @import data.table
#' @param symbol Instrument symbol (e.g., "AAPL", "EURUSD=X")
#' @param from Start date (e.g., "2020-01-01")
#' @param to End date (e.g., "2023-01-01")
#' @export
load_data_from_yahoo <- function(symbol, from = "2020-01-01", to = Sys.Date()) {
  if (length(symbol)!=1L || is.na(symbol) || !nzchar(symbol))
    stop("Supply one Yahoo symbol.")
  df <- tidyquant::tq_get(symbol, from=from, to=to, get="stock.prices")
  fields <- c("date","open","high","low","close","volume","adjusted")
  if (!is.data.frame(df) || !nrow(df) || !all(fields %in% names(df)))
    stop("Expected daily Yahoo data with date, open, high, low, close, volume and adjusted.")
  out <- data.table::as.data.table(df)[, fields, with=FALSE]
  setnames(out, c("open_time","Open","High","Low","Close","Volume","Adjusted"))
  out[, open_time := as.POSIXct(open_time, tz="UTC")]
  setkey(out, open_time)
  out
}

#' Convert data.table to xts time series
#'
#' @param dt A data.table with date and OHLC columns
#' @return An xts object with OHLC data
#'
#' @importFrom xts xts
#' @importFrom quantmod OHLC
#' @export
dt_to_xts <- function(dt) {
  out <- xts(OHLC(dt), order.by=as.POSIXct(dt$date))
  return(out)
}

#' Calculate timeframe in minutes
#'
#' @param dat A data.table with date column
#' @return Numeric value representing minutes between bars
#'
#' @export
getTimeFrameMins <- function(dat) {
  as.numeric(median(diff(tail(dat$date, 100))), units='mins')
}

#' Get the mode (most frequent value)
#'
#' @param v A vector
#' @return The most frequent value in the vector
#'
#' @export
getMode <- function(v) {
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

# Timeframes follow the UTC xts clock. Weekly buckets start on Monday.
.timeframe <- function(tp) {
  tp <- tolower(tp)
  unit <- substr(tp,1,1)
  k <- if (nchar(tp)==1L) 1 else as.numeric(substring(tp,2))
  on <- switch(unit, m="minutes", h="hours", d="days", w="weeks")
  if (is.null(on) || !is.finite(k) || k < 1 || k != floor(k))
    stop("Use a timeframe such as m5, h1, d1 or w1.")
  list(on=on, k=k)
}

# A period is closed if its last constituent bar reaches the next boundary.
.ends_period <- function(stamps, period, seconds) {
  width <- switch(period$on, minutes=60, hours=3600, days=86400, weeks=604800)
  offset <- if (period$on=="weeks") 3*86400 else 0
  (as.numeric(stamps) + seconds + offset) %% (width * period$k) == 0
}

#' Check if the last candle is finished
#'
#' @param dat A series indexed at the opening of the last constituent minute in each candle.
#' @param tp Timeframe string (e.g., "m5", "h1", "d1", "w1")
#' @return TRUE if the last minute ends on the requested UTC boundary.
#' @examples
#' t <- as.POSIXct("2024-01-01 10:14:00", tz="UTC")
#' isLastCandleFinished(xts::xts(115, t), "m15")  # known at 10:15
#' @export
isLastCandleFinished <- function(dat, tp) {
  NROW(dat)>0L && .ends_period(tail(zoo::index(dat),1), .timeframe(tp), 60)
}

#' Merge data from different timeframes
#'
#' @param ask Opening-labelled intraday xts prices on a regular UTC grid, possibly with gaps.
#' @param lgTP Larger timeframe, such as "m15" or "h1".
#' @param smTP Smaller timeframe, such as "m5".
#' @param cols Columns to process
#' @param fun Function returning a time series on the larger bars.
#' @param ... Additional arguments
#' @param onlyComplete Require the final constituent bar of each larger period.
#' @return Fine bars with indicators available at each fine bar close.
#' @details On a regular grid with gaps, each larger bar uses the shortest
#' interval observed up to its last constituent (one minute for the first
#' observation). A later gap cannot change a past close. If the first observations
#' are sparse, the true interval may be shorter. Use a consistent input grid.
#' Weeks start on Monday. As in xts aggregation, observations
#' with missing values are omitted with a warning. Gaps are never filled with prices.
#' Fine bars carry opening labels. Act on their closing information at a later
#' opening. With onlyComplete = FALSE, a partial final value can change.
#' @examples
#' t <- as.POSIXct("2024-01-01 10:00:00", tz="UTC") + 60 * (0:29)
#' p <- 101:130
#' bars <- xts::xts(cbind(Open=p,High=p+1,Low=p-1,Close=p), t)
#' merged <- mergeHighLowTimes(bars, "m15", "m5", fun=function(x) {
#'   colnames(x) <- "QuarterHourClose"
#'   x
#' })
#' # The 10:10 bar ends at 10:15. Only then can we act on its close.
#' merged[3:4]
#' @export
mergeHighLowTimes <- function(ask, lgTP='h1', smTP='m1', cols='Close',
                              fun, ..., onlyComplete=TRUE) {
  large <- .timeframe(lgTP)
  small <- .timeframe(smTP)
  stamps <- zoo::index(ask)
  # xts omits incomplete observations when aggregating. Use the very
  # same observations for endpoint lookup, keeping gaps on the fine clock.
  if (anyNA(ask)) {
    warning("Dropping incomplete price observations before aggregation.")
    ask <- stats::na.omit(ask)
    stamps <- zoo::index(ask)
  }
  coarse <- xts::to.period(ask, large$on, k=large$k, indexAt="endof", name=NULL)
  fine <- xts::to.period(ask, small$on, k=small$k, indexAt="startof", name=NULL)
  if (onlyComplete) {
    # On a fixed grid, missing observations lengthen the gap. A running
    # minimum uses only information already present at each coarse close.
    seconds <- c(60, cummin(diff(as.numeric(stamps))))
    last_stamp <- zoo::index(coarse)
    interval <- seconds[match(last_stamp, stamps)]
    coarse <- coarse[.ends_period(last_stamp, large, interval), ]
  }

  # Match the last constituent of each fine bar, retaining its opening label.
  # Only indicator values can carry forward. Never outer-join execution prices.
  ends <- xts::endpoints(stamps, small$on, k=small$k)[-1L]
  indicator <- fun(coarse[,cols], ...)
  i <- findInterval(as.numeric(stamps[ends]), as.numeric(zoo::index(indicator)))
  i[i==0L] <- NA_integer_
  values <- as.matrix(zoo::coredata(indicator))[i,,drop=FALSE]
  xts::xts(cbind(zoo::coredata(fine), values), order.by=zoo::index(fine))
}

#' Merge ask and bid price data
#'
#' @description
#' Combines ask and bid price data into a single data.table with
#' suffixes .a (ask) and .b (bid).
#'
#' @param ask Ask prices (xts or data.table)
#' @param bid Bid prices (xts or data.table)
#'
#' @return A data.table with merged ask/bid data
#'
#' @import data.table
#' @importFrom xts is.xts
#' @export
mergeAskBid <- function(ask, bid) {
  if(is.xts(ask)) {
    ask <- data.table(date=index(ask), ask)
  }
  if(is.xts(bid)) {
    bid <- data.table(date=index(bid), bid)
  }

  dat <- merge(ask, bid, by='date', suffixes=c('.a', '.b'))
  return(dat)
}
#' Convert xts time series to data.table
#'
#' @param ts An xts time series object
#' @return A data.table with date column and original data
#'
#' @import data.table
#' @export
xts_to_dt <- function(ts) {
  out <- data.table(date=as.POSIXct(index(ts)),
                    data.table(ts))
  return(out)
}
