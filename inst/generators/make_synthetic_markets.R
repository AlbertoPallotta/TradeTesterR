# Run from the package root. Use OUT_DIR for an independent rebuild.
# All prices, time grids and activity counts here are invented.
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
out <- Sys.getenv("OUT_DIR", file.path("inst", "extdata"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
days <- seq(as.Date("2022-01-03"), as.Date("2024-12-31"), by = "day")
days <- days[as.integer(format(days, "%u")) <= 5]

simulate_bars <- function(seed, start, opening_hour, bars, volatility, digits) {
  set.seed(seed)
  n <- length(days) * bars
  # Each session starts with a gap. Successive opening prices within a
  # session equal the preceding close. The range contains both endpoints.
  gap <- rep(0, n)
  gap[seq(1, n, by = bars)] <- rnorm(length(days), sd = volatility / 2)
  step <- volatility / sqrt(bars)
  change <- rnorm(n, sd = step)
  close <- start * exp(cumsum(gap + change))
  open <- close * exp(-change)
  high <- pmax(open, close) * exp(abs(rnorm(n, sd = step / 2)))
  low <- pmin(open, close) * exp(-abs(rnorm(n, sd = step / 2)))
  time <- rep(as.POSIXct(days, tz = "UTC"), each = bars) +
    opening_hour * 3600 + rep(0:(bars - 1), length(days)) * 900
  data.table::data.table(date = time, Open = round(open, digits),
                         High = round(high, digits), Low = round(low, digits),
                         Close = round(close, digits), Volume = rpois(n, 1000))
}

shares <- simulate_bars(118, 100, 9, 26, 0.015, 2)
fx <- simulate_bars(229, 1.10, 0, 96, 0.005, 5)
saveRDS(shares, file.path(out, "synthetic_stock_15min.rds"), version = 2, compress = "xz")
saveRDS(fx, file.path(out, "synthetic_eurusd_15min.rds"), version = 2, compress = "xz")
