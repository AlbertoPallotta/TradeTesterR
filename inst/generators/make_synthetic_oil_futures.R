# make_synthetic_oil_futures.R
# -----------------------------------------------------------------------------
# Generates the bundled TradeTesterR demonstration dataset:
#   inst/extdata/synthetic_oil_futures_15min.rds
#
# The instrument is FICTITIOUS. It is a simulated 15-minute bar series whose
# statistical behaviour (volatility clustering, fat tails, opening gaps, an
# intraday volatility/volume profile) resembles an energy futures contract, so
# that the teaching examples exercise the package execution rules. It is not
# real market data, it does not correspond to any tradable contract, and it must
# not be used for research on actual markets.
#
# The supplied fixture is used only for runnable documentation. A fixed seed
# supports repeatability; cross-platform byte identity is not assumed.
# -----------------------------------------------------------------------------
suppressPackageStartupMessages(library(data.table))
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(20260905)

out_file <- if (exists("OUT_FILE")) OUT_FILE else "inst/extdata/synthetic_oil_futures_15min.rds"

# ---- 1. Calendar: Mon-Fri sessions, 92 x 15-min bars, 00:00Z-22:45Z, 1-hour break
start_day <- as.Date("2016-01-04")
end_day   <- as.Date("2018-12-31")
days <- seq(start_day, end_day, by = "day")
days <- days[data.table::wday(days) %in% 2:6]
days <- days[!(format(days, "%m-%d") %in% c("01-01", "12-25"))]
nbar  <- 92L
slots <- (seq_len(nbar) - 1L) * 15L * 60L          # seconds after 00:00Z

# ---- 2. Parameters (calibrated, rounded)
p <- list(
  P0        = 60,                                   # starting price
  omega = 2.0e-5, alpha = 0.10, beta = 0.86, nu = 7, # GARCH(1,1) with Student-t innovations on session returns
  mu_state  = c(0.45, 0, -0.45) / 252,              # drift regimes, annualised +45% / 0 / -45%
  stay      = 1 - 1/60,                             # mean regime duration 60 sessions
  kappa     = log(2) / (2 * 252), anchor = 60,      # weak pull toward the anchor, half-life two years
  gap_share = c(weekday = 0.10, monday = 0.50),     # opening-gap sd as a share of the session sd
  gap_df    = 3,                                    # fat-tailed gaps
  jump_rate = 1.5 / 252, jump_sd = 0.04,            # occasional large opening jumps
  substeps  = 4L, tick = 0.01,
  # intraday volatility profile by bar (sd weights, mean 1): overnight trough, US-session hump, settlement spike
  vol_w = c(1.56,0.70,0.62,0.65,0.61,0.60,0.66,0.54,1.12,0.68,0.65,0.79,0.99,0.81,0.90,0.65,0.68,0.56,0.63,0.56,
            0.61,0.63,0.76,0.55,0.46,0.81,0.70,0.49,0.64,0.58,0.76,0.59,0.81,0.68,0.80,0.71,1.08,0.92,0.92,0.87,
            1.06,1.09,1.07,0.91,1.39,1.48,0.97,1.33,0.94,0.86,0.92,0.89,0.95,1.03,0.93,0.98,1.29,1.09,1.36,1.30,
            1.84,1.31,1.74,1.58,1.63,1.48,2.28,1.58,1.58,1.55,1.49,1.21,1.16,1.32,1.31,1.24,1.29,1.31,1.37,1.36,
            1.31,2.31,0.99,0.77,1.27,0.60,0.58,0.78,0.55,0.49,0.99,0.57),
  # intraday volume profile by bar (mean 1)
  volu_w = c(0.24,0.11,0.10,0.08,0.11,0.09,0.09,0.10,0.38,0.22,0.21,0.21,0.37,0.26,0.28,0.26,0.26,0.19,0.21,0.18,
             0.18,0.17,0.14,0.12,0.13,0.12,0.16,0.14,0.19,0.18,0.26,0.23,0.36,0.36,0.40,0.44,0.91,0.83,0.85,0.78,
             0.98,1.04,1.01,0.78,0.86,0.75,0.73,0.66,0.73,0.66,0.67,0.67,0.75,0.76,0.83,0.86,1.40,1.29,1.63,1.65,
             3.78,2.65,3.64,3.11,3.40,2.91,3.53,2.99,3.12,3.33,2.78,2.11,2.03,1.76,1.67,1.55,1.61,1.46,1.46,1.49,
             2.02,4.83,1.59,0.67,0.56,0.47,0.44,0.48,0.26,0.18,0.22,0.30),
  base_volume = 3000, vol_level_phi = 0.95, vol_level_sd = 0.3, vol_noise_sd = 0.6, vol_elast = 0.26
)
stopifnot(length(p$vol_w) == nbar, length(p$volu_w) == nbar)

rt_std <- function(n, df) rt(n, df) * sqrt((df - 2) / df)   # Student-t scaled to unit variance

# ---- 3. Session-level simulation: regimes, GARCH variance, gap, intra-session return
n      <- length(days)
m      <- nbar * p$substeps
w_sub  <- rep(p$vol_w, each = p$substeps)
vshare <- w_sub^2 / sum(w_sub^2)                     # variance share of each sub-step
Vcum   <- cumsum(vshare)
bar_sd_w <- p$vol_w / sqrt(sum(p$vol_w^2))           # expected bar sd as a share of the session sd

state <- integer(n); h <- numeric(n); gap <- numeric(n); intra <- numeric(n); lvol <- numeric(n)
state[1] <- 2L; h[1] <- p$omega / (1 - p$alpha - p$beta); eps_prev <- 0; lvol[1] <- 0
logP <- log(p$P0)
out  <- vector("list", n)

for (t in seq_len(n)) {
  if (t > 1L) {
    state[t] <- if (runif(1) < p$stay) state[t - 1L] else sample(setdiff(1:3, state[t - 1L]), 1L)
    h[t]     <- p$omega + p$alpha * eps_prev^2 + p$beta * h[t - 1L]
    lvol[t]  <- p$vol_level_phi * lvol[t - 1L] + sqrt(1 - p$vol_level_phi^2) * p$vol_level_sd * rnorm(1)
  }
  sd_t   <- sqrt(h[t])
  monday <- data.table::wday(days[t]) == 2L
  gshare <- if (monday) p$gap_share[["monday"]] else p$gap_share[["weekday"]]
  gap[t] <- sd_t * gshare * rt_std(1, p$gap_df) + if (runif(1) < p$jump_rate) rnorm(1, 0, p$jump_sd) else 0
  mu     <- p$mu_state[state[t]] + p$kappa * (log(p$anchor) - logP)
  intra[t] <- mu + sd_t * rt_std(1, p$nu)
  eps_prev <- intra[t] - mu                       # volatility feedback from the session move (gaps are a separate component)

  # ---- 4. Intraday path: Brownian bridge from open to close with the volatility profile
  open_log <- logP + gap[t]
  e    <- rnorm(m, 0, sd_t * sqrt(vshare))
  S    <- cumsum(e)
  B    <- S - S[m] * Vcum + intra[t] * Vcum          # bridge: B[m] == intra[t]
  path <- c(open_log, open_log + B)                  # m + 1 points
  io   <- (0:(nbar - 1L)) * p$substeps + 1L
  ic   <- (1:nbar) * p$substeps + 1L
  M    <- matrix(path[-1L], nrow = p$substeps)       # sub-step end points, one column per bar
  o_   <- path[io]; c_ <- path[ic]
  hi   <- pmax(o_, apply(M, 2L, max)); lo <- pmin(o_, apply(M, 2L, min))
  rnd  <- function(x) round(exp(x) / p$tick) * p$tick

  # ---- 5. Volume: profile x slow daily level x noise x response to the bar's move
  z    <- abs(c_ - o_) / (sd_t * bar_sd_w)
  vol  <- p$base_volume * p$volu_w * exp(lvol[t]) *
          exp(p$vol_noise_sd * rnorm(nbar) - p$vol_noise_sd^2 / 2) * exp(p$vol_elast * pmin(z, 6))
  out[[t]] <- data.table(date   = as.POSIXct(days[t], tz = "UTC") + slots,
                         Open   = rnd(o_), High = rnd(hi), Low = rnd(lo), Close = rnd(c_),
                         Volume = as.integer(pmax(1, round(vol))))
  logP <- c_[nbar]
}
dat <- rbindlist(out)
setattr(dat$date, "tzone", "UTC")
stopifnot(!anyNA(dat), all(dat$High >= pmax(dat$Open, dat$Close)), all(dat$Low <= pmin(dat$Open, dat$Close)),
          !is.unsorted(dat$date), !anyDuplicated(dat$date))

# ---- 6. Summary and save
r_sess <- diff(log(dat[, last(Close), by = as.Date(date)]$V1))
cat(sprintf("rows %d | sessions %d | span %s -> %s | price range %.2f-%.2f | ann.vol %.3f | kurtosis %.1f\n",
            nrow(dat), n, min(days), max(days), min(dat$Low), max(dat$High),
            sd(r_sess) * sqrt(252), mean((r_sess - mean(r_sess))^4) / var(r_sess)^2))
cat(sprintf("regime sessions up/flat/down: %d/%d/%d | open jumps > 2%%: %d\n",
            sum(state == 1), sum(state == 2), sum(state == 3), sum(abs(gap) > 0.02)))
dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
saveRDS(dat, out_file, compress = "xz", version = 2)
cat(sprintf("saved %s (%.2f MB)\n", out_file, file.size(out_file) / 1e6))
