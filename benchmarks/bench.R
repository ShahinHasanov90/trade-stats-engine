# Reproducible timing benchmark for tradestats.
#
# Run from the repository root:
#
#   Rscript benchmarks/bench.R            # 5 runs per operation (default)
#   BENCH_RUNS=10 Rscript benchmarks/bench.R
#
# Requires the package's Imports (forecast, changepoint, tseries, ...) and
# either pkgload (to load the source tree) or an installed tradestats.
# All input data is synthetic and generated with a fixed seed. Each operation
# is timed with system.time() (elapsed seconds); the median of the runs is
# reported.

suppressPackageStartupMessages({
  if (requireNamespace("pkgload", quietly = TRUE)) {
    pkgload::load_all(".", quiet = TRUE)
  } else {
    library(tradestats)
  }
})

runs <- as.integer(Sys.getenv("BENCH_RUNS", "5"))

time_median <- function(fn, runs) {
  fn()  # warm-up, not timed
  t <- vapply(seq_len(runs), function(i) system.time(fn())[["elapsed"]], numeric(1))
  c(median = median(t), min = min(t), max = max(t))
}

set.seed(42)
n_month <- 120  # 10 years monthly
monthly <- ts(1000 + cumsum(rnorm(n_month, 0, 10)) +
                100 * sin(2 * pi * seq_len(n_month) / 12),
              start = c(2014, 1), frequency = 12)
# A second series that lags the first, for Granger causality
monthly_effect <- ts(c(rep(1000, 2), head(as.numeric(monthly), -2)) +
                       rnorm(n_month, 0, 15),
                     start = c(2014, 1), frequency = 12)
n_day <- 3650   # 10 years daily
daily <- 500 + rnorm(n_day, 0, 25)
spike_idx <- sample.int(n_day, 20)
daily[spike_idx] <- daily[spike_idx] * 3
n_hhi <- 100000
hhi_data <- data.frame(
  hs_chapter = sprintf("%02d", sample.int(97, n_hhi, replace = TRUE)),
  trade_value = rlnorm(n_hhi, 10, 1.5)
)

ops <- list(
  list("STL decomposition", "120 monthly obs",
       function() decompose_trade(monthly, robust = TRUE)),
  list("Forecast (method = auto)", "120 monthly obs, h = 12",
       function() forecast_trade(monthly, horizon = 12, method = "auto")),
  list("Changepoints (PELT, BIC)", "120 monthly obs",
       function() detect_changepoints(monthly, method = "PELT", penalty = "BIC")),
  list("Granger causality (max_lag = 6)", "2 x 120 monthly obs",
       function() test_granger_causality(monthly, monthly_effect, max_lag = 6)),
  list("HHI", "100,000 rows",
       function() compute_hhi(hhi_data, group_col = "hs_chapter", value_col = "trade_value")),
  list("Anomalies (robust z-score)", "3,650 daily obs",
       function() detect_anomalies(daily, method = "robust_zscore", threshold = 3))
)

res <- do.call(rbind, lapply(ops, function(op) {
  t <- time_median(op[[3]], runs)
  data.frame(operation = op[[1]], input = op[[2]],
             median_s = round(t[["median"]], 4),
             min_s = round(t[["min"]], 4), max_s = round(t[["max"]], 4))
}))

cpu <- tryCatch({
  l <- grep("^model name", readLines("/proc/cpuinfo"), value = TRUE)[1]
  sub("^model name\\s*:\\s*", "", l)
}, error = function(e) NA_character_)

cat(R.version.string, "|", Sys.info()[["sysname"]], Sys.info()[["machine"]],
    "| CPU:", cpu, "| runs:", runs, "\n\n")
print(res, row.names = FALSE)
