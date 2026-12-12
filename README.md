# Trade Statistics Engine

![R](https://img.shields.io/badge/R-4.3%2B-blue?logo=r)
![License](https://img.shields.io/badge/License-Apache%202.0-green)

## Overview

Statistical analysis toolkit for customs trade data. Time series decomposition, trend detection, seasonal patterns, and trade flow forecasting using classical and modern methods.

Built for analysts and data engineers working with customs declarations, trade flow databases, and international commerce datasets. Handles the irregularities common in trade data: holiday gaps, weekend reporting lags, HS code revisions, and missing declarations.

## Features

- **STL Decomposition** -- Seasonal-trend decomposition of trade volume time series with custom handling for irregular customs calendars
- **ARIMA/ETS Forecasting** -- Automatic model selection with confidence intervals and multi-horizon forecasts
- **Changepoint Detection** -- PELT algorithm for detecting sudden shifts in trade patterns (volume drops, price spikes, policy impacts)
- **Granger Causality** -- Test whether one country's exports predict another country's imports across trade corridors
- **HS Code Concentration (HHI)** -- Herfindahl-Hirschman Index for commodity concentration and market dominance analysis
- **Trade Balance Trends** -- Long-run trend extraction and structural break identification in trade balances
- **Anomaly Detection** -- Robust z-scores, Mahalanobis distance, and isolation-based methods for flagging unusual trade activity
- **Publication-Ready Visualizations** -- ggplot2-based plots for seasonal patterns, forecast comparisons, and trend overlays

## Installation

```r
# Install from source
install.packages("trade-stats-engine", repos = NULL, type = "source")

# Or using devtools
devtools::install_github("shahin-hasanov/trade-stats-engine")
```

## Usage

### Decompose Trade Volume

```r
library(tradestats)

# Load monthly trade data
data <- read.csv("trade_monthly.csv")
ts_data <- ts(data$volume, start = c(2018, 1), frequency = 12)

# STL decomposition with customs calendar adjustments
result <- decompose_trade(ts_data, calendar = "customs", robust = TRUE)
plot_decomposition(result)

# Extract the trend component
trend <- result$trend
seasonal <- result$seasonal
```

### Forecast Trade Flows

```r
# Automatic model selection (ARIMA vs ETS)
fc <- forecast_trade(ts_data, horizon = 12, method = "auto")
print(fc$model_summary)

# Multi-horizon forecast with confidence intervals
plot_forecast(fc, ci_levels = c(0.80, 0.95))

# Compare ARIMA and ETS side by side
comparison <- compare_forecasts(ts_data, horizon = 12)
print(comparison$accuracy)
```

### Detect Changepoints in Trade Patterns

```r
# PELT algorithm for mean and variance shifts
cp <- detect_changepoints(ts_data, method = "PELT", penalty = "BIC")

# Inspect detected changepoints
print(cp$locations)
print(cp$summary)

plot_changepoints(ts_data, cp)
```

### Granger Causality for Trade Corridors

```r
# Does China's textile export predict Turkey's textile import?
exports_cn <- ts(china_data$textiles, start = c(2015, 1), frequency = 12)
imports_tr <- ts(turkey_data$textiles, start = c(2015, 1), frequency = 12)

gc <- test_granger_causality(exports_cn, imports_tr, max_lag = 6)
print(gc$results)
```

### Commodity Concentration Analysis

```r
# HHI for HS chapter distribution
hhi <- compute_hhi(trade_data, group_col = "hs_chapter", value_col = "trade_value")
print(hhi$index)       # 0 = perfect competition, 1 = monopoly
print(hhi$top_shares)  # Dominant commodities

plot_concentration(hhi)
```

### Anomaly Detection

```r
# Robust z-score method
anomalies <- detect_anomalies(ts_data, method = "robust_zscore", threshold = 3.0)

# Mahalanobis distance for multivariate data
mv_anomalies <- detect_anomalies_mv(trade_matrix, method = "mahalanobis", alpha = 0.01)

plot_anomalies(ts_data, anomalies)
```

## Performance

No timing results are published yet. Earlier figures in this README were
not backed by a reproducible script and have been removed.

`benchmarks/bench.R` times each core operation on deterministic synthetic
data (fixed seed) and prints the median, min and max elapsed time over
several runs:

| Operation | Synthetic input |
|---|---|
| STL decomposition (`decompose_trade`) | 120 monthly observations |
| Forecast, automatic model selection (`forecast_trade`) | 120 monthly observations, horizon 12 |
| Changepoint detection, PELT (`detect_changepoints`) | 120 monthly observations |
| Granger causality, 6 lags (`test_granger_causality`) | 2 x 120 monthly observations |
| HHI (`compute_hhi`) | 100,000 rows |
| Anomaly detection, robust z-score (`detect_anomalies`) | 3,650 daily observations |

Run it from the repository root (needs the packages listed under
`Imports` in `DESCRIPTION`, plus `pkgload` or an installed `tradestats`):

```bash
Rscript benchmarks/bench.R            # 5 runs per operation
BENCH_RUNS=10 Rscript benchmarks/bench.R
```

The script prints the R version, OS, CPU model and run count with the
results, so reported numbers can be tied to the machine they came from.

## Project Structure

```
trade-stats-engine/
  R/                    # Package source code
  man/                  # Documentation (Rd files)
  tests/testthat/       # Unit tests
  vignettes/            # Long-form documentation
  data-raw/             # Scripts to generate sample data
  benchmarks/           # Timing benchmark (bench.R)
  inst/examples/        # Example analysis scripts
  DESCRIPTION           # Package metadata
  NAMESPACE             # Exported functions
```

## License

Apache License 2.0. See [LICENSE](LICENSE) for details.

## Author

Shahin Hasanov
