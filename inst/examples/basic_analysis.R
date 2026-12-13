# basic_analysis.R
# Full workflow example for the tradestats package.
# Demonstrates: decomposition, forecasting, changepoint detection,
# concentration analysis, and anomaly detection.

library(tradestats)

# ============================================================================
# 1. Generate Sample Trade Data
# ============================================================================

set.seed(42)
n <- 120  # 10 years monthly

# Monthly trade volume with trend, seasonality, and noise
trend <- seq(100, 250, length.out = n)
seasonal <- 40 * sin(2 * pi * (1:n) / 12)
noise <- rnorm(n, sd = 12)

trade_volume <- ts(
  trend + seasonal + noise,
  start = c(2014, 1),
  frequency = 12
)

cat("=== Sample Trade Data ===\n")
cat("Observations:", length(trade_volume), "\n")
cat("Range:", round(min(trade_volume), 1), "to", round(max(trade_volume), 1), "\n\n")

# ============================================================================
# 2. Time Series Decomposition
# ============================================================================

cat("=== STL Decomposition ===\n")

decomp <- decompose_trade(trade_volume, calendar = "working_days", robust = TRUE)

cat("Calendar adjustment: ", decomp$calendar, "\n")
cat("Trend strength:      ", round(decomp$strength_trend, 3), "\n")
cat("Seasonal strength:   ", round(decomp$strength_seasonal, 3), "\n")
cat("Values imputed:      ", decomp$n_imputed, "\n\n")

# Visualize (uncomment to display)
# plot_decomposition(decomp, title = "Monthly Export Volume Decomposition")

# ============================================================================
# 3. Forecasting
# ============================================================================

cat("=== Trade Flow Forecasting ===\n")

# Automatic model selection
fc <- forecast_trade(trade_volume, horizon = 24, method = "auto")
cat(fc$model_summary, "\n")
cat("First 6 forecasted values:", round(fc$point_forecast[1:6], 1), "\n\n")

# Compare ARIMA vs ETS
cat("=== Model Comparison ===\n")
comparison <- compare_forecasts(trade_volume, horizon = 12, holdout = 12)
print(comparison$accuracy)
cat("Recommended method:", comparison$recommended, "\n\n")

# Visualize (uncomment to display)
# plot_forecast(fc, title = "24-Month Export Forecast", show_fitted = TRUE)

# ============================================================================
# 4. Changepoint Detection
# ============================================================================

cat("=== Changepoint Detection ===\n")

# Simulate data with a structural break (e.g., new tariff policy)
trade_with_break <- ts(
  c(rnorm(60, mean = 100, sd = 8), rnorm(60, mean = 65, sd = 8)),
  start = c(2014, 1),
  frequency = 12
)

cp <- detect_changepoints(trade_with_break, method = "PELT", type = "mean")
cat("Changepoints detected:", cp$n_changepoints, "\n")
if (cp$n_changepoints > 0) {
  cat("Locations:", cp$locations, "\n")
  print(cp$summary)
}
cat("\nSegments:\n")
print(cp$segments)
cat("\n")

# ============================================================================
# 5. Granger Causality
# ============================================================================

cat("=== Granger Causality Test ===\n")

# Simulate correlated trade corridor: A's exports -> B's imports with lag
exports_a <- ts(cumsum(rnorm(100, 0.5, 1)), start = c(2015, 1), frequency = 12)
imports_b <- ts(
  c(0, 0, as.numeric(exports_a)[1:98]) + rnorm(100, sd = 0.5),
  start = c(2015, 1),
  frequency = 12
)

gc <- test_granger_causality(exports_a, imports_b, max_lag = 6)
cat("Best lag:", gc$best_lag, "\n")
cat("Is causal:", gc$is_causal, "\n")
cat("Series differenced:", gc$differenced, "\n")
print(gc$results)
cat("\n")

# ============================================================================
# 6. Commodity Concentration (HHI)
# ============================================================================

cat("=== Commodity Concentration ===\n")

trade_by_chapter <- data.frame(
  hs_chapter = sprintf("%02d", 1:20),
  trade_value = c(500, 200, 150, 120, 100, 80, 60, 50, 40, 35,
                  30, 25, 20, 15, 12, 10, 8, 5, 3, 2)
)

hhi <- compute_hhi(trade_by_chapter, group_col = "hs_chapter", value_col = "trade_value")
cat("HHI (normalized):", round(hhi$index, 4), "\n")
cat("HHI (raw):       ", round(hhi$index_raw, 4), "\n")
cat("Classification:  ", hhi$classification, "\n")
cat("Top 5 share:     ", round(hhi$top_5_share * 100, 1), "%\n")
cat("Equivalent N:    ", hhi$equivalent_n, "\n")
cat("\nTop 5 commodities:\n")
print(head(hhi$top_shares, 5))
cat("\n")

# ============================================================================
# 7. Anomaly Detection
# ============================================================================

cat("=== Anomaly Detection ===\n")

# Inject anomalies into trade data
normal_trade <- rnorm(100, mean = 1000, sd = 50)
normal_trade[c(25, 50, 75)] <- c(1500, 200, 1400)
trade_ts <- ts(normal_trade, start = c(2015, 1), frequency = 12)

anomalies <- detect_anomalies(trade_ts, method = "robust_zscore", threshold = 3)
cat("Method:             robust_zscore\n")
cat("Anomalies detected:", anomalies$n_anomalies, "\n")
cat("At positions:       ", anomalies$indices, "\n")
cat("Upper bound:        ", round(anomalies$upper_bound, 1), "\n")
cat("Lower bound:        ", round(anomalies$lower_bound, 1), "\n\n")

# Multivariate anomaly detection
cat("=== Multivariate Anomaly Detection ===\n")
trade_matrix <- data.frame(
  volume = rnorm(100, 1000, 100),
  value = rnorm(100, 50000, 5000),
  unit_price = rnorm(100, 50, 5)
)
trade_matrix[1, ] <- c(5000, 10000, 2)  # Anomalous declaration

mv_result <- detect_anomalies_mv(trade_matrix, alpha = 0.01)
cat("Multivariate anomalies:", mv_result$n_anomalies, "\n")
cat("At positions:", mv_result$indices, "\n\n")

# ============================================================================
# 8. HS Code Parsing
# ============================================================================

cat("=== HS Code Parsing ===\n")
codes <- c("010121", "847141", "0201", "84", "61091000")
parsed <- parse_hs_code(codes)
print(parsed)

cat("\n=== Analysis Complete ===\n")
