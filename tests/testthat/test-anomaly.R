# Tests for detect_anomalies() and detect_anomalies_mv()

test_that("detect_anomalies returns correct class", {
  set.seed(42)
  x <- c(rnorm(95, 100, 10), 250, 5, 230, 10, 240)
  result <- detect_anomalies(x, method = "robust_zscore")
  expect_s3_class(result, "trade_anomalies")
})

test_that("detect_anomalies finds known outliers", {
  set.seed(42)
  x <- c(rnorm(95, 100, 5), 250, 5, 230, -50, 240)
  result <- detect_anomalies(x, method = "robust_zscore", threshold = 3.0)

  # Should detect at least some of the extreme values
  expect_true(result$n_anomalies >= 3)

  # The extreme values at positions 96-100 should be flagged
  extreme_positions <- 96:100
  flagged_extreme <- sum(extreme_positions %in% result$indices)
  expect_true(flagged_extreme >= 3)
})

test_that("detect_anomalies works with all methods", {
  set.seed(42)
  x <- c(rnorm(95, 100, 10), 300, -100)

  methods <- c("robust_zscore", "zscore", "iqr", "gesd")
  for (m in methods) {
    result <- detect_anomalies(x, method = m)
    expect_s3_class(result, "trade_anomalies")
    expect_true(result$n_anomalies >= 0)
  }
})

test_that("detect_anomalies returns boundary values", {
  set.seed(42)
  x <- rnorm(100, 100, 10)
  result <- detect_anomalies(x, method = "robust_zscore", threshold = 3.0)

  expect_true(!is.null(result$upper_bound))
  expect_true(!is.null(result$lower_bound))
  expect_true(result$upper_bound > result$lower_bound)
})

test_that("detect_anomalies rejects short input", {
  expect_error(
    detect_anomalies(c(1, 2, 3)),
    "at least 5 observations"
  )
})

test_that("detect_anomalies_mv returns correct class", {
  set.seed(42)
  data <- matrix(rnorm(200), ncol = 2)
  data[1, ] <- c(15, 15)  # Add outlier
  result <- detect_anomalies_mv(data, alpha = 0.01)
  expect_s3_class(result, "trade_anomalies")
})

test_that("detect_anomalies_mv finds multivariate outliers", {
  set.seed(42)
  data <- matrix(rnorm(200, mean = 0, sd = 1), ncol = 2)
  # Add clear outliers
  data[1, ] <- c(10, 10)
  data[2, ] <- c(-10, -10)

  result <- detect_anomalies_mv(data, alpha = 0.01)

  # Should detect the extreme observations
  expect_true(result$n_anomalies >= 2)
  expect_true(1 %in% result$indices)
  expect_true(2 %in% result$indices)
})

test_that("detect_anomalies_mv rejects single-column input", {
  expect_error(
    detect_anomalies_mv(matrix(rnorm(100), ncol = 1)),
    "at least 2 variables"
  )
})

test_that("detect_anomalies scores are non-negative", {
  set.seed(42)
  x <- rnorm(100, 100, 10)
  result <- detect_anomalies(x, method = "robust_zscore")
  expect_true(all(result$scores >= 0))
})
