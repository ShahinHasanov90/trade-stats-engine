# Tests for decompose_trade()

test_that("decompose_trade returns correct class", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10) + sin(1:120 * pi / 6) * 20,
           start = c(2014, 1), frequency = 12)
  result <- decompose_trade(x)
  expect_s3_class(result, "trade_decomposition")
})

test_that("decompose_trade returns all expected components", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10) + sin(1:120 * pi / 6) * 20,
           start = c(2014, 1), frequency = 12)
  result <- decompose_trade(x)

  expect_true("original" %in% names(result))
  expect_true("trend" %in% names(result))
  expect_true("seasonal" %in% names(result))
  expect_true("remainder" %in% names(result))
  expect_true("stl_fit" %in% names(result))
  expect_true("strength_trend" %in% names(result))
  expect_true("strength_seasonal" %in% names(result))
})

test_that("decompose_trade handles working-days calendar", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10), start = c(2014, 1), frequency = 12)
  result <- decompose_trade(x, calendar = "working_days")
  expect_equal(result$calendar, "working_days")
  expect_length(result$trend, 120)
})

test_that("decompose_trade rejects non-ts input", {
  expect_error(
    decompose_trade(rnorm(100)),
    "must be a ts object"
  )
})

test_that("decompose_trade rejects low frequency", {
  x <- ts(rnorm(20), frequency = 2)
  expect_error(
    decompose_trade(x),
    "frequency must be at least 4"
  )
})

test_that("decompose_trade rejects short series", {
  x <- ts(rnorm(10), start = c(2020, 1), frequency = 12)
  expect_error(
    decompose_trade(x),
    "at least 2 full cycles"
  )
})

test_that("decompose_trade imputes missing values", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10), start = c(2014, 1), frequency = 12)
  x[c(5, 15, 30)] <- NA
  result <- decompose_trade(x, impute_gaps = TRUE)
  expect_equal(result$n_imputed, 3)
  expect_false(any(is.na(result$original)))
})

test_that("decompose_trade strength measures are in [0, 1]", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10) + sin(1:120 * pi / 6) * 50 + 1:120 * 0.5,
           start = c(2014, 1), frequency = 12)
  result <- decompose_trade(x)

  expect_true(result$strength_trend >= 0 && result$strength_trend <= 1)
  expect_true(result$strength_seasonal >= 0 && result$strength_seasonal <= 1)
})

test_that("decompose_trade detects strong seasonality", {
  set.seed(42)
  # Create data with strong seasonal component
  seasonal_part <- rep(c(20, -10, 30, -20, 25, -15, 35, -25, 15, -5, 40, -30), 10)
  x <- ts(100 + seasonal_part + rnorm(120, sd = 2),
           start = c(2014, 1), frequency = 12)
  result <- decompose_trade(x)
  # Seasonal strength should be high for strongly seasonal data
  expect_true(result$strength_seasonal > 0.5)
})

test_that("decompose_trade works with quarterly data", {
  set.seed(42)
  x <- ts(rnorm(40, 100, 10) + sin(1:40 * pi / 2) * 15,
           start = c(2014, 1), frequency = 4)
  result <- decompose_trade(x)
  expect_equal(frequency(result$trend), 4)
})

test_that("decompose_trade robust parameter works", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10), start = c(2014, 1), frequency = 12)
  # Add extreme outliers
  x[c(10, 50)] <- 500

  result_robust <- decompose_trade(x, robust = TRUE)
  result_non_robust <- decompose_trade(x, robust = FALSE)

  # Both should complete without error

  expect_s3_class(result_robust, "trade_decomposition")
  expect_s3_class(result_non_robust, "trade_decomposition")
})
