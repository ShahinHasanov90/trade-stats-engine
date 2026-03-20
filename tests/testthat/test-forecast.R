# Tests for forecast_trade() and compare_forecasts()

test_that("forecast_trade returns correct class", {
  set.seed(42)
  x <- ts(100 + cumsum(rnorm(120)) + sin(1:120 * pi / 6) * 10,
           start = c(2014, 1), frequency = 12)
  fc <- forecast_trade(x, horizon = 6, method = "arima")
  expect_s3_class(fc, "trade_forecast")
})

test_that("forecast_trade returns all expected components", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10), start = c(2014, 1), frequency = 12)
  fc <- forecast_trade(x, horizon = 12, method = "ets")

  expect_true("forecast" %in% names(fc))
  expect_true("method" %in% names(fc))
  expect_true("model_summary" %in% names(fc))
  expect_true("point_forecast" %in% names(fc))
  expect_true("accuracy" %in% names(fc))
  expect_true("lower" %in% names(fc))
  expect_true("upper" %in% names(fc))
})

test_that("forecast_trade produces correct horizon length", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10), start = c(2014, 1), frequency = 12)
  fc <- forecast_trade(x, horizon = 6)
  expect_length(fc$point_forecast, 6)

  fc24 <- forecast_trade(x, horizon = 24)
  expect_length(fc24$point_forecast, 24)
})

test_that("forecast_trade rejects non-ts input", {
  expect_error(
    forecast_trade(rnorm(100)),
    "must be a ts object"
  )
})

test_that("forecast_trade auto selects between arima and ets", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10), start = c(2014, 1), frequency = 12)
  fc <- forecast_trade(x, horizon = 12, method = "auto")
  expect_true(fc$method %in% c("arima", "ets"))
})

test_that("forecast_trade confidence intervals have correct structure", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10), start = c(2014, 1), frequency = 12)
  fc <- forecast_trade(x, horizon = 12, ci_levels = c(0.80, 0.95))

  expect_equal(nrow(fc$lower), 12)
  expect_equal(ncol(fc$lower), 2)

  # Lower bounds should be below upper bounds
  expect_true(all(fc$lower[, 1] <= fc$upper[, 1]))
  expect_true(all(fc$lower[, 2] <= fc$upper[, 2]))

  # Wider CI should contain narrower CI
  expect_true(all(fc$lower[, 2] <= fc$lower[, 1]))
  expect_true(all(fc$upper[, 2] >= fc$upper[, 1]))
})

test_that("compare_forecasts returns comparison data frame", {
  set.seed(42)
  x <- ts(rnorm(120, 100, 10), start = c(2014, 1), frequency = 12)
  comp <- compare_forecasts(x, horizon = 12, holdout = 12)

  expect_s3_class(comp, "trade_forecast_comparison")
  expect_true("accuracy" %in% names(comp))
  expect_true("recommended" %in% names(comp))
  expect_true(comp$recommended %in% c("arima", "ets"))
  expect_equal(nrow(comp$accuracy), 2)
})
