# Tests for detect_changepoints()

test_that("detect_changepoints returns correct class", {
  set.seed(42)
  x <- ts(c(rnorm(60, 100, 5), rnorm(60, 70, 5)),
           start = c(2014, 1), frequency = 12)
  cp <- detect_changepoints(x, method = "PELT", type = "mean")
  expect_s3_class(cp, "trade_changepoints")
})

test_that("detect_changepoints finds known changepoint", {
  set.seed(42)
  # Clear mean shift at position 60
  x <- ts(c(rnorm(60, 100, 3), rnorm(60, 50, 3)),
           start = c(2014, 1), frequency = 12)
  cp <- detect_changepoints(x, method = "PELT", type = "mean", penalty = "BIC")

  # Should detect at least one changepoint
  expect_true(cp$n_changepoints >= 1)

  # The detected changepoint should be near position 60
  if (cp$n_changepoints > 0) {
    closest <- min(abs(cp$locations - 60))
    expect_true(closest <= 5)
  }
})

test_that("detect_changepoints returns expected components", {
  set.seed(42)
  x <- ts(c(rnorm(60, 100, 5), rnorm(60, 70, 5)),
           start = c(2014, 1), frequency = 12)
  cp <- detect_changepoints(x, method = "PELT")

  expect_true("locations" %in% names(cp))
  expect_true("n_changepoints" %in% names(cp))
  expect_true("summary" %in% names(cp))
  expect_true("segments" %in% names(cp))
  expect_true("cpt_object" %in% names(cp))
})

test_that("detect_changepoints rejects NA input", {
  x <- c(rnorm(50), NA, rnorm(50))
  expect_error(
    detect_changepoints(x),
    "NA values"
  )
})

test_that("detect_changepoints handles no changepoints", {
  set.seed(42)
  # Constant mean, should find no changepoints (or very few)
  x <- ts(rnorm(120, 100, 5), start = c(2014, 1), frequency = 12)
  cp <- detect_changepoints(x, method = "PELT", type = "mean", penalty = "BIC")

  # Number of segments should be at least 1
  expect_true(nrow(cp$segments) >= 1)
})

test_that("detect_changepoints works with BinSeg method", {
  set.seed(42)
  x <- ts(c(rnorm(40, 100, 3), rnorm(40, 70, 3), rnorm(40, 110, 3)),
           start = c(2014, 1), frequency = 12)
  cp <- detect_changepoints(x, method = "BinSeg", type = "mean", max_changepoints = 5)

  expect_s3_class(cp, "trade_changepoints")
  expect_equal(cp$method, "BinSeg")
})

test_that("detect_changepoints summary has correct columns", {
  set.seed(42)
  x <- ts(c(rnorm(60, 100, 3), rnorm(60, 50, 3)),
           start = c(2014, 1), frequency = 12)
  cp <- detect_changepoints(x, method = "PELT", type = "mean")

  if (cp$n_changepoints > 0) {
    expect_true("mean_before" %in% names(cp$summary))
    expect_true("mean_after" %in% names(cp$summary))
    expect_true("magnitude" %in% names(cp$summary))
    expect_true("pct_change" %in% names(cp$summary))
  }
})

test_that("detect_changepoints segments cover full series", {
  set.seed(42)
  n <- 120
  x <- ts(c(rnorm(60, 100, 5), rnorm(60, 70, 5)),
           start = c(2014, 1), frequency = 12)
  cp <- detect_changepoints(x, method = "PELT")

  total_length <- sum(cp$segments$length)
  expect_equal(total_length, n)
})
