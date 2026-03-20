#' @title Granger Causality for Trade Corridors
#'
#' @description
#' Granger causality tests for trade corridors: does country A's export
#' predict country B's import? Supports multiple lag orders and
#' stationarity pre-testing.
#'
#' @name causality_funcs
#' @importFrom tseries adf.test
#' @importFrom stats lm anova var embed
NULL

#' Test Granger Causality Between Trade Series
#'
#' Tests whether one trade series Granger-causes another. This is useful for
#' determining whether a country's exports predict another country's imports
#' in the same commodity group (i.e., trade corridor analysis).
#'
#' Performs stationarity checks via ADF test, and runs the F-test version
#' of the Granger causality test at each lag from 1 to `max_lag`.
#'
#' @param cause A `ts` object or numeric vector representing the potential
#'   causal series (e.g., country A's exports).
#' @param effect A `ts` object or numeric vector representing the effect
#'   series (e.g., country B's imports).
#' @param max_lag Integer. Maximum lag order to test. Default is 4.
#' @param significance Numeric. Significance level for the test. Default is 0.05.
#' @param auto_diff Logical. If `TRUE` (default), automatically differences
#'   non-stationary series before testing.
#'
#' @return A list of class `trade_granger` containing:
#' \describe{
#'   \item{results}{Data frame with columns: lag, f_statistic, p_value, significant}
#'   \item{best_lag}{Lag with the lowest p-value}
#'   \item{is_causal}{Logical: is the relationship significant at the best lag?}
#'   \item{adf_cause}{ADF test result for the cause series}
#'   \item{adf_effect}{ADF test result for the effect series}
#'   \item{differenced}{Logical: were the series differenced?}
#'   \item{direction}{Character: description of the tested direction}
#' }
#'
#' @details
#' The Granger causality test determines whether past values of the cause
#' series improve the prediction of the effect series beyond what is
#' achieved by the effect series' own past values alone.
#'
#' The null hypothesis is that the cause series does NOT Granger-cause the
#' effect series. A low p-value rejects this null, suggesting causality.
#'
#' @examples
#' set.seed(42)
#' # Simulate correlated trade flows with lag
#' exports <- ts(cumsum(rnorm(100)), start = c(2015, 1), frequency = 12)
#' imports <- ts(
#'   c(0, 0, as.numeric(exports)[1:98]) + rnorm(100, sd = 0.5),
#'   start = c(2015, 1), frequency = 12
#' )
#' gc <- test_granger_causality(exports, imports, max_lag = 4)
#' print(gc$results)
#'
#' @export
test_granger_causality <- function(cause,
                                   effect,
                                   max_lag = 4,
                                   significance = 0.05,
                                   auto_diff = TRUE) {

  # Validate inputs
  cause_vec <- as.numeric(cause)
  effect_vec <- as.numeric(effect)

  if (length(cause_vec) != length(effect_vec)) {
    stop("Cause and effect series must have the same length.", call. = FALSE)
  }

  if (length(cause_vec) < max_lag + 3) {
    stop("Time series too short for the specified max_lag.", call. = FALSE)
  }

  if (any(is.na(cause_vec)) || any(is.na(effect_vec))) {
    stop("Input series contain NA values. Remove or impute before testing.", call. = FALSE)
  }

  # Stationarity tests
  adf_cause <- tryCatch(
    tseries::adf.test(cause_vec),
    error = function(e) list(p.value = NA, statistic = NA)
  )
  adf_effect <- tryCatch(
    tseries::adf.test(effect_vec),
    error = function(e) list(p.value = NA, statistic = NA)
  )

  # Auto-difference if needed
  differenced <- FALSE
  if (auto_diff) {
    cause_nonstationary <- is.na(adf_cause$p.value) || adf_cause$p.value > significance
    effect_nonstationary <- is.na(adf_effect$p.value) || adf_effect$p.value > significance

    if (cause_nonstationary || effect_nonstationary) {
      cause_vec <- diff(cause_vec)
      effect_vec <- diff(effect_vec)
      differenced <- TRUE
    }
  }

  n <- length(cause_vec)

  # Run Granger test at each lag
  results <- lapply(seq_len(max_lag), function(lag) {
    granger_f_test(cause_vec, effect_vec, lag)
  })

  results_df <- data.frame(
    lag = seq_len(max_lag),
    f_statistic = sapply(results, function(r) r$f_stat),
    p_value = sapply(results, function(r) r$p_value),
    stringsAsFactors = FALSE
  )
  results_df$significant <- results_df$p_value < significance

  # Find best lag
  best_idx <- which.min(results_df$p_value)
  best_lag <- results_df$lag[best_idx]
  is_causal <- results_df$significant[best_idx]

  result <- list(
    results = results_df,
    best_lag = best_lag,
    is_causal = is_causal,
    adf_cause = adf_cause,
    adf_effect = adf_effect,
    differenced = differenced,
    direction = "cause -> effect"
  )

  class(result) <- "trade_granger"
  result
}


#' Granger F-Test at a Specific Lag
#'
#' @param cause Numeric vector (cause series).
#' @param effect Numeric vector (effect series).
#' @param lag Integer lag order.
#' @return List with f_stat and p_value.
#' @keywords internal
granger_f_test <- function(cause, effect, lag) {
  n <- length(effect)

  if (n <= 2 * lag + 1) {
    return(list(f_stat = NA, p_value = NA))
  }

  # Build lagged matrix
  y <- effect[(lag + 1):n]
  n_obs <- length(y)

  # Restricted model: y ~ lags(y)
  y_lags <- matrix(NA, nrow = n_obs, ncol = lag)
  for (j in seq_len(lag)) {
    y_lags[, j] <- effect[(lag + 1 - j):(n - j)]
  }

  # Unrestricted model: y ~ lags(y) + lags(cause)
  x_lags <- matrix(NA, nrow = n_obs, ncol = lag)
  for (j in seq_len(lag)) {
    x_lags[, j] <- cause[(lag + 1 - j):(n - j)]
  }

  restricted_data <- data.frame(y = y, y_lags)
  unrestricted_data <- data.frame(y = y, y_lags, x_lags)

  # Fit models
  restricted_model <- lm(y ~ ., data = restricted_data)
  unrestricted_model <- lm(y ~ ., data = unrestricted_data)

  # F-test
  anova_result <- anova(restricted_model, unrestricted_model)

  f_stat <- anova_result$F[2]
  p_value <- anova_result$`Pr(>F)`[2]

  if (is.null(f_stat) || is.na(f_stat)) {
    f_stat <- NA
    p_value <- NA
  }

  list(f_stat = f_stat, p_value = p_value)
}
