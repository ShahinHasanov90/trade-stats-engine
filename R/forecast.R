#' @title Trade Flow Forecasting
#'
#' @description
#' ARIMA and ETS forecasting with automatic model selection, confidence
#' intervals, and multi-horizon forecasts for trade flow time series.
#'
#' @name forecast_funcs
#' @importFrom forecast auto.arima ets forecast accuracy
#' @importFrom stats ts frequency
NULL

#' Forecast Trade Flows
#'
#' Generates forecasts for trade flow time series using ARIMA, ETS, or
#' automatic model selection. Supports multi-horizon forecasts with
#' configurable confidence intervals.
#'
#' @param x A `ts` object containing trade flow data.
#' @param horizon Integer. Number of periods ahead to forecast. Default is 12.
#' @param method Character string specifying the forecasting method. One of
#'   `"auto"` (automatic selection between ARIMA and ETS based on AICc),
#'   `"arima"` (ARIMA only), or `"ets"` (ETS only). Default is `"auto"`.
#' @param ci_levels Numeric vector of confidence interval levels. Default is
#'   `c(0.80, 0.95)`.
#' @param xreg Optional matrix of external regressors for ARIMA models.
#'   Must have rows equal to `length(x)`.
#' @param newxreg Optional matrix of future external regressors for the
#'   forecast period. Must have `horizon` rows.
#' @param lambda Box-Cox transformation parameter. `NULL` for no transformation,
#'   `"auto"` for automatic selection. Default is `NULL`.
#' @param stepwise Logical. If `TRUE` (default), uses stepwise search for
#'   ARIMA model selection (faster but may miss the global optimum).
#'
#' @return A list of class `trade_forecast` containing:
#' \describe{
#'   \item{forecast}{The forecast object from the `forecast` package}
#'   \item{method}{The method used}
#'   \item{model_summary}{A character string describing the selected model}
#'   \item{fitted}{Fitted values from the model}
#'   \item{residuals}{Model residuals}
#'   \item{accuracy}{In-sample accuracy measures}
#'   \item{point_forecast}{Numeric vector of point forecasts}
#'   \item{lower}{Matrix of lower confidence bounds}
#'   \item{upper}{Matrix of upper confidence bounds}
#'   \item{horizon}{Forecast horizon used}
#' }
#'
#' @examples
#' set.seed(42)
#' trade_ts <- ts(
#'   100 + cumsum(rnorm(120)) + sin(1:120 * pi / 6) * 20,
#'   start = c(2014, 1), frequency = 12
#' )
#' fc <- forecast_trade(trade_ts, horizon = 12, method = "auto")
#' print(fc$model_summary)
#'
#' @export
forecast_trade <- function(x,
                           horizon = 12,
                           method = c("auto", "arima", "ets"),
                           ci_levels = c(0.80, 0.95),
                           xreg = NULL,
                           newxreg = NULL,
                           lambda = NULL,
                           stepwise = TRUE) {

  method <- match.arg(method)

  # Validate input
  if (!is.ts(x)) {
    stop("`x` must be a ts object.", call. = FALSE)
  }

  if (horizon < 1) {
    stop("`horizon` must be a positive integer.", call. = FALSE)
  }

  if (any(is.na(x))) {
    warning("Time series contains NA values. Consider imputing before forecasting.")
  }

  # Handle lambda
  if (!is.null(lambda) && lambda == "auto") {
    lambda <- forecast::BoxCox.lambda(x)
  }

  # Fit model based on method
  if (method == "arima" || method == "auto") {
    arima_fit <- forecast::auto.arima(
      x,
      xreg = xreg,
      lambda = lambda,
      stepwise = stepwise,
      approximation = stepwise
    )
  }

  if (method == "ets" || method == "auto") {
    ets_fit <- forecast::ets(x, lambda = lambda)
  }

  # Select best model for "auto"
  if (method == "auto") {
    if (arima_fit$aicc <= ets_fit$aicc) {
      selected_model <- arima_fit
      selected_method <- "arima"
    } else {
      selected_model <- ets_fit
      selected_method <- "ets"
    }
  } else if (method == "arima") {
    selected_model <- arima_fit
    selected_method <- "arima"
  } else {
    selected_model <- ets_fit
    selected_method <- "ets"
  }

  # Generate forecast
  if (selected_method == "arima" && !is.null(newxreg)) {
    fc <- forecast::forecast(selected_model, h = horizon, level = ci_levels * 100, xreg = newxreg)
  } else {
    fc <- forecast::forecast(selected_model, h = horizon, level = ci_levels * 100)
  }

  # Build model summary string
  model_summary <- paste0(
    "Method: ", toupper(selected_method),
    " | Model: ", as.character(fc$method),
    " | AICc: ", round(selected_model$aicc, 2),
    " | Horizon: ", horizon
  )

  # Extract accuracy
  acc <- forecast::accuracy(selected_model)

  result <- list(
    forecast = fc,
    method = selected_method,
    model_summary = model_summary,
    fitted = fitted(selected_model),
    residuals = residuals(selected_model),
    accuracy = acc,
    point_forecast = as.numeric(fc$mean),
    lower = as.matrix(fc$lower),
    upper = as.matrix(fc$upper),
    horizon = horizon
  )

  class(result) <- "trade_forecast"
  result
}


#' Compare ARIMA and ETS Forecasts
#'
#' Fits both ARIMA and ETS models, generates forecasts from each, and compares
#' their accuracy using cross-validation or holdout sets.
#'
#' @param x A `ts` object containing trade flow data.
#' @param horizon Integer. Forecast horizon. Default is 12.
#' @param holdout Integer. Number of observations to hold out for testing.
#'   Default is `horizon`.
#' @param ci_levels Numeric vector of confidence interval levels.
#'
#' @return A list of class `trade_forecast_comparison` containing:
#' \describe{
#'   \item{arima}{The ARIMA trade_forecast object}
#'   \item{ets}{The ETS trade_forecast object}
#'   \item{accuracy}{Data frame comparing accuracy metrics}
#'   \item{recommended}{Character string: "arima" or "ets"}
#' }
#'
#' @examples
#' \dontrun{
#' comp <- compare_forecasts(trade_ts, horizon = 12)
#' print(comp$accuracy)
#' print(comp$recommended)
#' }
#'
#' @export
compare_forecasts <- function(x,
                              horizon = 12,
                              holdout = horizon,
                              ci_levels = c(0.80, 0.95)) {

  if (!is.ts(x)) {
    stop("`x` must be a ts object.", call. = FALSE)
  }

  n <- length(x)
  if (holdout >= n - 2 * frequency(x)) {
    stop("Not enough data for holdout comparison. Reduce `holdout`.", call. = FALSE)
  }

  # Split into train/test
  train <- window(x, end = time(x)[n - holdout])
  test <- window(x, start = time(x)[n - holdout + 1])

  # Fit both models on training data
  arima_fc <- forecast_trade(train, horizon = holdout, method = "arima", ci_levels = ci_levels)
  ets_fc <- forecast_trade(train, horizon = holdout, method = "ets", ci_levels = ci_levels)

  # Compute test-set accuracy
  arima_acc <- forecast::accuracy(arima_fc$forecast, test)
  ets_acc <- forecast::accuracy(ets_fc$forecast, test)

  # Build comparison data frame
  accuracy_df <- data.frame(
    Model = c("ARIMA", "ETS"),
    RMSE = c(arima_acc["Test set", "RMSE"], ets_acc["Test set", "RMSE"]),
    MAE = c(arima_acc["Test set", "MAE"], ets_acc["Test set", "MAE"]),
    MAPE = c(arima_acc["Test set", "MAPE"], ets_acc["Test set", "MAPE"]),
    stringsAsFactors = FALSE
  )

  # Recommend based on RMSE

  recommended <- if (accuracy_df$RMSE[1] <= accuracy_df$RMSE[2]) "arima" else "ets"

  result <- list(
    arima = arima_fc,
    ets = ets_fc,
    accuracy = accuracy_df,
    recommended = recommended
  )

  class(result) <- "trade_forecast_comparison"
  result
}


#' Plot Trade Forecast
#'
#' Generates a ggplot2 visualization of trade flow forecasts with confidence
#' intervals and historical data overlay.
#'
#' @param fc A `trade_forecast` object returned by [forecast_trade()].
#' @param ci_levels Numeric vector of confidence interval levels to display.
#'   Default is `c(0.80, 0.95)`.
#' @param title Character string for the plot title. Default is
#'   `"Trade Flow Forecast"`.
#' @param show_fitted Logical. If `TRUE`, overlays fitted values on the
#'   historical period. Default is `FALSE`.
#'
#' @return A `ggplot` object.
#'
#' @export
plot_forecast <- function(fc,
                          ci_levels = c(0.80, 0.95),
                          title = "Trade Flow Forecast",
                          show_fitted = FALSE) {

  if (!inherits(fc, "trade_forecast")) {
    stop("`fc` must be a trade_forecast object.", call. = FALSE)
  }

  fc_obj <- fc$forecast

  # Historical data
  hist_time <- as.numeric(time(fc_obj$x))
  hist_values <- as.numeric(fc_obj$x)

  # Forecast data
  fc_time <- as.numeric(time(fc_obj$mean))
  fc_values <- as.numeric(fc_obj$mean)

  # Build base data frame
  plot_data <- data.frame(
    time = c(hist_time, fc_time),
    value = c(hist_values, fc_values),
    type = c(rep("Historical", length(hist_time)), rep("Forecast", length(fc_time)))
  )

  p <- ggplot2::ggplot() +
    ggplot2::geom_line(
      data = plot_data[plot_data$type == "Historical", ],
      ggplot2::aes(x = .data$time, y = .data$value),
      color = "#2C3E50", linewidth = 0.6
    ) +
    ggplot2::geom_line(
      data = plot_data[plot_data$type == "Forecast", ],
      ggplot2::aes(x = .data$time, y = .data$value),
      color = "#E74C3C", linewidth = 0.7
    )

  # Add confidence ribbons
  if (!is.null(fc_obj$lower) && ncol(fc_obj$lower) >= 1) {
    ci_data <- data.frame(
      time = fc_time,
      lower_80 = fc_obj$lower[, 1],
      upper_80 = fc_obj$upper[, 1]
    )
    p <- p + ggplot2::geom_ribbon(
      data = ci_data,
      ggplot2::aes(x = .data$time, ymin = .data$lower_80, ymax = .data$upper_80),
      fill = "#E74C3C", alpha = 0.2
    )
  }

  if (!is.null(fc_obj$lower) && ncol(fc_obj$lower) >= 2) {
    ci_data_95 <- data.frame(
      time = fc_time,
      lower_95 = fc_obj$lower[, 2],
      upper_95 = fc_obj$upper[, 2]
    )
    p <- p + ggplot2::geom_ribbon(
      data = ci_data_95,
      ggplot2::aes(x = .data$time, ymin = .data$lower_95, ymax = .data$upper_95),
      fill = "#E74C3C", alpha = 0.1
    )
  }

  # Optionally show fitted values
  if (show_fitted) {
    fitted_data <- data.frame(
      time = hist_time,
      fitted = as.numeric(fc$fitted)
    )
    p <- p + ggplot2::geom_line(
      data = fitted_data,
      ggplot2::aes(x = .data$time, y = .data$fitted),
      color = "#3498DB", linetype = "dashed", linewidth = 0.5
    )
  }

  p + ggplot2::labs(title = title, x = "Time", y = "Trade Value") +
    ggplot2::theme_minimal() +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14))
}
