#' @title Trade Volume Time Series Decomposition
#'
#' @description
#' STL decomposition for trade volume time series with custom handling for
#' irregular trade data including holidays, weekends, and reporting gaps.
#'
#' @name decompose
#' @import stats
#' @importFrom zoo na.approx
NULL

#' Decompose Trade Time Series
#'
#' Performs STL (Seasonal and Trend decomposition using Loess) on trade volume
#' time series data. Includes pre-processing for irregular trade data such as
#' holiday gaps, weekend reporting lags, and missing declarations.
#'
#' @param x A `ts` object containing trade volume data. Must have a frequency
#'   of at least 4 (quarterly) for meaningful seasonal decomposition.
#' @param calendar Character string specifying the calendar adjustment to apply.
#'   One of `"none"` (default), `"working_days"` (adjusts for typical
#'   public holidays and weekends), or `"trading_days"` (trading day adjustment).
#' @param robust Logical. If `TRUE` (default), uses robust fitting in STL
#'   to reduce the influence of outliers common in trade data.
#' @param s_window Integer or `"periodic"`. The span of the loess window for
#'   seasonal extraction. Default is `"periodic"` which assumes the seasonal
#'   pattern is constant over time.
#' @param t_window Integer or `NULL`. The span of the loess window for trend
#'   extraction. If `NULL`, a suitable default is computed.
#' @param impute_gaps Logical. If `TRUE` (default), missing values are imputed
#'   using linear interpolation before decomposition.
#'
#' @return A list of class `trade_decomposition` containing:
#' \describe{
#'   \item{original}{The original time series (after imputation if applied)}
#'   \item{trend}{The trend component}
#'   \item{seasonal}{The seasonal component}
#'   \item{remainder}{The remainder (irregular) component}
#'   \item{stl_fit}{The underlying `stl` object}
#'   \item{calendar}{Calendar adjustment used}
#'   \item{n_imputed}{Number of values imputed}
#'   \item{strength_trend}{Strength of trend (0 to 1)}
#'   \item{strength_seasonal}{Strength of seasonality (0 to 1)}
#' }
#'
#' @examples
#' # Generate sample monthly trade data
#' set.seed(42)
#' volumes <- ts(
#'   cumsum(rnorm(120, mean = 100, sd = 10)) + sin(1:120 * pi / 6) * 50,
#'   start = c(2014, 1), frequency = 12
#' )
#' result <- decompose_trade(volumes, calendar = "working_days", robust = TRUE)
#' print(result$strength_seasonal)
#'
#' @export
decompose_trade <- function(x,
                            calendar = c("none", "working_days", "trading_days"),
                            robust = TRUE,
                            s_window = "periodic",
                            t_window = NULL,
                            impute_gaps = TRUE) {

  calendar <- match.arg(calendar)

  # Validate input
  if (!is.ts(x)) {
    stop("`x` must be a ts object.", call. = FALSE)
  }

  freq <- frequency(x)
  if (freq < 4) {
    stop("Time series frequency must be at least 4 for decomposition.", call. = FALSE)
  }

  if (length(x) < 2 * freq) {
    stop("Time series must have at least 2 full cycles for decomposition.", call. = FALSE)
  }

  # Count and impute missing values
  n_imputed <- sum(is.na(x))
  if (impute_gaps && n_imputed > 0) {
    x <- zoo::na.approx(x, na.rm = FALSE)
    # Fill any remaining edge NAs with nearest non-NA value
    x <- zoo::na.locf(x, na.rm = FALSE)
    x <- zoo::na.locf(x, fromLast = TRUE, na.rm = FALSE)
  }

  if (any(is.na(x))) {
    stop("Time series contains NA values. Set impute_gaps = TRUE or remove NAs.", call. = FALSE)
  }

  # Apply calendar adjustments
  x_adjusted <- apply_calendar_adjustment(x, calendar)

  # Set t_window if not provided
  if (is.null(t_window)) {
    t_window <- nextodd(ceiling(1.5 * freq / (1 - 1.5 / ifelse(s_window == "periodic", 10, s_window))))
    t_window <- max(t_window, 3)
  }

  # Perform STL decomposition
  stl_fit <- stl(
    x_adjusted,
    s.window = s_window,
    t.window = t_window,
    robust = robust
  )

  # Extract components
  trend_component <- stl_fit$time.series[, "trend"]
  seasonal_component <- stl_fit$time.series[, "seasonal"]
  remainder_component <- stl_fit$time.series[, "remainder"]

  # Compute strength measures (Wang et al., 2006)
  var_remainder <- var(remainder_component)
  strength_trend <- max(0, 1 - var_remainder / var(trend_component + remainder_component))
  strength_seasonal <- max(0, 1 - var_remainder / var(seasonal_component + remainder_component))

  result <- list(
    original = x_adjusted,
    trend = ts(trend_component, start = start(x), frequency = freq),
    seasonal = ts(seasonal_component, start = start(x), frequency = freq),
    remainder = ts(remainder_component, start = start(x), frequency = freq),
    stl_fit = stl_fit,
    calendar = calendar,
    n_imputed = n_imputed,
    strength_trend = strength_trend,
    strength_seasonal = strength_seasonal
  )

  class(result) <- "trade_decomposition"
  result
}


#' Apply Calendar Adjustment to Trade Data
#'
#' @param x A `ts` object.
#' @param calendar Calendar type.
#' @return Adjusted `ts` object.
#' @keywords internal
apply_calendar_adjustment <- function(x, calendar) {
  if (calendar == "none") {
    return(x)
  }

  freq <- frequency(x)
  start_time <- start(x)

  if (calendar == "working_days" && freq == 12) {
    # Adjust for varying month lengths and typical public holidays
    # (fewer working days in December/January, national holidays)
    month_indices <- cycle(x)
    # Approximate working days per month (accounting for office closures)
    working_days <- c(20, 20, 22, 21, 22, 21, 22, 22, 21, 22, 21, 18)
    mean_days <- mean(working_days)
    adjustment <- mean_days / working_days[month_indices]
    x <- x * adjustment
  } else if (calendar == "trading_days" && freq == 12) {
    # Simple trading day adjustment
    month_indices <- cycle(x)
    year_indices <- floor(time(x))
    trading_days <- mapply(function(y, m) {
      days_in_month <- as.numeric(difftime(
        lubridate::floor_date(as.Date(paste0(y, "-", m, "-01")) %m+% months(1), "month"),
        as.Date(paste0(y, "-", m, "-01")),
        units = "days"
      ))
      # Rough estimate: ~71.4% of days are weekdays
      round(days_in_month * 5 / 7)
    }, year_indices, month_indices)
    mean_td <- mean(trading_days)
    adjustment <- mean_td / trading_days
    x <- x * adjustment
  }

  x
}


#' Compute Next Odd Number
#'
#' @param x A numeric value.
#' @return The next odd integer >= x.
#' @keywords internal
nextodd <- function(x) {
  x <- ceiling(x)
  if (x %% 2 == 0) x + 1 else x
}


#' Plot Trade Decomposition
#'
#' Creates a multi-panel plot showing the original series, trend, seasonal,
#' and remainder components from a trade decomposition.
#'
#' @param decomp A `trade_decomposition` object returned by [decompose_trade()].
#' @param title Character string for the plot title. Default is
#'   `"Trade Volume Decomposition"`.
#' @param color Character string for the line color. Default is `"#2C3E50"`.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' \dontrun{
#' result <- decompose_trade(trade_ts, robust = TRUE)
#' plot_decomposition(result, title = "Monthly Exports")
#' }
#'
#' @export
plot_decomposition <- function(decomp,
                               title = "Trade Volume Decomposition",
                               color = "#2C3E50") {

  if (!inherits(decomp, "trade_decomposition")) {
    stop("`decomp` must be a trade_decomposition object.", call. = FALSE)
  }

  # Build data frame for ggplot
  n <- length(decomp$original)
  time_index <- as.numeric(time(decomp$original))

  plot_data <- data.frame(
    time = rep(time_index, 4),
    value = c(
      as.numeric(decomp$original),
      as.numeric(decomp$trend),
      as.numeric(decomp$seasonal),
      as.numeric(decomp$remainder)
    ),
    component = factor(
      rep(c("Original", "Trend", "Seasonal", "Remainder"), each = n),
      levels = c("Original", "Trend", "Seasonal", "Remainder")
    )
  )

  ggplot2::ggplot(plot_data, ggplot2::aes(x = .data$time, y = .data$value)) +
    ggplot2::geom_line(color = color, linewidth = 0.5) +
    ggplot2::facet_wrap(~component, ncol = 1, scales = "free_y") +
    ggplot2::labs(title = title, x = "Time", y = "Value") +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      strip.text = ggplot2::element_text(face = "bold", size = 11),
      plot.title = ggplot2::element_text(face = "bold", size = 14)
    )
}
