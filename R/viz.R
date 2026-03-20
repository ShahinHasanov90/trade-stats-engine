#' @title Visualization Functions for Trade Data
#'
#' @description
#' ggplot2-based visualization functions for trade trends, seasonal plots,
#' and forecast comparisons.
#'
#' @name viz_funcs
#' @importFrom ggplot2 ggplot aes geom_line geom_point geom_ribbon labs theme_minimal scale_color_manual
NULL

#' Plot Trade Trend
#'
#' Creates a line chart of a trade time series with optional smoothing overlay.
#'
#' @param x A `ts` object or numeric vector of trade data.
#' @param smooth Logical. If `TRUE` (default), overlays a LOESS smoothed trend.
#' @param span Numeric. The span parameter for LOESS smoothing. Default is 0.3.
#' @param title Character string for the plot title. Default is `"Trade Trend"`.
#' @param y_label Character string for the y-axis label. Default is `"Value"`.
#' @param color Character string for the line color. Default is `"#2C3E50"`.
#' @param smooth_color Character string for the smoothed trend color.
#'   Default is `"#E74C3C"`.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' \dontrun{
#' trade_ts <- ts(rnorm(120, 100, 10), start = c(2014, 1), frequency = 12)
#' plot_trade_trend(trade_ts, smooth = TRUE)
#' }
#'
#' @export
plot_trade_trend <- function(x,
                             smooth = TRUE,
                             span = 0.3,
                             title = "Trade Trend",
                             y_label = "Value",
                             color = "#2C3E50",
                             smooth_color = "#E74C3C") {

  time_index <- if (is.ts(x)) as.numeric(time(x)) else seq_along(x)
  x_numeric <- as.numeric(x)

  plot_df <- data.frame(time = time_index, value = x_numeric)

  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$time, y = .data$value)) +
    ggplot2::geom_line(color = color, linewidth = 0.5) +
    ggplot2::labs(title = title, x = "Time", y = y_label) +
    ggplot2::theme_minimal() +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14))

  if (smooth && length(x_numeric) >= 10) {
    p <- p + ggplot2::geom_smooth(
      method = "loess",
      formula = y ~ x,
      span = span,
      color = smooth_color,
      se = FALSE,
      linewidth = 0.8
    )
  }

  p
}


#' Plot Seasonal Subseries
#'
#' Creates a seasonal subseries plot showing values for each season (month,
#' quarter) across years. Useful for identifying changing seasonal patterns.
#'
#' @param x A `ts` object with frequency >= 4.
#' @param title Character string for the plot title.
#' @param palette Character vector of colors for years. If `NULL`, uses
#'   a default blue gradient.
#'
#' @return A `ggplot` object.
#'
#' @examples
#' \dontrun{
#' trade_ts <- ts(rnorm(120, 100, 10), start = c(2014, 1), frequency = 12)
#' plot_seasonal(trade_ts, title = "Monthly Export Patterns")
#' }
#'
#' @export
plot_seasonal <- function(x,
                          title = "Seasonal Pattern",
                          palette = NULL) {

  if (!is.ts(x)) {
    stop("`x` must be a ts object.", call. = FALSE)
  }

  freq <- frequency(x)

  if (freq < 4) {
    stop("Seasonal plot requires frequency >= 4.", call. = FALSE)
  }

  # Build data frame
  time_vals <- as.numeric(time(x))
  years <- floor(time_vals)
  seasons <- cycle(x)

  season_labels <- if (freq == 12) {
    month.abb
  } else if (freq == 4) {
    paste0("Q", 1:4)
  } else {
    paste0("S", seq_len(freq))
  }

  plot_df <- data.frame(
    year = factor(years),
    season = factor(seasons, labels = season_labels[1:freq]),
    value = as.numeric(x)
  )

  # Compute seasonal means
  season_means <- stats::aggregate(value ~ season, data = plot_df, FUN = mean)

  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$season, y = .data$value, group = .data$year)) +
    ggplot2::geom_line(ggplot2::aes(color = .data$year), alpha = 0.6, linewidth = 0.4) +
    ggplot2::geom_point(
      data = season_means,
      ggplot2::aes(x = .data$season, y = .data$value, group = 1),
      color = "#E74C3C", size = 3, shape = 18,
      inherit.aes = FALSE
    ) +
    ggplot2::geom_line(
      data = season_means,
      ggplot2::aes(x = .data$season, y = .data$value, group = 1),
      color = "#E74C3C", linewidth = 1,
      inherit.aes = FALSE
    ) +
    ggplot2::labs(title = title, x = "Season", y = "Value", color = "Year") +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 14),
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )

  if (!is.null(palette)) {
    p <- p + ggplot2::scale_color_manual(values = palette)
  }

  p
}
