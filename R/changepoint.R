#' @title Changepoint Detection for Trade Patterns
#'
#' @description
#' Changepoint detection using the PELT algorithm for detecting sudden shifts
#' in trade patterns such as volume drops, price spikes, or policy impacts.
#'
#' @name changepoint_funcs
#' @importFrom changepoint cpt.mean cpt.var cpt.meanvar cpts
#' @importFrom stats ts
NULL

#' Detect Changepoints in Trade Data
#'
#' Applies changepoint detection algorithms to identify sudden shifts in trade
#' patterns. Supports detection of changes in mean, variance, or both using
#' the PELT (Pruned Exact Linear Time) algorithm.
#'
#' @param x A `ts` object or numeric vector of trade data.
#' @param method Character string specifying the changepoint search method.
#'   One of `"PELT"` (default, Pruned Exact Linear Time), `"BinSeg"`
#'   (Binary Segmentation), or `"SegNeigh"` (Segment Neighbourhood).
#' @param type Character string specifying the type of change to detect.
#'   One of `"mean"` (changes in mean level), `"variance"` (changes in
#'   variance), or `"meanvar"` (changes in both). Default is `"meanvar"`.
#' @param penalty Character string specifying the penalty type for model
#'   selection. One of `"BIC"` (default), `"AIC"`, `"SIC"`, `"MBIC"`,
#'   `"Hannan-Quinn"`, or `"Manual"`.
#' @param pen_value Numeric. Manual penalty value when `penalty = "Manual"`.
#' @param min_segment Integer. Minimum segment length between changepoints.
#'   Default is `2`.
#' @param max_changepoints Integer. Maximum number of changepoints for
#'   `"BinSeg"` method. Default is `10`.
#'
#' @return A list of class `trade_changepoints` containing:
#' \describe{
#'   \item{locations}{Integer vector of changepoint locations (indices)}
#'   \item{dates}{Time values corresponding to changepoint locations}
#'   \item{n_changepoints}{Number of changepoints detected}
#'   \item{summary}{Data frame with changepoint details (location, date,
#'     mean_before, mean_after, magnitude)}
#'   \item{cpt_object}{The underlying `cpt` object from the changepoint package}
#'   \item{segments}{Data frame describing each segment}
#'   \item{method}{Method used}
#'   \item{type}{Type of change detected}
#' }
#'
#' @examples
#' set.seed(42)
#' # Simulate trade data with a sudden drop
#' trade_ts <- ts(
#'   c(rnorm(60, mean = 100, sd = 10), rnorm(60, mean = 70, sd = 10)),
#'   start = c(2014, 1), frequency = 12
#' )
#' cp <- detect_changepoints(trade_ts, method = "PELT", penalty = "BIC")
#' print(cp$locations)
#'
#' @export
detect_changepoints <- function(x,
                                method = c("PELT", "BinSeg", "SegNeigh"),
                                type = c("meanvar", "mean", "variance"),
                                penalty = c("BIC", "AIC", "SIC", "MBIC", "Hannan-Quinn", "Manual"),
                                pen_value = 0,
                                min_segment = 2,
                                max_changepoints = 10) {

  method <- match.arg(method)
  type <- match.arg(type)
  penalty <- match.arg(penalty)

  # Handle ts or numeric input
  is_ts <- is.ts(x)
  x_numeric <- as.numeric(x)

  if (length(x_numeric) < 4) {
    stop("Time series must have at least 4 observations.", call. = FALSE)
  }

  if (any(is.na(x_numeric))) {
    stop("Input contains NA values. Remove or impute before changepoint detection.", call. = FALSE)
  }

  # Select changepoint function based on type

  cpt_func <- switch(type,
    "mean"    = changepoint::cpt.mean,
    "variance" = changepoint::cpt.var,
    "meanvar" = changepoint::cpt.meanvar
  )

  # Build arguments
  cpt_args <- list(
    data = x_numeric,
    method = method,
    penalty = penalty,
    minseglen = min_segment
  )

  if (penalty == "Manual") {
    cpt_args$pen.value <- pen_value
  }

  if (method == "BinSeg") {
    cpt_args$Q <- max_changepoints
  }

  # Detect changepoints
  cpt_result <- do.call(cpt_func, cpt_args)

  # Extract locations
  locations <- changepoint::cpts(cpt_result)

  # Remove the end point if it equals the series length
  locations <- locations[locations < length(x_numeric)]

  # Get time values if ts object
  if (is_ts) {
    time_vals <- as.numeric(time(x))
    dates <- if (length(locations) > 0) time_vals[locations] else numeric(0)
  } else {
    dates <- locations
  }

  n_cp <- length(locations)

  # Build summary
  if (n_cp > 0) {
    summary_df <- build_changepoint_summary(x_numeric, locations, dates)
    segments_df <- build_segments(x_numeric, locations)
  } else {
    summary_df <- data.frame(
      location = integer(0), date = numeric(0),
      mean_before = numeric(0), mean_after = numeric(0),
      magnitude = numeric(0), pct_change = numeric(0),
      stringsAsFactors = FALSE
    )
    segments_df <- data.frame(
      segment = 1, start = 1, end = length(x_numeric),
      mean = mean(x_numeric), sd = sd(x_numeric),
      stringsAsFactors = FALSE
    )
  }

  result <- list(
    locations = locations,
    dates = dates,
    n_changepoints = n_cp,
    summary = summary_df,
    cpt_object = cpt_result,
    segments = segments_df,
    method = method,
    type = type
  )

  class(result) <- "trade_changepoints"
  result
}


#' Build Changepoint Summary Table
#'
#' @param x Numeric vector.
#' @param locations Integer vector of changepoint positions.
#' @param dates Numeric vector of time values.
#' @return Data frame with changepoint details.
#' @keywords internal
build_changepoint_summary <- function(x, locations, dates) {
  n <- length(x)
  summaries <- lapply(seq_along(locations), function(i) {
    loc <- locations[i]
    # Define before/after windows
    start_before <- if (i == 1) 1 else locations[i - 1] + 1
    end_after <- if (i == length(locations)) n else locations[i + 1]

    before <- x[start_before:loc]
    after <- x[(loc + 1):end_after]

    mean_before <- mean(before)
    mean_after <- mean(after)
    magnitude <- mean_after - mean_before
    pct_change <- (magnitude / abs(mean_before)) * 100

    data.frame(
      location = loc,
      date = dates[i],
      mean_before = round(mean_before, 2),
      mean_after = round(mean_after, 2),
      magnitude = round(magnitude, 2),
      pct_change = round(pct_change, 2),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, summaries)
}


#' Build Segments Table
#'
#' @param x Numeric vector.
#' @param locations Integer vector of changepoint positions.
#' @return Data frame describing each segment.
#' @keywords internal
build_segments <- function(x, locations) {
  n <- length(x)
  breaks <- c(0, locations, n)
  n_segments <- length(breaks) - 1

  segments <- lapply(seq_len(n_segments), function(i) {
    seg_start <- breaks[i] + 1
    seg_end <- breaks[i + 1]
    seg_data <- x[seg_start:seg_end]

    data.frame(
      segment = i,
      start = seg_start,
      end = seg_end,
      length = seg_end - seg_start + 1,
      mean = round(mean(seg_data), 2),
      sd = round(sd(seg_data), 2),
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, segments)
}


#' Plot Changepoints
#'
#' Visualizes detected changepoints overlaid on the trade time series with
#' segment means and vertical lines at changepoint locations.
#'
#' @param x A `ts` object or numeric vector of the original trade data.
#' @param cp A `trade_changepoints` object from [detect_changepoints()].
#' @param title Character string for the plot title.
#'
#' @return A `ggplot` object.
#'
#' @export
plot_changepoints <- function(x,
                              cp,
                              title = "Changepoint Detection") {

  if (!inherits(cp, "trade_changepoints")) {
    stop("`cp` must be a trade_changepoints object.", call. = FALSE)
  }

  is_ts_data <- is.ts(x)
  time_index <- if (is_ts_data) as.numeric(time(x)) else seq_along(x)
  x_numeric <- as.numeric(x)

  plot_df <- data.frame(time = time_index, value = x_numeric)

  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$time, y = .data$value)) +
    ggplot2::geom_line(color = "#2C3E50", linewidth = 0.5) +
    ggplot2::labs(title = title, x = "Time", y = "Value") +
    ggplot2::theme_minimal() +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14))

  # Add changepoint lines

  if (cp$n_changepoints > 0) {
    cp_times <- if (is_ts_data) cp$dates else cp$locations
    p <- p + ggplot2::geom_vline(
      xintercept = cp_times,
      color = "#E74C3C", linetype = "dashed", linewidth = 0.8
    )

    # Add segment means
    for (i in seq_len(nrow(cp$segments))) {
      seg <- cp$segments[i, ]
      seg_time <- time_index[seg$start:seg$end]
      p <- p + ggplot2::geom_segment(
        ggplot2::aes(
          x = min(seg_time), xend = max(seg_time),
          y = seg$mean, yend = seg$mean
        ),
        color = "#3498DB", linewidth = 1, linetype = "solid"
      )
    }
  }

  p
}
