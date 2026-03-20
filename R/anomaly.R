#' @title Statistical Anomaly Detection for Trade Data
#'
#' @description
#' Anomaly detection methods for identifying unusual patterns in trade data.
#' Includes robust z-scores, Mahalanobis distance, and isolation-based methods.
#'
#' @name anomaly_funcs
#' @importFrom stats median mad sd mahalanobis cov qchisq
NULL

#' Detect Anomalies in Univariate Trade Data
#'
#' Identifies anomalous observations in a trade time series using one of
#' several statistical methods. Designed for detecting unusual trade volumes,
#' values, or unit prices.
#'
#' @param x A `ts` object or numeric vector of trade data.
#' @param method Character string specifying the detection method. One of:
#'   \describe{
#'     \item{`"robust_zscore"`}{(Default) Uses median and MAD instead of mean/SD,
#'       robust to outliers}
#'     \item{`"zscore"`}{Standard z-score method}
#'     \item{`"iqr"`}{Interquartile range method (Tukey's fences)}
#'     \item{`"gesd"`}{Generalized Extreme Studentized Deviate test}
#'   }
#' @param threshold Numeric. Detection threshold. Interpretation depends on
#'   the method:
#'   \itemize{
#'     \item For z-score methods: number of standard deviations (default 3.0)
#'     \item For IQR: multiplier of IQR (default 1.5)
#'   }
#' @param max_anomalies Integer. Maximum number of anomalies to return for
#'   GESD method. Default is `NULL` (10% of data).
#'
#' @return A list of class `trade_anomalies` containing:
#' \describe{
#'   \item{indices}{Integer vector of anomaly indices}
#'   \item{values}{Values at anomaly positions}
#'   \item{scores}{Anomaly scores for all observations}
#'   \item{threshold}{Threshold used}
#'   \item{n_anomalies}{Number of anomalies detected}
#'   \item{is_anomaly}{Logical vector (TRUE for anomalies)}
#'   \item{method}{Method used}
#'   \item{upper_bound}{Upper threshold boundary}
#'   \item{lower_bound}{Lower threshold boundary}
#' }
#'
#' @examples
#' set.seed(42)
#' trade_data <- c(rnorm(95, mean = 100, sd = 10), 200, 5, 180, 10, 195)
#' anomalies <- detect_anomalies(trade_data, method = "robust_zscore", threshold = 3.0)
#' print(anomalies$indices)
#'
#' @export
detect_anomalies <- function(x,
                             method = c("robust_zscore", "zscore", "iqr", "gesd"),
                             threshold = NULL,
                             max_anomalies = NULL) {

  method <- match.arg(method)

  x_numeric <- as.numeric(x)
  n <- length(x_numeric)

  if (n < 5) {
    stop("Need at least 5 observations for anomaly detection.", call. = FALSE)
  }

  if (any(is.na(x_numeric))) {
    warning("NA values found. They will be excluded from threshold computation.")
  }

  # Set default thresholds
  if (is.null(threshold)) {
    threshold <- switch(method,
      "robust_zscore" = 3.0,
      "zscore" = 3.0,
      "iqr" = 1.5,
      "gesd" = 3.0
    )
  }

  result <- switch(method,
    "robust_zscore" = detect_robust_zscore(x_numeric, threshold),
    "zscore"        = detect_zscore(x_numeric, threshold),
    "iqr"           = detect_iqr(x_numeric, threshold),
    "gesd"          = detect_gesd(x_numeric, threshold, max_anomalies)
  )

  result$method <- method
  class(result) <- "trade_anomalies"
  result
}


#' Robust Z-Score Anomaly Detection
#'
#' @param x Numeric vector.
#' @param threshold Z-score threshold.
#' @return Anomaly detection result list.
#' @keywords internal
detect_robust_zscore <- function(x, threshold) {
  med <- median(x, na.rm = TRUE)
  mad_val <- mad(x, na.rm = TRUE)

  if (mad_val == 0) {
    mad_val <- sd(x, na.rm = TRUE) * 0.6745
  }

  if (mad_val == 0) {
    scores <- rep(0, length(x))
  } else {
    scores <- abs(x - med) / mad_val
  }

  is_anomaly <- scores > threshold
  is_anomaly[is.na(is_anomaly)] <- FALSE
  indices <- which(is_anomaly)

  list(
    indices = indices,
    values = x[indices],
    scores = scores,
    threshold = threshold,
    n_anomalies = length(indices),
    is_anomaly = is_anomaly,
    upper_bound = med + threshold * mad_val,
    lower_bound = med - threshold * mad_val
  )
}


#' Standard Z-Score Anomaly Detection
#'
#' @param x Numeric vector.
#' @param threshold Z-score threshold.
#' @return Anomaly detection result list.
#' @keywords internal
detect_zscore <- function(x, threshold) {
  mu <- mean(x, na.rm = TRUE)
  sigma <- sd(x, na.rm = TRUE)

  if (sigma == 0) {
    scores <- rep(0, length(x))
  } else {
    scores <- abs(x - mu) / sigma
  }

  is_anomaly <- scores > threshold
  is_anomaly[is.na(is_anomaly)] <- FALSE
  indices <- which(is_anomaly)

  list(
    indices = indices,
    values = x[indices],
    scores = scores,
    threshold = threshold,
    n_anomalies = length(indices),
    is_anomaly = is_anomaly,
    upper_bound = mu + threshold * sigma,
    lower_bound = mu - threshold * sigma
  )
}


#' IQR-Based Anomaly Detection
#'
#' @param x Numeric vector.
#' @param threshold IQR multiplier.
#' @return Anomaly detection result list.
#' @keywords internal
detect_iqr <- function(x, threshold) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1

  lower <- q1 - threshold * iqr
  upper <- q3 + threshold * iqr

  is_anomaly <- (x < lower | x > upper)
  is_anomaly[is.na(is_anomaly)] <- FALSE
  indices <- which(is_anomaly)

  # Score: distance from nearest fence, normalized by IQR
  scores <- pmax(0, pmax(lower - x, x - upper)) / max(iqr, 1e-10)

  list(
    indices = indices,
    values = x[indices],
    scores = as.numeric(scores),
    threshold = threshold,
    n_anomalies = length(indices),
    is_anomaly = is_anomaly,
    upper_bound = as.numeric(upper),
    lower_bound = as.numeric(lower)
  )
}


#' GESD Anomaly Detection
#'
#' Generalized Extreme Studentized Deviate test.
#'
#' @param x Numeric vector.
#' @param threshold Not directly used; alpha level derived as 1 - pnorm(threshold).
#' @param max_anomalies Maximum number of anomalies.
#' @return Anomaly detection result list.
#' @keywords internal
detect_gesd <- function(x, threshold, max_anomalies = NULL) {
  n <- length(x)
  if (is.null(max_anomalies)) {
    max_anomalies <- max(1, floor(0.1 * n))
  }

  x_work <- x
  anomaly_indices <- integer(0)

  for (i in seq_len(max_anomalies)) {
    if (length(x_work) < 3) break

    mu <- mean(x_work, na.rm = TRUE)
    sigma <- sd(x_work, na.rm = TRUE)

    if (sigma == 0) break

    deviations <- abs(x_work - mu) / sigma
    max_dev <- max(deviations, na.rm = TRUE)

    # Critical value (approximate)
    alpha <- 1 - pnorm(threshold)
    p <- 1 - alpha / (2 * (n - i + 1))
    t_crit <- qt(p, df = n - i - 1)
    lambda <- ((n - i) * t_crit) / sqrt((n - i - 1 + t_crit^2) * (n - i + 1))

    if (max_dev > lambda) {
      outlier_pos <- which.max(deviations)
      original_idx <- which(x == x_work[outlier_pos] & !(seq_along(x) %in% anomaly_indices))
      if (length(original_idx) > 0) {
        anomaly_indices <- c(anomaly_indices, original_idx[1])
      }
      x_work <- x_work[-outlier_pos]
    } else {
      break
    }
  }

  # Compute scores
  med <- median(x, na.rm = TRUE)
  mad_val <- mad(x, na.rm = TRUE)
  if (mad_val == 0) mad_val <- sd(x, na.rm = TRUE) * 0.6745
  scores <- if (mad_val > 0) abs(x - med) / mad_val else rep(0, n)

  is_anomaly <- seq_along(x) %in% anomaly_indices

  list(
    indices = sort(anomaly_indices),
    values = x[sort(anomaly_indices)],
    scores = scores,
    threshold = threshold,
    n_anomalies = length(anomaly_indices),
    is_anomaly = is_anomaly,
    upper_bound = med + threshold * mad_val,
    lower_bound = med - threshold * mad_val
  )
}


#' Detect Anomalies in Multivariate Trade Data
#'
#' Uses Mahalanobis distance to detect anomalous observations in multivariate
#' trade data (e.g., simultaneous consideration of volume, value, and unit price).
#'
#' @param data A numeric matrix or data frame where each row is an observation
#'   and each column is a variable.
#' @param method Character string. Currently supports `"mahalanobis"`.
#'   Default is `"mahalanobis"`.
#' @param alpha Numeric. Significance level for the chi-squared threshold.
#'   Default is 0.01.
#'
#' @return A list of class `trade_anomalies` containing:
#' \describe{
#'   \item{indices}{Integer vector of anomaly indices}
#'   \item{distances}{Mahalanobis distances for all observations}
#'   \item{threshold}{Chi-squared threshold value}
#'   \item{n_anomalies}{Number of anomalies detected}
#'   \item{is_anomaly}{Logical vector}
#'   \item{method}{Method used}
#' }
#'
#' @examples
#' set.seed(42)
#' normal_data <- matrix(rnorm(200), ncol = 2)
#' # Add some outliers
#' normal_data[1, ] <- c(10, 10)
#' normal_data[2, ] <- c(-8, 8)
#' result <- detect_anomalies_mv(normal_data, alpha = 0.01)
#' print(result$indices)
#'
#' @export
detect_anomalies_mv <- function(data,
                                method = "mahalanobis",
                                alpha = 0.01) {

  if (is.data.frame(data)) {
    data <- as.matrix(data[, sapply(data, is.numeric)])
  }

  if (!is.matrix(data)) {
    stop("`data` must be a numeric matrix or data frame.", call. = FALSE)
  }

  if (ncol(data) < 2) {
    stop("Multivariate anomaly detection requires at least 2 variables.", call. = FALSE)
  }

  if (nrow(data) <= ncol(data)) {
    stop("Need more observations than variables.", call. = FALSE)
  }

  # Remove rows with NAs for covariance computation
  complete_rows <- complete.cases(data)
  data_complete <- data[complete_rows, , drop = FALSE]

  # Compute Mahalanobis distance
  center <- colMeans(data_complete)
  cov_matrix <- cov(data_complete)

  # Check for singular covariance
  if (det(cov_matrix) < .Machine$double.eps) {
    warning("Covariance matrix is near-singular. Adding small regularization.")
    cov_matrix <- cov_matrix + diag(ncol(data)) * 1e-6
  }

  distances <- rep(NA_real_, nrow(data))
  distances[complete_rows] <- mahalanobis(data_complete, center, cov_matrix)

  # Chi-squared threshold
  p <- ncol(data)
  threshold <- qchisq(1 - alpha, df = p)

  is_anomaly <- !is.na(distances) & distances > threshold
  indices <- which(is_anomaly)

  result <- list(
    indices = indices,
    distances = distances,
    scores = distances,
    threshold = threshold,
    n_anomalies = length(indices),
    is_anomaly = is_anomaly,
    method = "mahalanobis",
    values = if (length(indices) > 0) data[indices, , drop = FALSE] else matrix(nrow = 0, ncol = ncol(data)),
    upper_bound = threshold,
    lower_bound = 0
  )

  class(result) <- "trade_anomalies"
  result
}


#' Plot Anomalies
#'
#' Visualizes detected anomalies on a time series with highlighted points
#' and threshold boundaries.
#'
#' @param x A `ts` object or numeric vector of the original data.
#' @param anomalies A `trade_anomalies` object from [detect_anomalies()].
#' @param title Character string for the plot title.
#'
#' @return A `ggplot` object.
#'
#' @export
plot_anomalies <- function(x,
                           anomalies,
                           title = "Anomaly Detection") {

  if (!inherits(anomalies, "trade_anomalies")) {
    stop("`anomalies` must be a trade_anomalies object.", call. = FALSE)
  }

  time_index <- if (is.ts(x)) as.numeric(time(x)) else seq_along(x)
  x_numeric <- as.numeric(x)

  plot_df <- data.frame(
    time = time_index,
    value = x_numeric,
    is_anomaly = anomalies$is_anomaly
  )

  p <- ggplot2::ggplot(plot_df, ggplot2::aes(x = .data$time, y = .data$value)) +
    ggplot2::geom_line(color = "#2C3E50", linewidth = 0.5) +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = title, x = "Time", y = "Value") +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14))

  # Add anomaly points
  anomaly_df <- plot_df[plot_df$is_anomaly, ]
  if (nrow(anomaly_df) > 0) {
    p <- p + ggplot2::geom_point(
      data = anomaly_df,
      ggplot2::aes(x = .data$time, y = .data$value),
      color = "#E74C3C", size = 3
    )
  }

  # Add threshold boundaries
  if (!is.null(anomalies$upper_bound) && !is.null(anomalies$lower_bound)) {
    p <- p +
      ggplot2::geom_hline(
        yintercept = anomalies$upper_bound,
        linetype = "dashed", color = "#E67E22", linewidth = 0.5
      ) +
      ggplot2::geom_hline(
        yintercept = anomalies$lower_bound,
        linetype = "dashed", color = "#E67E22", linewidth = 0.5
      )
  }

  p
}
