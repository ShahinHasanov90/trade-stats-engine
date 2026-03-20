#' @title HS Code Concentration Analysis (HHI)
#'
#' @description
#' Herfindahl-Hirschman Index (HHI) computation for commodity concentration
#' and market dominance analysis in trade data.
#'
#' @name concentration_funcs
#' @importFrom dplyr mutate group_by summarise arrange desc n
NULL

#' Compute Herfindahl-Hirschman Index
#'
#' Calculates the HHI for trade data grouped by commodity (HS code), country,
#' or any other grouping variable. The HHI measures market concentration and
#' ranges from near 0 (perfect competition) to 1 (monopoly).
#'
#' @param data A data frame containing trade data.
#' @param group_col Character string specifying the column name for grouping
#'   (e.g., HS chapter, country code). This is the dimension along which
#'   concentration is measured.
#' @param value_col Character string specifying the column name containing
#'   trade values (e.g., `"trade_value"`, `"weight_kg"`).
#' @param normalize Logical. If `TRUE` (default), normalizes HHI to the
#'   \[0, 1\] range. If `FALSE`, returns the raw sum of squared shares
#'   (range: \[1/N, 1\]).
#'
#' @return A list of class `trade_hhi` containing:
#' \describe{
#'   \item{index}{The HHI value (0 to 1 if normalized)}
#'   \item{n_groups}{Number of distinct groups}
#'   \item{top_shares}{Data frame of all groups sorted by share (descending)}
#'   \item{top_5_share}{Combined share of top 5 groups}
#'   \item{classification}{Character: "Unconcentrated", "Moderately Concentrated",
#'     or "Highly Concentrated" (using DOJ thresholds)}
#'   \item{equivalent_n}{Equivalent number of equal-sized groups (1/HHI)}
#' }
#'
#' @details
#' HHI thresholds (US DOJ guidelines, adapted):
#' \itemize{
#'   \item \strong{Unconcentrated}: HHI < 0.15
#'   \item \strong{Moderately Concentrated}: 0.15 <= HHI < 0.25
#'   \item \strong{Highly Concentrated}: HHI >= 0.25
#' }
#'
#' @examples
#' trade_data <- data.frame(
#'   hs_chapter = c("01", "02", "03", "04", "05"),
#'   trade_value = c(500, 200, 150, 100, 50)
#' )
#' hhi <- compute_hhi(trade_data, group_col = "hs_chapter", value_col = "trade_value")
#' print(hhi$index)
#' print(hhi$classification)
#'
#' @export
compute_hhi <- function(data,
                        group_col,
                        value_col,
                        normalize = TRUE) {

  # Validate inputs
  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }

  if (!group_col %in% names(data)) {
    stop(paste0("Column '", group_col, "' not found in data."), call. = FALSE)
  }

  if (!value_col %in% names(data)) {
    stop(paste0("Column '", value_col, "' not found in data."), call. = FALSE)
  }

  values <- data[[value_col]]
  groups <- data[[group_col]]

  if (!is.numeric(values)) {
    stop(paste0("Column '", value_col, "' must be numeric."), call. = FALSE)
  }

  if (any(values < 0, na.rm = TRUE)) {
    stop("Trade values must be non-negative.", call. = FALSE)
  }

  # Aggregate by group
  agg <- stats::aggregate(values, by = list(group = groups), FUN = sum, na.rm = TRUE)
  names(agg) <- c("group", "total_value")

  total <- sum(agg$total_value)

  if (total == 0) {
    stop("Total trade value is zero. Cannot compute concentration.", call. = FALSE)
  }

  # Compute shares
  agg$share <- agg$total_value / total
  agg$share_pct <- round(agg$share * 100, 2)
  agg <- agg[order(-agg$share), ]
  rownames(agg) <- NULL

  n_groups <- nrow(agg)

  # Compute HHI
  hhi_raw <- sum(agg$share^2)

  if (normalize && n_groups > 1) {
    # Normalize to [0, 1]
    hhi <- (hhi_raw - 1 / n_groups) / (1 - 1 / n_groups)
    hhi <- max(0, hhi)  # Ensure non-negative due to floating point
  } else {
    hhi <- hhi_raw
  }

  # Classification
  classification <- if (hhi_raw < 0.15) {
    "Unconcentrated"
  } else if (hhi_raw < 0.25) {
    "Moderately Concentrated"
  } else {
    "Highly Concentrated"
  }

  # Top 5 share
  top_5_share <- sum(utils::head(agg$share, 5))

  # Equivalent number
  equivalent_n <- 1 / hhi_raw

  result <- list(
    index = hhi,
    index_raw = hhi_raw,
    n_groups = n_groups,
    top_shares = agg,
    top_5_share = round(top_5_share, 4),
    classification = classification,
    equivalent_n = round(equivalent_n, 2)
  )

  class(result) <- "trade_hhi"
  result
}


#' Plot Concentration Analysis
#'
#' Creates a bar chart of trade shares by group, with HHI annotation.
#'
#' @param hhi A `trade_hhi` object from [compute_hhi()].
#' @param top_n Integer. Number of top groups to display. Default is 15.
#'   Remaining groups are combined into "Other".
#' @param title Character string for the plot title.
#'
#' @return A `ggplot` object.
#'
#' @export
plot_concentration <- function(hhi,
                               top_n = 15,
                               title = "Trade Concentration by Commodity") {

  if (!inherits(hhi, "trade_hhi")) {
    stop("`hhi` must be a trade_hhi object.", call. = FALSE)
  }

  shares <- hhi$top_shares

  # Limit to top_n groups

  if (nrow(shares) > top_n) {
    top_groups <- shares[1:top_n, ]
    other_share <- sum(shares$share[(top_n + 1):nrow(shares)])
    other_value <- sum(shares$total_value[(top_n + 1):nrow(shares)])
    other_row <- data.frame(
      group = "Other",
      total_value = other_value,
      share = other_share,
      share_pct = round(other_share * 100, 2),
      stringsAsFactors = FALSE
    )
    plot_data <- rbind(top_groups, other_row)
  } else {
    plot_data <- shares
  }

  # Order groups by share
  plot_data$group <- factor(plot_data$group, levels = rev(plot_data$group))

  subtitle <- paste0(
    "HHI = ", round(hhi$index_raw, 4),
    " (", hhi$classification, ")",
    " | Top 5 share: ", round(hhi$top_5_share * 100, 1), "%"
  )

  ggplot2::ggplot(plot_data, ggplot2::aes(x = .data$group, y = .data$share_pct)) +
    ggplot2::geom_bar(stat = "identity", fill = "#2C3E50", width = 0.7) +
    ggplot2::coord_flip() +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = NULL,
      y = "Share (%)"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = 14),
      plot.subtitle = ggplot2::element_text(size = 10, color = "grey40")
    )
}
