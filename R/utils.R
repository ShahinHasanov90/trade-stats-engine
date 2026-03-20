#' @title Utility Functions for Trade Data Processing
#'
#' @description
#' Helper functions for HS code parsing, date alignment, missing value
#' imputation, and other common trade data operations.
#'
#' @name utils_funcs
#' @importFrom lubridate ymd year month wday floor_date
#' @importFrom zoo na.approx na.locf rollapply
NULL

#' Parse HS Code into Components
#'
#' Parses a Harmonized System (HS) code string into its hierarchical
#' components: chapter (2-digit), heading (4-digit), subheading (6-digit),
#' and national tariff line (8+ digits).
#'
#' @param hs_code Character vector of HS codes. Can be 2, 4, 6, 8, or
#'   10 digit strings. Leading zeros are preserved.
#'
#' @return A data frame with columns:
#' \describe{
#'   \item{hs_code}{Original HS code}
#'   \item{chapter}{2-digit chapter (e.g., "01")}
#'   \item{heading}{4-digit heading (e.g., "0101") or NA if code < 4 digits}
#'   \item{subheading}{6-digit subheading (e.g., "010121") or NA}
#'   \item{tariff_line}{Full tariff line (8+ digits) or NA}
#'   \item{depth}{Integer indicating the level of detail (1=chapter, 2=heading,
#'     3=subheading, 4=tariff line)}
#' }
#'
#' @examples
#' parse_hs_code(c("010121", "8471", "01", "84714100"))
#'
#' @export
parse_hs_code <- function(hs_code) {
  hs_code <- as.character(hs_code)

  # Ensure leading zeros are preserved
  hs_code <- trimws(hs_code)

  result <- data.frame(
    hs_code = hs_code,
    chapter = NA_character_,
    heading = NA_character_,
    subheading = NA_character_,
    tariff_line = NA_character_,
    depth = NA_integer_,
    stringsAsFactors = FALSE
  )

  for (i in seq_along(hs_code)) {
    code <- hs_code[i]
    n_digits <- nchar(code)

    # Pad to even number of digits if needed
    if (n_digits %% 2 != 0) {
      code <- paste0("0", code)
      n_digits <- nchar(code)
    }

    if (n_digits >= 2) {
      result$chapter[i] <- substr(code, 1, 2)
      result$depth[i] <- 1L
    }

    if (n_digits >= 4) {
      result$heading[i] <- substr(code, 1, 4)
      result$depth[i] <- 2L
    }

    if (n_digits >= 6) {
      result$subheading[i] <- substr(code, 1, 6)
      result$depth[i] <- 3L
    }

    if (n_digits >= 8) {
      result$tariff_line[i] <- code
      result$depth[i] <- 4L
    }
  }

  result
}


#' Align Trade Dates to Standard Periods
#'
#' Aligns irregular trade data dates to standard period boundaries (monthly,
#' quarterly, or yearly). Handles customs-specific date conventions.
#'
#' @param dates A Date vector or character vector parseable by
#'   [lubridate::ymd()].
#' @param period Character string specifying the alignment period.
#'   One of `"month"` (default), `"quarter"`, or `"year"`.
#' @param direction Character string specifying alignment direction.
#'   `"floor"` (default) rounds down to period start, `"ceiling"` rounds
#'   up to period end.
#'
#' @return A Date vector aligned to the specified period boundaries.
#'
#' @examples
#' dates <- as.Date(c("2023-01-15", "2023-02-20", "2023-03-05"))
#' align_trade_dates(dates, period = "month")
#'
#' @export
align_trade_dates <- function(dates,
                              period = c("month", "quarter", "year"),
                              direction = c("floor", "ceiling")) {

  period <- match.arg(period)
  direction <- match.arg(direction)

  # Parse dates if character

  if (is.character(dates)) {
    dates <- lubridate::ymd(dates)
  }

  if (!inherits(dates, "Date")) {
    stop("`dates` must be Date objects or parseable date strings.", call. = FALSE)
  }

  if (direction == "floor") {
    aligned <- lubridate::floor_date(dates, unit = period)
  } else {
    aligned <- lubridate::ceiling_date(dates, unit = period) - 1
  }

  aligned
}


#' Impute Missing Values in Trade Time Series
#'
#' Imputes missing values in trade data using various methods appropriate
#' for time series with potential structural breaks.
#'
#' @param x A `ts` object or numeric vector with NA values.
#' @param method Character string specifying the imputation method. One of:
#'   \describe{
#'     \item{`"linear"`}{(Default) Linear interpolation}
#'     \item{`"locf"`}{Last observation carried forward}
#'     \item{`"mean"`}{Replace with series mean}
#'     \item{`"seasonal"`}{Use same-season average (for seasonal data)}
#'     \item{`"spline"`}{Cubic spline interpolation}
#'   }
#'
#' @return A `ts` object or numeric vector with NAs replaced.
#'
#' @examples
#' x <- ts(c(10, NA, 30, NA, 50, 60), frequency = 12, start = c(2023, 1))
#' impute_missing(x, method = "linear")
#'
#' @export
impute_missing <- function(x,
                           method = c("linear", "locf", "mean", "seasonal", "spline")) {

  method <- match.arg(method)

  is_ts_obj <- is.ts(x)
  x_numeric <- as.numeric(x)
  n_missing <- sum(is.na(x_numeric))

  if (n_missing == 0) {
    return(x)
  }

  if (n_missing == length(x_numeric)) {
    stop("All values are NA. Cannot impute.", call. = FALSE)
  }

  imputed <- switch(method,
    "linear" = {
      result <- zoo::na.approx(x_numeric, na.rm = FALSE)
      # Fill edge NAs
      result <- zoo::na.locf(result, na.rm = FALSE)
      zoo::na.locf(result, fromLast = TRUE, na.rm = FALSE)
    },
    "locf" = {
      result <- zoo::na.locf(x_numeric, na.rm = FALSE)
      zoo::na.locf(result, fromLast = TRUE, na.rm = FALSE)
    },
    "mean" = {
      mu <- mean(x_numeric, na.rm = TRUE)
      ifelse(is.na(x_numeric), mu, x_numeric)
    },
    "seasonal" = {
      if (!is_ts_obj) {
        stop("Seasonal imputation requires a ts object.", call. = FALSE)
      }
      freq <- frequency(x)
      season_indices <- cycle(x)
      for (s in unique(season_indices)) {
        season_mean <- mean(x_numeric[season_indices == s], na.rm = TRUE)
        x_numeric[is.na(x_numeric) & season_indices == s] <- season_mean
      }
      x_numeric
    },
    "spline" = {
      non_na <- which(!is.na(x_numeric))
      if (length(non_na) < 4) {
        # Fall back to linear if too few points for spline
        result <- zoo::na.approx(x_numeric, na.rm = FALSE)
        result <- zoo::na.locf(result, na.rm = FALSE)
        zoo::na.locf(result, fromLast = TRUE, na.rm = FALSE)
      } else {
        spline_fit <- spline(non_na, x_numeric[non_na], xout = seq_along(x_numeric))
        spline_fit$y
      }
    }
  )

  if (is_ts_obj) {
    ts(imputed, start = start(x), frequency = frequency(x))
  } else {
    imputed
  }
}
