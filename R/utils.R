# Small helpers shared across the package.

#' Use a default when a value is NULL
#'
#' @param x Value to test.
#' @param y Default returned when `x` is `NULL`.
#' @return `x`, or `y` when `x` is `NULL`.
#' @keywords internal
#' @noRd
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

#' Format a count with thousands separators
#'
#' @param n Numeric vector of counts.
#' @return Character vector, for example `"1,881"`.
#' @keywords internal
#' @noRd
format_count <- function(n) {
  format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
}

#' Join items as a bulleted message
#'
#' @param items Character vector of message lines.
#' @return One string with each item on its own line, prefixed by `"* "`.
#' @keywords internal
#' @noRd
bullets <- function(items) {
  paste0("* ", items, collapse = "\n")
}

#' Detect measurement interval from datetime stamps
#'
#' @param datetime POSIXct vector
#' @return Numeric. Interval in hours
#' @keywords internal
#' @noRd
detect_interval <- function(datetime) {
  if (length(datetime) < 2) {
    stop("Need at least 2 datetime values to detect interval")
  }

  # Sort datetime
  datetime <- sort(datetime)

  # Calculate differences
  diffs <- as.numeric(difftime(datetime[-1], datetime[-length(datetime)],
                               units = "hours"))

  # Remove outliers (gaps in data)
  # Use median instead of mode to be robust to irregular spacing
  interval_hours <- median(diffs, na.rm = TRUE)

  # Round to common intervals
  if (abs(interval_hours - 1.0) < 0.1) {
    interval_hours <- 1.0  # Hourly
  } else if (abs(interval_hours - 0.5) < 0.05) {
    interval_hours <- 0.5  # Half-hourly
  } else if (abs(interval_hours - 0.25) < 0.05) {
    interval_hours <- 0.25  # 15-minute
  }

  return(interval_hours)
}

