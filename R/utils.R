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
