# Laying out long calls in a generated script.
#
# write_script() builds each call as one line of code. These split a long one
# over several lines by its text, so no value is read and written again.

#' Split the arguments inside a call's parentheses
#'
#' @param text The text between the parentheses, for example
#'   `'a = 1, b = c(1, 2)'`.
#' @return Character vector of arguments, trimmed. Commas inside brackets or
#'   quotes don't split.
#' @keywords internal
#' @noRd
split_arguments <- function(text) {
  if (!nzchar(trimws(text))) return(character(0))
  scan <- scan_code(text)
  commas <- which(scan$chars == "," & scan$depth == 0L & !scan$quoted)
  trimws(substring(text, c(1L, commas + 1L), c(commas - 1L, length(scan$chars))))
}

#' Bracket depth and quoting of each character of a line of code
#'
#' @param text One line of R code.
#' @return List of vectors with one value per character: `chars`; `depth`, the
#'   number of brackets open around it (an opening or closing bracket counts as
#'   outside its own pair); and `quoted`, whether it is in a string or a
#'   backticked name, quotes included.
#' @keywords internal
#' @noRd
scan_code <- function(text) {
  chars <- strsplit(text, "", fixed = TRUE)[[1]]
  depth <- integer(length(chars))
  quoted <- logical(length(chars))
  open <- 0L
  quote <- ""
  escaped <- FALSE
  for (i in seq_along(chars)) {
    char <- chars[i]
    if (nzchar(quote)) {
      quoted[i] <- TRUE
      depth[i] <- open
      if (escaped) {
        escaped <- FALSE
      } else if (char == "\\") {
        escaped <- TRUE
      } else if (char == quote) {
        quote <- ""
      }
      next
    }
    if (char %in% c("\"", "'", "`")) {
      quote <- char
      quoted[i] <- TRUE
    }
    if (char %in% c(")", "]", "}")) open <- open - 1L
    depth[i] <- open
    if (char %in% c("(", "[", "{")) open <- open + 1L
  }
  list(chars = chars, depth = depth, quoted = quoted)
}

#' Wrap a call that is too long for one line
#'
#' Puts each argument on a line of its own, and wraps those that are still too
#' long. The values in a plain `c()` are packed several to a line.
#'
#' @param code One line of R code: a call, with or without `name = ` before it.
#'   Anything else is returned on one line.
#' @param indent Spaces before the first line.
#' @param width Longest line wanted.
#' @param room Characters that will be added to a call left on one line: a comma
#'   or pipe after it, or an assignment before it.
#' @return Character vector of lines, each starting with `indent` spaces or
#'   more.
#' @keywords internal
#' @noRd
wrap_call <- function(code, indent = 0L, width = 90L, room = 0L) {
  pad <- strrep(" ", indent)
  whole <- paste0(pad, code)
  if (nchar(whole) <= width - room) return(whole)

  # The name before the call may be backticked; the call itself is a plain or
  # `package::` name whose brackets close at the end of the text.
  head <- regmatches(code, regexpr(
    "^((`[^`]+`|[[:alpha:].][[:alnum:]._]*) = )?[[:alpha:].][[:alnum:]._:]*\\(", code,
    perl = TRUE
  ))
  if (length(head) == 0) return(whole)
  scan <- scan_code(code)
  start <- nchar(head)
  closing <- which(scan$chars == ")" & scan$depth == 0L & !scan$quoted)
  if (length(closing) == 0 || closing[1] != length(scan$chars)) return(whole)
  args <- split_arguments(substr(code, start + 1L, length(scan$chars) - 1L))
  if (length(args) == 0) return(whole)

  inner <- if (grepl("(^| )c\\($", head) && !any(grepl("(", args, fixed = TRUE))) {
    pack_arguments(args, indent + 2L, width)
  } else {
    blocks <- lapply(args, wrap_call, indent = indent + 2L, width = width, room = 1L)
    for (i in seq_len(length(blocks) - 1L)) {
      last <- length(blocks[[i]])
      blocks[[i]][last] <- paste0(blocks[[i]][last], ",")
    }
    unlist(blocks)
  }
  c(paste0(pad, head), inner, paste0(pad, ")"))
}

#' Fill lines with short arguments
#'
#' @param args Character vector of arguments.
#' @param indent Spaces before each line.
#' @param width Longest line wanted.
#' @return Character vector of lines.
#' @keywords internal
#' @noRd
pack_arguments <- function(args, indent, width) {
  args <- paste0(args, c(rep(",", length(args) - 1L), ""))
  lines <- character()
  current <- strrep(" ", indent)
  for (i in seq_along(args)) {
    started <- nchar(current) > indent
    if (started && nchar(current) + 1L + nchar(args[i]) > width) {
      lines <- c(lines, current)
      current <- strrep(" ", indent)
      started <- FALSE
    }
    current <- paste0(current, if (started) " ", args[i])
  }
  c(lines, current)
}
