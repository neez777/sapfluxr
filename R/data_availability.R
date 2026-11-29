# Data availability across sources, and trimming to whole local days.
#
# Different loggers cover different periods and have their own gaps. Before
# analysis the user picks whole local days (midnight to midnight) on which every
# source has data, so no day starts or ends part-way through.

#' Summarise when each data source has data
#'
#' For each source, counts the readings on every local calendar day and
#' compares them with the number expected from the source's usual interval.
#'
#' What counts as a reading depends on the source: a pulse for raw heat pulse
#' data (placeholder rows for missing pulses are ignored), a timestamp with at
#' least one valid velocity for `vh_results`, a timestamp with at least one
#' non-missing value for weather and other data frames, and a non-missing
#' `value_raw` for dendrometer and soil moisture series.
#'
#' @param sources A named list of data sources: `heat_pulse_data`, `vh_results`,
#'   `logger_series` or any data frame with a `datetime` column. Names label
#'   the sources.
#' @param tz Time zone that defines the calendar days (normally the analysis
#'   zone). If `NULL`, each source's own zone is used.
#'
#' @return A data frame of class `data_availability` with columns `source`,
#'   `date`, `n` (readings), `expected`, `completeness` (percent, capped at
#'   100) and `interval_min`. Days between a source's first and last reading
#'   with no data are included with `n = 0`.
#'
#' @examples
#' d <- data.frame(datetime = as.POSIXct("2024-11-01", tz = "UTC") + 3600 * (0:47))
#' summarise_data_availability(list(weather = d), tz = "UTC")
#'
#' @seealso [select_common_days()], [trim_to_days()]
#' @export
summarise_data_availability <- function(sources, tz = NULL) {
  if (!is.list(sources) || is.null(names(sources)) || any(!nzchar(names(sources)))) {
    stop("sources must be a named list", call. = FALSE)
  }
  rows <- lapply(names(sources), function(nm) {
    times <- availability_times(sources[[nm]])
    zone <- if (is.null(tz)) lubridate::tz(times) else tz
    if (is.na(zone) || !nzchar(zone)) zone <- "UTC"
    availability_by_day(times, nm, zone)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  class(out) <- c("data_availability", "data.frame")
  out
}

#' Timestamps at which a source has a usable reading
#' @keywords internal
#' @noRd
availability_times <- function(x) {
  if (inherits(x, "heat_pulse_data")) {
    d <- x$diagnostics
    if ("is_missing_pulse" %in% names(d)) d <- d[!d$is_missing_pulse %in% TRUE, , drop = FALSE]
    return(sort(d$datetime))
  }
  if (!is.data.frame(x) || !"datetime" %in% names(x)) {
    stop("Each source must be heat_pulse_data or a data frame with a datetime column",
         call. = FALSE)
  }
  ok <- if (inherits(x, "vh_results")) {
    !is.na(x$Vh_cm_hr_raw)
  } else if (inherits(x, "logger_series")) {
    !is.na(x$value_raw)
  } else {
    num <- vapply(x, is.numeric, logical(1))
    if (any(num)) rowSums(!is.na(as.data.frame(x)[, num, drop = FALSE])) > 0 else rep(TRUE, nrow(x))
  }
  sort(unique(x$datetime[ok & !is.na(x$datetime)]))
}

#' Per-day counts for one source
#' @keywords internal
#' @noRd
availability_by_day <- function(times, name, tz) {
  empty <- data.frame(source = character(0), date = as.Date(character(0)), n = integer(0),
                      expected = numeric(0), completeness = numeric(0),
                      interval_min = numeric(0), stringsAsFactors = FALSE)
  if (length(times) == 0L) return(empty)

  steps <- as.numeric(diff(times), units = "mins")
  steps <- steps[steps > 0 & steps <= 1440]
  interval <- if (length(steps)) as.numeric(names(which.max(table(round(steps, 1))))) else NA_real_
  expected <- if (is.na(interval)) NA_real_ else 1440 / interval

  day <- as.Date(times, tz = tz)
  all_days <- seq(min(day), max(day), by = "day")
  n <- as.integer(table(factor(day, levels = as.character(all_days))))
  data.frame(
    source = name, date = all_days, n = n, expected = expected,
    completeness = if (is.na(expected)) NA_real_ else pmin(100, round(100 * n / expected, 1)),
    interval_min = interval, stringsAsFactors = FALSE
  )
}

#' Days on which every source has enough data
#'
#' @param availability Result of [summarise_data_availability()].
#' @param min_completeness Minimum completeness (percent) every source must
#'   reach on a day. Default 90.
#' @param sources Names of the sources that must all be present. Default: all
#'   sources in `availability`.
#'
#' @return A sorted `Date` vector.
#'
#' @seealso [summarise_data_availability()], [trim_to_days()]
#' @export
select_common_days <- function(availability, min_completeness = 90, sources = NULL) {
  if (!inherits(availability, "data_availability")) {
    stop("availability must come from summarise_data_availability()", call. = FALSE)
  }
  if (is.null(sources)) sources <- unique(availability$source)
  days <- NULL
  for (s in sources) {
    a <- availability[availability$source == s, , drop = FALSE]
    good <- a$date[!is.na(a$completeness) & a$completeness >= min_completeness]
    days <- if (is.null(days)) good else intersect(days, good)
  }
  sort(as.Date(days, origin = "1970-01-01"))
}

#' Trim data to whole local days
#'
#' Keeps only the readings that fall on the chosen local calendar days, from
#' midnight to midnight, so no day starts or ends part-way through. Days need
#' not be consecutive.
#'
#' @param x A `heat_pulse_data`, `vh_results`, `logger_series` or data frame
#'   with a `datetime` column.
#' @param dates `Date` vector of the local days to keep.
#' @param tz Time zone that defines the days (normally the analysis zone). If
#'   `NULL`, the data's own zone is used.
#' @param datetime_col Name of the datetime column for a plain data frame.
#'
#' @return `x` restricted to the chosen days, with its class and attributes
#'   kept. Raw heat pulse data keep each pulse's full set of temperature rows
#'   and record `metadata$trimmed_days`.
#'
#' @examples
#' d <- data.frame(datetime = as.POSIXct("2024-11-01", tz = "UTC") + 3600 * (0:71))
#' nrow(trim_to_days(d, as.Date("2024-11-02"), tz = "UTC"))
#'
#' @seealso [summarise_data_availability()], [select_common_days()],
#'   [subset_heat_pulse_data()]
#' @export
trim_to_days <- function(x, dates, tz = NULL, datetime_col = "datetime") {
  dates <- as.Date(dates)
  if (length(dates) == 0L) stop("dates must contain at least one day", call. = FALSE)

  if (inherits(x, "heat_pulse_data")) {
    zone <- tz %||% lubridate::tz(x$diagnostics$datetime)
    if (is.na(zone) || !nzchar(zone)) zone <- "UTC"
    keep <- as.Date(x$diagnostics$datetime, tz = zone) %in% dates
    out <- filter_heat_pulse_pulses(x, keep)
    out$metadata$trimmed_days <- sort(dates)
    return(out)
  }

  if (!is.data.frame(x)) stop("x must be heat_pulse_data or a data frame", call. = FALSE)
  if (!datetime_col %in% names(x)) {
    stop("Column '", datetime_col, "' not found", call. = FALSE)
  }
  zone <- tz %||% lubridate::tz(x[[datetime_col]])
  if (is.na(zone) || !nzchar(zone)) zone <- "UTC"

  keep <- as.Date(x[[datetime_col]], tz = zone) %in% dates
  out <- x[keep, , drop = FALSE]
  rownames(out) <- NULL
  out <- copy_vh_attributes(x, out)

  rec <- attr(x, "source_records")
  if (is.data.frame(rec) && "datetime" %in% names(rec)) {
    attr(out, "source_records") <- rec[as.Date(rec$datetime, tz = zone) %in% dates, , drop = FALSE]
  }
  attr(out, "trimmed_days") <- sort(dates)
  out
}

#' Keep selected pulses of heat pulse data, with their raw rows
#' @param x A heat_pulse_data object.
#' @param keep Logical vector over `x$diagnostics`.
#' @keywords internal
#' @noRd
filter_heat_pulse_pulses <- function(x, keep) {
  keep[is.na(keep)] <- FALSE
  ids <- x$diagnostics$pulse_id[keep]
  ids <- ids[!is.na(ids)]
  out <- x
  out$diagnostics <- x$diagnostics[keep, , drop = FALSE]
  out$measurements <- x$measurements[x$measurements$pulse_id %in% ids, , drop = FALSE]
  out$metadata$n_pulses <- nrow(out$diagnostics)
  out
}
