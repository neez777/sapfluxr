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
#' least one velocity for imported velocities, a non-missing `value` for
#' dendrometer and soil moisture series, and a timestamp with at least one
#' non-missing value for weather and other data frames.
#'
#' @param sources A named list of data sources, as returned by the readers:
#'   raw heat pulse data ([read_heat_pulse()]), velocities
#'   ([read_velocity()], including its named list for several probes or
#'   deployments), weather ([read_weather()]), series ([read_series()]) or
#'   any data frame with a `datetime` column. Names label the sources. A
#'   series table holding several series (for example one dendrometer per
#'   tree) is shown as one source per series, labelled `"<name>: <series>"`,
#'   and so is a named list of velocity tables.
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
  sources <- expand_sources(sources)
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

#' Split multi-unit sources into one source per unit
#'
#' @param sources Named list of sources.
#' @return Named list with series tables split by `series` and lists of
#'   velocity tables flattened, labelled `"<name>: <unit>"`.
#' @keywords internal
#' @noRd
expand_sources <- function(sources) {
  out <- list()
  for (nm in names(sources)) {
    src <- sources[[nm]]
    if (is.list(src) && !is.data.frame(src) && !inherits(src, "heat_pulse_data") &&
        length(src) > 0 && all(vapply(src, is.data.frame, logical(1)))) {
      names(src) <- paste0(nm, ": ", names(src) %||% seq_along(src))
      out <- c(out, src)
    } else if (is.data.frame(src) && all(c("series", "value") %in% names(src)) &&
               length(unique(src$series)) > 1) {
      parts <- split(src, factor(src$series, levels = unique(src$series)))
      names(parts) <- paste0(nm, ": ", names(parts))
      out <- c(out, parts)
    } else {
      out[[nm]] <- src
    }
  }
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
  ok <- if ("vh_raw_cm_hr" %in% names(x)) {
    !is.na(x$vh_raw_cm_hr)
  } else if (inherits(x, "vh_results")) {
    !is.na(x$Vh_cm_hr_raw)
  } else if (inherits(x, "logger_series")) {
    !is.na(x$value_raw)
  } else if (all(c("series", "value") %in% names(x))) {
    !is.na(x$value)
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
#' Lists the days that can be analysed with every source, to give to
#' [trim_to_days()].
#'
#' @param availability Result of [summarise_data_availability()].
#' @param min_completeness Minimum completeness (percent) every source must
#'   reach on a day. Default 90.
#' @param sources Names of the sources that must all be present. Default: all
#'   sources in `availability`.
#'
#' @return A sorted `Date` vector.
#'
#' @examples
#' hourly <- function(n) {
#'   data.frame(datetime = as.POSIXct("2024-11-01", tz = "UTC") + 3600 * (0:(n - 1)))
#' }
#' have <- summarise_data_availability(list(velocity = hourly(72), weather = hourly(48)),
#'                                     tz = "UTC")
#' select_common_days(have)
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
#' midnight to midnight, so no day starts or ends part-way through. Choose the
#' days with `dates` (for example from [select_common_days()]; they need not
#' be consecutive), with a `from`/`to` range, or both.
#'
#' Apply it to the imported data before [sapflow()]. Data read with a
#' sapfluxr reader remember the trim, so [write_script()] writes it after the
#' import line.
#'
#' @param x Data from a reader: raw heat pulse data ([read_heat_pulse()]),
#'   velocities ([read_velocity()], or its named list for several units),
#'   weather ([read_weather()]), series ([read_series()]) or any data frame
#'   with a `datetime` column.
#' @param dates `Date` vector of the local days to keep.
#' @param from,to First and last local day to keep (`Date`, or text such as
#'   `"2024-11-02"`); `NULL` leaves that end open.
#' @param tz Time zone that defines the days (normally the analysis zone,
#'   from [site_standard_tz()]). If `NULL`, the data's own zone is used.
#' @param datetime_col Name of the datetime column for a plain data frame.
#'
#' @return `x` restricted to the chosen days, with its class and attributes
#'   kept and the days kept recorded in `attr(x, "trimmed_days")` (raw heat
#'   pulse data: `metadata$trimmed_days`). Raw heat pulse data keep each
#'   pulse's full set of temperature rows.
#'
#' @examples
#' d <- data.frame(datetime = as.POSIXct("2024-11-01", tz = "UTC") + 3600 * (0:71))
#' nrow(trim_to_days(d, as.Date("2024-11-02"), tz = "UTC"))
#' nrow(trim_to_days(d, from = "2024-11-02", tz = "UTC"))
#'
#' @seealso [summarise_data_availability()], [select_common_days()]
#' @export
trim_to_days <- function(x, dates = NULL, from = NULL, to = NULL, tz = NULL,
                         datetime_col = "datetime") {
  if (is.null(dates) && is.null(from) && is.null(to)) {
    stop("Give `dates`, or `from` and/or `to`.", call. = FALSE)
  }
  if (!is.null(dates)) {
    dates <- as.Date(dates)
    if (length(dates) == 0L || anyNA(dates)) {
      stop("`dates` must contain at least one valid day.", call. = FALSE)
    }
  }
  as_day <- function(v, name) {
    if (is.null(v)) return(NULL)
    d <- tryCatch(as.Date(v), error = function(e) NA)
    if (length(d) != 1L || is.na(d)) {
      stop("`", name, "` must be a single day, such as \"2024-11-02\".", call. = FALSE)
    }
    d
  }
  from <- as_day(from, "from")
  to <- as_day(to, "to")

  # Several units from one reader (a named list of tables): trim each
  if (is.list(x) && !is.data.frame(x) && !inherits(x, "heat_pulse_data") &&
      length(x) > 0 && all(vapply(x, is.data.frame, logical(1)))) {
    return(lapply(x, trim_to_days, dates = dates, from = from, to = to, tz = tz,
                  datetime_col = datetime_col))
  }

  wanted <- function(day) {
    keep <- !is.na(day)
    if (!is.null(dates)) keep <- keep & day %in% dates
    if (!is.null(from)) keep <- keep & day >= from
    if (!is.null(to)) keep <- keep & day <= to
    keep
  }
  record <- function(out) {
    chain_call(x, out, "trim_to_days", list(
      dates = if (!is.null(dates)) dates_call(dates),
      from = if (!is.null(from)) format(from),
      to = if (!is.null(to)) format(to),
      tz = tz,
      datetime_col = if (!identical(datetime_col, "datetime")) datetime_col))
  }

  if (inherits(x, "heat_pulse_data")) {
    zone <- tz %||% lubridate::tz(x$diagnostics$datetime)
    if (is.na(zone) || !nzchar(zone)) zone <- "UTC"
    day <- as.Date(x$diagnostics$datetime, tz = zone)
    keep <- wanted(day)
    out <- filter_heat_pulse_pulses(x, keep)
    out$metadata$trimmed_days <- sort(unique(day[keep]))
    return(record(out))
  }

  if (!is.data.frame(x)) stop("x must be heat_pulse_data or a data frame", call. = FALSE)
  if (!datetime_col %in% names(x)) {
    stop("Column '", datetime_col, "' not found", call. = FALSE)
  }
  zone <- tz %||% lubridate::tz(x[[datetime_col]])
  if (is.na(zone) || !nzchar(zone)) zone <- "UTC"

  day <- as.Date(x[[datetime_col]], tz = zone)
  keep <- wanted(day)
  out <- x[keep, , drop = FALSE]
  if (!inherits(out, "tbl_df")) rownames(out) <- NULL
  out <- copy_vh_attributes(x, out)

  rec <- attr(x, "source_records")
  if (is.data.frame(rec) && "datetime" %in% names(rec)) {
    attr(out, "source_records") <- rec[wanted(as.Date(rec$datetime, tz = zone)), , drop = FALSE]
  }
  attr(out, "trimmed_days") <- sort(unique(day[keep]))
  record(out)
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
