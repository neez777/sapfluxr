# Clock alignment: one analysis time zone for every data source.
#
# Loggers disagree about what their clocks mean. Some write UTC, some write
# local time (and a few label local time as "Z"). These helpers let a user say
# what each source's clock actually reads, move every source onto one analysis
# zone (the site's local standard time, so days stay 24 hours long), and check
# the answer against the diurnal cycle in the data.

#' Standard-time zone for a site
#'
#' Returns the zone to use for analysis: the site's local *standard* time, with
#' no daylight saving. Loggers do not follow daylight saving, and it would make
#' some days 23 or 25 hours long.
#'
#' A zone that never uses daylight saving (for example `"Australia/Perth"`) is
#' returned unchanged. A zone that does (for example `"Australia/Sydney"`) is
#' replaced by the fixed-offset `Etc/GMT` zone for its standard offset
#' (`"Etc/GMT-10"`). Zones with a half-hour standard offset that also use
#' daylight saving (Adelaide, Lord Howe) have no fixed IANA equivalent, so the
#' civil zone is returned with a warning.
#'
#' @param tz IANA time zone name, for example `"Australia/Sydney"`.
#' @param years Years whose rules are inspected. Default 2024.
#'
#' @return A time zone name usable with [lubridate::with_tz()].
#'
#' @examples
#' site_standard_tz("Australia/Perth")
#' site_standard_tz("Australia/Sydney")
#'
#' @seealso [format_utc_offset()], [apply_clock_offset()]
#' @export
site_standard_tz <- function(tz, years = NULL) {
  offsets <- tz_offsets_hours(tz, years)

  # Never changes: the IANA zone is already fixed
  if (length(unique(round(offsets, 4))) == 1L) return(tz)

  std <- min(offsets)
  if (abs(std - round(std)) > 1e-6) {
    warning("The standard offset of ", tz, " (", format_utc_offset(std),
            ") is not a whole hour and the zone uses daylight saving, so no ",
            "fixed-offset zone exists. The civil time zone is used instead: ",
            "days around daylight-saving changes will not be 24 hours long.",
            call. = FALSE)
    return(tz)
  }

  std <- as.integer(round(std))
  if (std == 0L) return("Etc/GMT")
  # Etc/GMT zones have the opposite sign convention: UTC+10 is "Etc/GMT-10"
  paste0("Etc/GMT", if (std > 0L) "-" else "+", abs(std))
}

#' Standard UTC offset of a site
#'
#' The offset (hours ahead of UTC) of a zone's standard time, without daylight
#' saving: 8 for `"Australia/Perth"`, 10 for
#' `"Australia/Sydney"`, 5.5 for `"Asia/Kolkata"`.
#'
#' @param tz IANA time zone name, for example from [site_standard_tz()].
#' @param years Years whose rules are inspected. Default 2024.
#'
#' @return A single number of hours.
#'
#' @examples
#' standard_utc_offset("Australia/Sydney")
#'
#' @seealso [site_standard_tz()], [format_utc_offset()]
#' @export
standard_utc_offset <- function(tz, years = NULL) {
  min(tz_offsets_hours(tz, years))
}

#' UTC offsets (hours) a zone takes through the sampled years
#' @keywords internal
#' @noRd
tz_offsets_hours <- function(tz, years = NULL) {
  if (!is.character(tz) || length(tz) != 1L || is.na(tz) || !tz %in% OlsonNames()) {
    stop("tz must be a valid IANA time zone name, for example \"Australia/Perth\"",
         call. = FALSE)
  }
  if (is.null(years)) years <- 2024L
  utc <- unlist(lapply(years, function(y) {
    seq(as.POSIXct(sprintf("%d-01-01 12:00:00", y), tz = "UTC"),
        by = "15 days", length.out = 25)
  }), use.names = FALSE)
  utc <- as.POSIXct(utc, origin = "1970-01-01", tz = "UTC")
  local_face <- as.POSIXct(format(utc, tz = tz, usetz = FALSE), tz = "UTC")
  as.numeric(difftime(local_face, utc, units = "hours"))
}

#' Format a UTC offset for display
#'
#' @param hours Offset from UTC in hours (may be fractional), for example `8`
#'   or `5.5`. Vectorised.
#'
#' @return Character, for example `"UTC+08:00"` or `"UTC-03:30"`.
#'
#' @examples
#' format_utc_offset(c(8, -3.5, 0))
#'
#' @seealso [site_standard_tz()]
#' @export
format_utc_offset <- function(hours) {
  total_min <- round(abs(hours) * 60)
  out <- sprintf("UTC%s%02d:%02d", ifelse(hours < 0, "-", "+"),
                 as.integer(total_min %/% 60), as.integer(total_min %% 60))
  out[is.na(hours)] <- NA_character_
  out
}

#' Move timestamps from a logger clock to the analysis time zone
#'
#' Says what a logger's clock reads and converts every timestamp to the
#' analysis zone. A clock that "reads UTC+8" has each stamp's *face value*
#' taken as UTC+8 and converted: the label the importer attached (often a
#' wrong `"UTC"`) is ignored, so mislabelled data are handled correctly.
#'
#' Works on raw heat pulse data, logger-summary `vh_results`, and any data
#' frame with a datetime column (weather, dendrometer, soil moisture). Apply it
#' once, to the original data: a second call is refused so an offset cannot be
#' applied twice. The offset used is stored on the result.
#'
#' @param x A `heat_pulse_data`, `vh_results` or data frame.
#' @param utc_offset Hours the logger clock is ahead of UTC (for example `8`
#'   for a clock set to Perth time, `0` for a UTC logger, `-5` for US Eastern
#'   standard time). Fractions such as `5.5` are allowed.
#' @param tz Analysis time zone, usually from [site_standard_tz()].
#' @param datetime_col Name of the datetime column for a plain data frame.
#'
#' @return `x` with every timestamp expressed in `tz`. A `heat_pulse_data`
#'   object records `metadata$clock_offset` and `metadata$timezone`; other
#'   objects record `attr(x, "clock_offset")`.
#'
#' @examples
#' d <- data.frame(
#'   datetime = as.POSIXct("2024-11-01 08:00:00", tz = "UTC"),
#'   value = 1
#' )
#' # Logger clock reads Perth time (UTC+8), although it was labelled UTC
#' apply_clock_offset(d, utc_offset = 8, tz = "Australia/Perth")
#'
#' @seealso [site_standard_tz()], [estimate_clock_offset()], [fix_clock_drift()]
#' @export
apply_clock_offset <- function(x, utc_offset, tz, datetime_col = "datetime") {
  if (!is.numeric(utc_offset) || length(utc_offset) != 1L ||
      !is.finite(utc_offset) || abs(utc_offset) > 24) {
    stop("utc_offset must be a single number of hours between -24 and 24",
         call. = FALSE)
  }
  if (!is.character(tz) || length(tz) != 1L || is.na(tz) || !tz %in% OlsonNames()) {
    stop("tz must be a valid IANA time zone name", call. = FALSE)
  }

  if (inherits(x, "heat_pulse_data")) {
    if (!is.null(x$metadata$clock_offset)) {
      stop("A clock offset (", format_utc_offset(x$metadata$clock_offset),
           ") has already been applied. Apply the offset to the original data.",
           call. = FALSE)
    }
    x$measurements <- shift_posix_columns(x$measurements, utc_offset, tz)
    x$diagnostics <- shift_posix_columns(x$diagnostics, utc_offset, tz)
    if (is.data.frame(x$gap_detection$gap_report)) {
      x$gap_detection$gap_report <-
        shift_posix_columns(x$gap_detection$gap_report, utc_offset, tz)
    }
    x$metadata$clock_offset <- utc_offset
    x$metadata$timezone <- tz
    return(x)
  }

  if (!is.data.frame(x)) {
    stop("x must be a heat_pulse_data object or a data frame", call. = FALSE)
  }
  if (!is.null(attr(x, "clock_offset"))) {
    stop("A clock offset (", format_utc_offset(attr(x, "clock_offset")),
         ") has already been applied. Apply the offset to the original data.",
         call. = FALSE)
  }
  if (!datetime_col %in% names(x)) {
    stop("Column '", datetime_col, "' not found", call. = FALSE)
  }

  x[[datetime_col]] <- shift_datetime(x[[datetime_col]], utc_offset, tz)

  # Logger-summary results keep the logger's original values alongside
  if (inherits(x, "vh_results") && is.data.frame(attr(x, "source_records"))) {
    rec <- attr(x, "source_records")
    rec$datetime <- shift_datetime(rec$datetime, utc_offset, tz)
    attr(x, "source_records") <- rec
  }

  attr(x, "clock_offset") <- utc_offset
  x
}

#' Shift one datetime vector (face value read as `utc_offset`, shown in `tz`)
#' @keywords internal
#' @noRd
shift_datetime <- function(dt, utc_offset, tz) {
  if (!inherits(dt, "POSIXct")) stop("datetime must be POSIXct", call. = FALSE)
  face <- lubridate::force_tz(dt, "UTC")
  lubridate::with_tz(face - utc_offset * 3600, tz)
}

#' Shift every POSIXct column of a data frame
#' @keywords internal
#' @noRd
shift_posix_columns <- function(df, utc_offset, tz) {
  if (!is.data.frame(df)) return(df)
  for (nm in names(df)) {
    if (inherits(df[[nm]], "POSIXct")) df[[nm]] <- shift_datetime(df[[nm]], utc_offset, tz)
  }
  df
}

#' Estimate a logger's clock offset from its diurnal cycle
#'
#' Compares the mean daily profile of a signal with the sun at the site and
#' returns the clock offset (hours ahead of UTC) that lines them up best. Use
#' it as a check on what a file's format implies, not as a replacement.
#'
#' The reference is daylight at the site (from solar elevation) passed through
#' a first-order lag with a time constant typical of each signal: 0.75 h for
#' sap flow, 1.5 h for air temperature and VPD, and 4 h for a dendrometer
#' (inverted, because stems shrink by day). The constants were set against a
#' Perth *Eucalyptus* record, so expect the answer to be good to roughly an
#' hour elsewhere. The offset is found by circular cross-correlation over a
#' 24-hour window centred on the one the longitude implies.
#'
#' The record is cut into windows of `window_days` days, each compared with the
#' sun on its own dates (the sun rises and sets at different times through the
#' year), and the median offset is returned. How far the windows disagree
#' (`spread`) shows how trustworthy the answer is: a dendrometer's daily
#' pattern, for example, shifts with soil moisture and season, so its estimate
#' is often marked inconclusive.
#'
#' @param datetime POSIXct timestamps. Their face value is read as the
#'   logger's clock; any time zone label is ignored.
#' @param value Numeric signal with a diurnal cycle (sap velocity, air
#'   temperature, VPD, stem diameter).
#' @param latitude,longitude Site coordinates in decimal degrees.
#' @param signal One of `"sap_flow"`, `"air_temperature"`, `"vpd"`,
#'   `"dendrometer"`.
#' @param min_days Minimum number of days of data in a window (default 3).
#' @param window_days Length of each window in days (default 14).
#'
#' @return A list with `utc_offset` (hours, to the nearest 0.25), `score` (the
#'   median best correlation), `margin` (best minus the best competing offset
#'   more than 2 h away), `spread` (interquartile range of the window
#'   estimates in hours; `NA` with fewer than 4 windows), `n_windows`,
#'   `n_days` and `inconclusive` (TRUE when no window could be used, the score
#'   is below 0.5, the margin below 0.05, or the spread above 1.5 h).
#'
#' @examples
#' \dontrun{
#' est <- estimate_clock_offset(weather$datetime, weather$air_temp_c,
#'                              latitude = -31.95, longitude = 115.85,
#'                              signal = "air_temperature")
#' format_utc_offset(est$utc_offset)
#' }
#'
#' @seealso [apply_clock_offset()]
#' @export
estimate_clock_offset <- function(datetime, value, latitude, longitude,
                                  signal = c("sap_flow", "air_temperature",
                                             "vpd", "dendrometer"),
                                  min_days = 3, window_days = 14) {
  signal <- match.arg(signal)
  if (!requireNamespace("suncalc", quietly = TRUE)) {
    stop("Package 'suncalc' is required to estimate a clock offset", call. = FALSE)
  }
  if (!inherits(datetime, "POSIXct")) stop("datetime must be POSIXct", call. = FALSE)
  if (length(datetime) != length(value)) {
    stop("datetime and value must have the same length", call. = FALSE)
  }
  if (!is.numeric(latitude) || !is.numeric(longitude) ||
      length(latitude) != 1L || length(longitude) != 1L) {
    stop("latitude and longitude must be single numbers", call. = FALSE)
  }

  result <- list(utc_offset = NA_real_, score = NA_real_, margin = NA_real_,
                 spread = NA_real_, n_windows = 0L, n_days = 0L, inconclusive = TRUE)

  ok <- !is.na(datetime) & is.finite(value)
  datetime <- datetime[ok]
  value <- value[ok]
  if (length(value) < 2L) return(result)

  secs <- as.numeric(lubridate::force_tz(datetime, "UTC"))
  day <- floor(secs / 86400)
  result$n_days <- length(unique(day))
  if (result$n_days < min_days) return(result)

  tau <- c(sap_flow = 0.75, air_temperature = 1.5, vpd = 1.5, dendrometer = 4)[[signal]]
  invert <- identical(signal, "dendrometer")
  window <- (day - min(day)) %/% window_days

  fits <- lapply(unique(window), function(w) {
    k <- window == w
    if (length(unique(day[k])) < min_days) return(NULL)
    estimate_window_offset(secs[k], value[k], day[k], latitude, longitude, tau, invert)
  })
  fits <- fits[!vapply(fits, is.null, logical(1))]
  if (length(fits) == 0L) return(result)

  offsets <- vapply(fits, function(f) f$offset, numeric(1))
  result$n_windows <- length(fits)
  result$utc_offset <- round(stats::median(offsets) * 4) / 4
  result$score <- stats::median(vapply(fits, function(f) f$score, numeric(1)))
  result$margin <- stats::median(vapply(fits, function(f) f$margin, numeric(1)))
  if (length(fits) >= 4L) result$spread <- stats::IQR(offsets)
  result$inconclusive <- result$score < 0.5 || result$margin < 0.05 ||
    (!is.na(result$spread) && result$spread > 1.5)
  result
}

#' Offset estimate for one window of data
#'
#' @param secs Face-value seconds (the logger clock read as UTC).
#' @param value Signal values.
#' @param day Whole-day index of each reading.
#' @param tau Time constant (hours) of the reference's first-order lag.
#' @param invert Reverse the reference (dendrometers shrink by day).
#' @return `list(offset, score, margin)`, or `NULL` when the window cannot be used.
#' @keywords internal
#' @noRd
estimate_window_offset <- function(secs, value, day, latitude, longitude, tau, invert) {
  # Remove each day's mean (trends, growth), then average by 15-minute slot
  value <- value - stats::ave(value, day)
  slot <- as.integer(floor((secs %% 86400) / 900)) + 1L
  obs <- rep(NA_real_, 96)
  by_slot <- tapply(value, slot, mean)
  obs[as.integer(names(by_slot))] <- as.numeric(by_slot)

  # Coarser data (30-minute pulses, hourly summaries) fill fewer 15-minute slots
  interval <- stats::median(diff(sort(unique(secs)))) / 60
  needed <- 0.7 * min(1, 15 / max(interval, 15)) * 96
  if (sum(!is.na(obs)) < needed) return(NULL)
  obs <- fill_circular(obs)
  if (stats::sd(obs) == 0) return(NULL)

  # Daylight at the site by UTC time of day, on the window's middle date
  mid <- as.Date(as.POSIXct(stats::median(secs), origin = "1970-01-01", tz = "UTC"))
  utc_grid <- as.POSIXct(format(mid), tz = "UTC") + (seq_len(96) - 1) * 900
  altitude <- suncalc::getSunlightPosition(date = utc_grid, lat = latitude,
                                           lon = longitude)$altitude
  reference <- first_order_lag(pmax(sin(altitude), 0), tau)
  if (invert) reference <- -reference
  if (stats::sd(reference) == 0) return(NULL)

  # Face slot j reads (j - s) slots earlier in UTC when the clock is s slots ahead
  shifts <- 0:95
  scores <- vapply(shifts, function(s) {
    stats::cor(obs, reference[(((seq_len(96) - 1 - s) %% 96) + 1)])
  }, numeric(1))
  best <- which.max(scores)
  far <- pmin(abs(shifts - shifts[best]), 96 - abs(shifts - shifts[best])) > 8
  margin <- scores[best] - max(scores[far], -1)

  # Offsets repeat every 24 h: take the one nearest the longitude-based guess
  centre <- longitude / 15
  offset <- ((shifts[best] / 4 - centre + 12) %% 24) - 12 + centre
  if (offset > 14) offset <- offset - 24
  if (offset < -12) offset <- offset + 24

  list(offset = offset, score = unname(scores[best]), margin = unname(margin))
}

#' First-order lag of a 24-hour cycle on a 15-minute grid (steady state)
#' @keywords internal
#' @noRd
first_order_lag <- function(x, tau_hours) {
  a <- exp(-0.25 / tau_hours)
  y <- numeric(length(x))
  prev <- x[length(x)]
  for (pass in 1:4) {
    for (k in seq_along(x)) {
      prev <- a * prev + (1 - a) * x[k]
      y[k] <- prev
    }
  }
  y
}

#' Fill NA slots of a circular profile by linear interpolation
#' @keywords internal
#' @noRd
fill_circular <- function(x) {
  n <- length(x)
  ext <- c(x, x, x)
  idx <- seq_along(ext)
  good <- !is.na(ext)
  filled <- stats::approx(idx[good], ext[good], xout = idx, rule = 2)$y
  filled[(n + 1):(2 * n)]
}

#' Subset raw heat pulse data to a time window
#'
#' Keeps the pulses whose logger time falls in `[from, to)`, together with all
#' of their raw temperature rows, so `measurements` and `diagnostics` stay
#' consistent. Used to run a quick calculation on a few days of a long record
#' and to trim data to whole days.
#'
#' @param x A `heat_pulse_data` object from [read_heat_pulse_data()].
#' @param from,to POSIXct, Date or character. `NULL` leaves that end open.
#'   Date and character values are read in the data's own time zone.
#'
#' @return A `heat_pulse_data` object with only the selected pulses. The
#'   pulse count in `metadata` is updated; `validation` and `gap_detection`
#'   still describe the original record.
#'
#' @examples
#' \dontrun{
#' two_days <- subset_heat_pulse_data(hp, "2024-11-02", "2024-11-04")
#' }
#'
#' @seealso [trim_to_days()]
#' @export
subset_heat_pulse_data <- function(x, from = NULL, to = NULL) {
  if (!inherits(x, "heat_pulse_data")) {
    stop("x must be a heat_pulse_data object", call. = FALSE)
  }
  diag <- x$diagnostics
  tz <- lubridate::tz(diag$datetime)
  if (is.na(tz) || !nzchar(tz)) tz <- "UTC"
  as_time <- function(v) if (inherits(v, "POSIXct")) v else as.POSIXct(v, tz = tz)

  keep <- rep(TRUE, nrow(diag))
  if (!is.null(from)) keep <- keep & diag$datetime >= as_time(from)
  if (!is.null(to)) keep <- keep & diag$datetime < as_time(to)
  out <- filter_heat_pulse_pulses(x, keep)
  out$metadata$subset <- list(from = from, to = to)
  out
}
