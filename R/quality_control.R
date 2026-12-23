# Quality control: flagging suspect velocities and filling short gaps.
#
# Ported from legacy flag_vh_quality() and filter_and_interpolate_vh(), using
# the same rules, so the same rows are flagged and the same values
# interpolated. Differences by design: flags are OK/WARNING/SUSPECT/ERROR with
# a reason; nothing is overwritten (filled values go in vh_filled_cm_hr).

#' Flag suspect velocities
#'
#' Checks each method and sensor's velocity series for values that are
#' physically impossible or out of step with their neighbours, and flags them.
#' No values are changed: flagged rows can be filled with [fill_gaps()] or
#' left out by later steps.
#'
#' Checks, in order, on rows not already flagged:
#' * **illogical** (`ERROR`, `illogical_value`): a velocity larger than
#'   `hard_max` in either direction. This check also applies to rows that only carry a `WARNING`, such as
#'   `extreme_velocity`.
#' * **outlier** (`SUSPECT`, `outlier`): more than `outlier_threshold`
#'   standard deviations from the mean of the surrounding
#'   `2 * outlier_window + 1` values.
#' * **rapid change** (`SUSPECT`, `rapid_change`): a change of more than
#'   `max_change` cm/hr per reading from the last usable value. Where
#'   readings between the two are missing or already flagged, the change is
#'   spread over the readings it spans: across one missing reading, up to
#'   `2 * max_change` is allowed. A reading flagged here is not used for the
#'   next comparison, so the reading after a lone spike is compared with the
#'   one before the spike. When a flagged reading is followed by one within
#'   `max_change` of it, the series has stepped to a new level: that
#'   reading is kept and the comparisons carry on from it.
#' * **negative** (`SUSPECT`, `negative_velocity`), when `flag_negative`:
#'   reverse flow can be real, so these are marked for checking rather than
#'   removed.
#' * **cross-sensor** (`SUSPECT`, `cross_sensor`), when `cross_sensor`: more
#'   than `cross_sensor_threshold` standard deviations from the mean of all
#'   the readings (every sensor and method) at the same time. This needs at
#'   least three readings at a time, and at least 11 before any can be more
#'   than 3 standard deviations from their mean, so with one tree it finds
#'   little unless the threshold is lowered.
#'
#' Then, when `check_position`, each sensor's position is checked against its
#' daily flow signal (see [check_sensor_position()]). A sensor the probe and
#' tree settings place in heartwood that shows clear daily flow, or one placed
#' in sapwood that shows none, gives a warning: the sapwood depth, the bark
#' thickness at the probe or the probe spacer may be wrong.
#'
#' @param x A `sapflow` object with velocities.
#' @param hard_max Largest believable velocity in either direction, cm/hr.
#'   Default from the `quality_calculation.hard_max_vh_cm_hr` setting (200).
#' @param outlier_window Number of pulses either side of a reading that it is
#'   compared with. Default from the `quality_calculation.rolling_window_size`
#'   setting (5).
#' @param outlier_threshold How many standard deviations from the mean of
#'   those pulses make an outlier. Default from the
#'   `quality_calculation.rolling_outlier_threshold` setting (3).
#' @param max_change Largest believable change from one pulse to the next,
#'   cm/hr. Default from the `quality_calculation.max_change_cm_hr` setting
#'   (4).
#' @param flag_negative Whether to flag negative velocities as `SUSPECT`.
#' @param cross_sensor Whether to compare the readings taken at the same time.
#' @param cross_sensor_threshold How many standard deviations from their mean
#'   make a reading suspect. Default from the
#'   `quality_calculation.cross_sensor_threshold` setting (3).
#' @param check_position Run [check_sensor_position()] after flagging: compare
#'   each sensor's depth with the sapwood depth and with whether its trace
#'   shows a daily cycle, and warn when they disagree. The table is kept in
#'   `x$checks$sensor_position`.
#'
#' @return `x` with flags added.
#' @section Prerequisites: [calc_velocity()], or imported velocities.
#' @seealso [fill_gaps()], [check_sensor_position()]
#' @export
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:19 * 1800,
#'   pulse_id = 1:20, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = c(rep(2, 10), 40, rep(2, 9))
#' )
#' x <- flag_quality(sapflow(velocity = vh))
#' table(velocity(x)$flag_reason)
flag_quality <- function(x, hard_max = NULL, outlier_window = NULL,
                         outlier_threshold = NULL, max_change = NULL,
                         flag_negative = TRUE, cross_sensor = FALSE,
                         cross_sensor_threshold = NULL, check_position = TRUE) {
  x <- begin_step(x, "flag_quality")
  args <- list(hard_max = hard_max, outlier_window = outlier_window,
               outlier_threshold = outlier_threshold, max_change = max_change,
               flag_negative = flag_negative, cross_sensor = cross_sensor,
               cross_sensor_threshold = cross_sensor_threshold,
               check_position = check_position)

  hard_max <- resolve_arg(hard_max, x, "quality_calculation.hard_max_vh_cm_hr")
  window <- resolve_arg(outlier_window, x, "quality_calculation.rolling_window_size")
  threshold <- resolve_arg(outlier_threshold, x, "quality_calculation.rolling_outlier_threshold")
  max_change <- resolve_arg(max_change, x, "quality_calculation.max_change_cm_hr")
  cross_threshold <- resolve_arg(cross_sensor_threshold, x,
                                 "quality_calculation.cross_sensor_threshold")

  v <- x$velocity
  vh <- v$vh_cm_hr
  ok <- v$quality_flag == "OK"
  order_time <- order(v$datetime, method = "radix")
  keys <- function(rows) v[rows, c("pulse_id", "method", "sensor_position")]
  flag <- function(x, rows, level, reason) {
    add_flags(x, keys(rows), level, reason, "flag_quality")
  }

  # Also escalates rows that only carry a warning, such as extreme_velocity.
  illogical <- v$quality_flag %in% c("OK", "WARNING") & is.finite(vh) & abs(vh) > hard_max
  x <- flag(x, illogical, "ERROR", "illogical_value")
  ok <- ok & !illogical

  groups <- split(order_time, paste(v$method[order_time], v$sensor_position[order_time],
                                    sep = "\r"))

  outlier <- rep(FALSE, nrow(v))
  for (rows in groups) {
    rows <- rows[ok[rows]]
    if (length(rows) < 2 * window + 1) next
    hits <- rolling_outliers(vh[rows], window, threshold)
    outlier[rows[hits]] <- TRUE
  }
  x <- flag(x, outlier, "SUSPECT", "outlier")
  ok <- ok & !outlier

  # The change from the last usable value, per reading interval: a gap of
  # missing or flagged readings spreads the change over the readings it
  # spans, as filling the gap would.
  rapid <- rep(FALSE, nrow(v))
  for (rows in groups) {
    interval <- typical_interval(as.numeric(v$datetime[rows]))
    rows <- rows[ok[rows] & !is.na(vh[rows])]
    if (length(rows) < 2) next
    hits <- rapid_change_hits(vh[rows], as.numeric(v$datetime[rows]), interval,
                              max_change)
    rapid[rows[hits]] <- TRUE
  }
  x <- flag(x, rapid, "SUSPECT", "rapid_change")
  ok <- ok & !rapid

  if (flag_negative) {
    negative <- ok & !is.na(vh) & vh < 0
    x <- flag(x, negative, "SUSPECT", "negative_velocity")
    ok <- ok & !negative
  }

  if (cross_sensor) {
    odd <- cross_sensor_outliers(v$datetime, vh, ok, cross_threshold)
    x <- flag(x, odd, "SUSPECT", "cross_sensor")
  }

  if (isTRUE(check_position)) {
    position <- check_sensor_position(x)
    x$checks <- list(sensor_position = position)
    warn_sensor_position(position)
  }

  x <- record_step(x, "flag_quality", args = args)
  validate_sapflow(x)
}

#' Readings that change too fast from the last accepted reading
#'
#' Walks the series in time order and compares each reading with the last
#' reading accepted, allowing `max_change` for each reading interval between
#' them. A reading that fails is flagged and left out of later comparisons,
#' so the reading after a lone spike is compared with the reading before the
#' spike, not with the spike. A reading that fails but is within
#' `max_change` of the flagged reading just before it starts a new level:
#' the series has stepped, so it is accepted and the comparisons carry on
#' from it, and one real step flags only the reading where it happened.
#'
#' @param vh Velocities, in time order, none missing.
#' @param t Times of `vh`, seconds.
#' @param interval The usual time between readings, seconds; when not
#'   finite, every pair of readings counts as one interval apart.
#' @param max_change Largest change allowed per reading interval.
#' @return Integer positions in `vh` of the readings flagged.
#' @keywords internal
#' @noRd
rapid_change_hits <- function(vh, t, interval, max_change) {
  n <- length(vh)
  hit <- logical(n)
  if (n < 2L) return(integer(0))
  spans <- function(a, b) {
    if (is.finite(interval)) max(1, round((t[b] - t[a]) / interval)) else 1
  }
  last <- 1L
  for (j in 2:n) {
    if (abs(vh[j] - vh[last]) <= max_change * spans(last, j)) {
      last <- j
    } else if (hit[j - 1L] &&
               abs(vh[j] - vh[j - 1L]) <= max_change * spans(j - 1L, j)) {
      last <- j
    } else {
      hit[j] <- TRUE
    }
  }
  which(hit)
}

#' Readings far from the mean of their neighbours
#'
#' For each reading with `window` readings either side, takes the mean and
#' standard deviation of those `2 * window + 1` readings (itself included,
#' missing ones left out) and flags it when it is more than `threshold`
#' standard deviations from the mean. The window is summed one offset at a
#' time across the whole series, in the order the 0.9.3 C++ kernel summed
#' each window, so the arithmetic and the flags are the same.
#'
#' @param v Numeric vector, in time order.
#' @param window Readings either side (truncated to a whole number).
#' @param threshold Standard deviations.
#' @return Integer positions in `v` of the readings flagged.
#' @keywords internal
#' @noRd
rolling_outliers <- function(v, window = 5L, threshold = 3) {
  window <- as.integer(window)
  n <- length(v)
  if (n < 2L * window + 1L) return(integer(0))
  i <- (window + 1L):(n - window)
  s <- ss <- numeric(length(i))
  cnt <- integer(length(i))
  for (o in -window:window) {
    w <- v[i + o]
    present <- !is.na(w)
    w[!present] <- 0
    s <- s + w
    ss <- ss + w * w
    cnt <- cnt + present
  }
  centre <- s / cnt
  # A window of identical values can come out a hair below zero.
  sd <- sqrt(pmax((ss - s * s / cnt) / (cnt - 1L), 0))
  hit <- !is.na(v[i]) & cnt >= 2L & sd > 0 & abs(v[i] - centre) / sd > threshold
  i[which(hit)]
}

#' Rows far from the other sensors at the same time
#'
#' @param datetime POSIXct vector.
#' @param vh Velocities.
#' @param eligible Logical vector of rows to check.
#' @param threshold Standard deviations.
#' @return Logical vector.
#' @keywords internal
#' @noRd
cross_sensor_outliers <- function(datetime, vh, eligible, threshold) {
  use <- eligible & !is.na(vh)
  result <- rep(FALSE, length(vh))
  by_time <- split(which(use), as.numeric(datetime[use]))
  for (rows in by_time) {
    if (length(rows) < 3) next
    centre <- mean(vh[rows])
    spread <- stats::sd(vh[rows])
    if (is.finite(spread) && spread > 0) {
      result[rows[abs(vh[rows] - centre) / spread > threshold]] <- TRUE
    }
  }
  result
}

#' Fill single missing or unreliable readings
#'
#' Replaces a missing or flagged velocity with a straight line between the
#' readings either side of it, within each method and sensor, when both of
#' those readings are flagged `OK`. Only one reading is filled at a time by
#' default (`max_gap_readings`): the rule counts readings, not hours, so it
#' works the same whether readings are 10 minutes or 2 hours apart.
#'
#' Filled values go in `vh_filled_cm_hr` (and so become the current
#' `vh_cm_hr`), flagged `WARNING` (`interpolated`); the original values stay
#' in `vh_raw_cm_hr`. Readings that are chosen but not filled keep their
#' existing flag, with `gap_too_long` added when more readings are missing in
#' a row than `max_gap_readings`, or `flagged_neighbour` when a reading either
#' side is not `OK`. A gap at the start or end of a series has a reading on
#' one side only, so it stays empty.
#'
#' Readings are counted by time, not by rows: a timestamp missing from the
#' table counts as a missing reading, and a stray extra pulse a few seconds
#' after another does not count as one. The number of readings in a gap is
#' the time between the readings either side divided by the usual reading
#' interval (the median), less one, rounded so that a logger clock a few
#' seconds out does not change the count.
#'
#' Negative velocities flagged by [flag_quality()] are kept unless
#' `"negative_velocity"` is one of the `reasons`: reverse flow can be real.
#'
#' @param x A `sapflow` object with velocities.
#' @param reasons What to replace: flag reasons from [flag_quality()]
#'   (`"outlier"`, `"rapid_change"`, `"illogical_value"`,
#'   `"negative_velocity"`, `"cross_sensor"`), and `"missing_value"` for rows
#'   with no velocity (missing pulses, failed calculations, empty logger
#'   values). `"missing_pulse"` is read as `"missing_value"`.
#' @param max_gap_readings Most readings in a row to fill. Default from
#'   `gap_filling.max_gap_readings` (1).
#' @param dry_run When `TRUE`, report what would be filled without changing
#'   `x`.
#'
#' @return `x` with `vh_filled_cm_hr` added, or, for `dry_run = TRUE`, a
#'   tibble with one row per gap that holds a chosen reading: method, sensor,
#'   start, end, rows in the gap (`n_rows`), readings missing (`n_readings`,
#'   counted by time), whether it would be filled, and the `outcome`:
#'   `"filled"`, `"too_long"`, `"flagged_neighbour"` or `"series_end"`. The same table is kept in
#'   `x$tree$filled_gaps`.
#' @section Prerequisites: [flag_quality()] is usually run first.
#' @seealso [flag_quality()]
#' @export
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:19 * 1800,
#'   pulse_id = 1:20, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = c(rep(2, 10), 40, rep(2, 9))
#' )
#' x <- flag_quality(sapflow(velocity = vh))
#' fill_gaps(x, dry_run = TRUE)
#' velocity(fill_gaps(x))$vh_cm_hr[11]
fill_gaps <- function(x, reasons = c("missing_value", "outlier", "rapid_change",
                                     "illogical_value"),
                      max_gap_readings = NULL, dry_run = FALSE) {
  if (dry_run) {
    check_sapflow(x)
  } else {
    x <- begin_step(x, "fill_gaps")
  }
  args <- list(reasons = reasons, max_gap_readings = max_gap_readings)
  # Analyses saved before this setting existed use the package default.
  max_gap_readings <- max_gap_readings %||%
    config_value(x, "gap_filling.max_gap_readings",
                 default = get_analysis_param("gap_filling.max_gap_readings"))
  if (!is.numeric(max_gap_readings) || length(max_gap_readings) != 1 ||
      is.na(max_gap_readings) || max_gap_readings < 1) {
    stop("`max_gap_readings` must be a number, 1 or more.", call. = FALSE)
  }
  reasons <- as.character(reasons)
  fill_missing <- any(c("missing_value", "missing_pulse") %in% reasons)

  v <- x$velocity
  row_reasons <- strsplit(v$flag_reason, ";", fixed = TRUE)
  replace <- vapply(row_reasons, function(r) any(r %in% reasons), logical(1))
  empty <- is.na(v$vh_cm_hr)
  vh <- v$vh_cm_hr
  vh[replace] <- NA_real_
  # Rows to be given a value: flagged rows chosen, and empty rows if chosen.
  target <- replace | (empty & fill_missing)
  anchor_ok <- v$quality_flag == "OK"

  order_time <- order(v$datetime, method = "radix")
  groups <- split(order_time, paste(v$method[order_time], v$sensor_position[order_time],
                                    sep = "\r"))

  filled <- rep(NA_real_, nrow(v))
  unfilled <- rep(NA_character_, nrow(v))
  report <- list()
  for (rows in groups) {
    if (!any(target[rows])) next
    runs <- fill_gap_runs(as.numeric(v$datetime[rows]), vh[rows], anchor_ok[rows],
                          max_gap_readings)
    if (nrow(runs$gaps) == 0) next
    value <- runs$value
    value[!target[rows]] <- NA_real_

    gaps <- runs$gaps
    in_gap <- lapply(seq_len(nrow(gaps)), function(g) seq(gaps$start[g], gaps$end[g]))
    chosen <- vapply(in_gap, function(i) any(target[rows[i]]), logical(1))
    for (g in which(gaps$outcome %in% c("too_long", "flagged_neighbour"))) {
      i <- rows[in_gap[[g]]]
      unfilled[i[target[i]]] <- gaps$outcome[g]
    }
    report[[length(report) + 1]] <- tibble::tibble(
      method = v$method[rows[1]], sensor_position = v$sensor_position[rows[1]],
      start = v$datetime[rows[gaps$start]], end = v$datetime[rows[gaps$end]],
      n_rows = gaps$end - gaps$start + 1L, n_readings = gaps$n_readings,
      filled = gaps$outcome == "filled",
      outcome = gaps$outcome
    )[chosen, ]

    filled[rows] <- value
  }

  report <- dplyr::bind_rows(report)
  if (nrow(report) == 0) {
    report <- tibble::tibble(
      method = character(), sensor_position = character(),
      start = v$datetime[0], end = v$datetime[0], n_rows = integer(),
      n_readings = numeric(),
      filled = logical(), outcome = character()
    )
  }
  if (dry_run) return(report)

  v$vh_filled_cm_hr <- filled
  v <- refresh_vh_current(v)
  x$velocity <- v[intersect(velocity_schema()$column, names(v))]
  keys <- function(rows) v[rows, c("pulse_id", "method", "sensor_position")]
  x <- add_flags(x, keys(!is.na(filled)), "WARNING", "interpolated", "fill_gaps",
                 supersedes = TRUE)
  for (why in c("too_long", "flagged_neighbour")) {
    reason <- if (why == "too_long") "gap_too_long" else why
    x <- add_flags(x, keys(unfilled %in% why), "WARNING", reason, "fill_gaps")
  }
  x$tree$filled_gaps <- report

  x <- record_step(x, "fill_gaps", args = args)
  validate_sapflow(x)
}

#' The usual time between readings
#'
#' @param t Times, seconds, in order.
#' @return The median of the positive differences, or `NA` when there are
#'   none.
#' @noRd
typical_interval <- function(t) {
  steps <- diff(t)
  steps <- steps[is.finite(steps) & steps > 0]
  if (length(steps) > 0) stats::median(steps) else NA_real_
}

#' Find and fill gaps in one time-ordered series
#'
#' @param t Times, seconds, in order.
#' @param vh Velocities, `NA` where a reading is missing or to be replaced.
#' @param anchor_ok Whether each reading is flagged `OK`.
#' @param max_readings Most readings in a row to fill.
#' @return A list: `value`, the filled values (`NA` elsewhere), and `gaps`, a
#'   data frame with each gap's first and last row, `n_readings` and
#'   `outcome`.
#' @noRd
fill_gap_runs <- function(t, vh, anchor_ok, max_readings) {
  n <- length(vh)
  value <- rep(NA_real_, n)
  runs <- rle(is.na(vh))
  ends <- cumsum(runs$lengths)[runs$values]
  starts <- ends - runs$lengths[runs$values] + 1L
  if (length(starts) == 0) {
    return(list(value = value, gaps = data.frame(
      start = integer(), end = integer(), n_readings = numeric(), outcome = character()
    )))
  }

  interval <- typical_interval(t)
  before <- starts - 1L
  after <- ends + 1L
  inside <- before >= 1L & after <= n
  n_readings <- as.numeric(ends - starts + 1L)
  if (is.finite(interval)) {
    span <- t[after[inside]] - t[before[inside]]
    n_readings[inside] <- pmax(1, round(span / interval) - 1)
  }
  neighbours_ok <- rep(FALSE, length(starts))
  neighbours_ok[inside] <- anchor_ok[before[inside]] & anchor_ok[after[inside]]

  outcome <- ifelse(n_readings > max_readings, "too_long",
                    ifelse(!inside, "series_end",
                           ifelse(!neighbours_ok, "flagged_neighbour", "filled")))
  for (g in which(outcome == "filled")) {
    i <- seq(starts[g], ends[g])
    b <- before[g]
    a <- after[g]
    w <- if (t[a] > t[b]) (t[i] - t[b]) / (t[a] - t[b]) else 0.5
    value[i] <- vh[b] + (vh[a] - vh[b]) * w
  }
  list(value = value, gaps = data.frame(start = starts, end = ends,
                                        n_readings = n_readings, outcome = outcome))
}
