# Quality control: flagging suspect velocities and filling short gaps.
#
# Ported from legacy flag_vh_quality() and filter_and_interpolate_vh(), using
# the same Rcpp kernels, so the same rows are flagged and the same values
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
#' * **illogical** (`ERROR`, `illogical_value`): |Vh| above `hard_max`, or
#'   above the species limit in the wood properties
#'   (`quality_thresholds$max_velocity_cm_hr`). This check also applies to
#'   rows that only carry a `WARNING`, such as `extreme_velocity`.
#' * **outlier** (`SUSPECT`, `outlier`): more than `outlier_threshold`
#'   standard deviations from the mean of the surrounding
#'   `2 * outlier_window + 1` values.
#' * **rapid change** (`SUSPECT`, `rapid_change`): a change of more than
#'   `max_change` cm hr^-1^ from the previous value.
#' * **negative** (`SUSPECT`, `negative_velocity`), when `flag_negative`:
#'   reverse flow can be real, so these are marked for checking rather than
#'   removed.
#' * **cross-sensor** (`SUSPECT`, `cross_sensor`), when `cross_sensor`: far
#'   from the other sensors' values at the same time.
#'
#' Then, when `check_position`, each sensor's position is checked against its
#' daily flow signal (see [check_sensor_position()]). A sensor the probe and
#' wood settings place in heartwood that shows clear daily flow, or one placed
#' in sapwood that shows none, gives a warning: the sapwood depth, the bark
#' thickness at the probe or the probe spacer may be wrong.
#'
#' @param x A `sapflow` object with velocities.
#' @param hard_max Largest believable |Vh|, cm hr^-1^. Default from
#'   `quality_calculation.hard_max_vh_cm_hr`.
#' @param outlier_window Half-width of the moving window, in pulses. Default
#'   from `quality_calculation.rolling_window_size`.
#' @param outlier_threshold Standard deviations from the window mean that
#'   make an outlier. Default from `quality_calculation.rolling_outlier_threshold`.
#' @param max_change Largest believable change between consecutive pulses,
#'   cm hr^-1^. Default from `quality_calculation.max_change_cm_hr`.
#' @param flag_negative Flag negative velocities as `SUSPECT`.
#' @param cross_sensor Compare sensors at each time.
#' @param cross_sensor_threshold Standard deviations for the cross-sensor
#'   check. Default from `quality_calculation.cross_sensor_threshold`.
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
  species_max <- if (!is.null(x$tree$wood)) {
    x$tree$wood$quality_thresholds$max_velocity_cm_hr
  }

  v <- x$velocity
  vh <- v$vh_cm_hr
  ok <- v$quality_flag == "OK"
  order_time <- order(v$datetime, method = "radix")
  keys <- function(rows) v[rows, c("pulse_id", "method", "sensor_position")]
  flag <- function(x, rows, level, reason) {
    add_flags(x, keys(rows), level, reason, "flag_quality")
  }

  limit <- min(c(hard_max, species_max[is.finite(species_max)]))
  # Also escalates rows that only carry a warning, such as extreme_velocity.
  illogical <- v$quality_flag %in% c("OK", "WARNING") & is.finite(vh) & abs(vh) > limit
  x <- flag(x, illogical, "ERROR", "illogical_value")
  ok <- ok & !illogical

  groups <- split(order_time, paste(v$method[order_time], v$sensor_position[order_time],
                                    sep = "\r"))

  outlier <- rep(FALSE, nrow(v))
  for (rows in groups) {
    rows <- rows[ok[rows]]
    if (length(rows) < 2 * window + 1) next
    hits <- detect_outliers_rolling_mean_cpp(vh[rows], window, threshold)
    outlier[rows[hits]] <- TRUE
  }
  x <- flag(x, outlier, "SUSPECT", "outlier")
  ok <- ok & !outlier

  rapid <- rep(FALSE, nrow(v))
  for (rows in groups) {
    rows <- rows[ok[rows]]
    if (length(rows) < 2) next
    hits <- detect_rate_of_change_outliers_cpp(vh[rows], max_change)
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

#' Fill short gaps in velocity series
#'
#' Interpolates velocities that are missing or flagged as unreliable, within
#' each method and sensor, across gaps up to `max_gap_hours` long. Filled
#' values go in `vh_filled_cm_hr` (and so become the current `vh_cm_hr`),
#' flagged `WARNING` (`interpolated`); the original values stay in
#' `vh_raw_cm_hr`. Values in longer gaps are not filled and are flagged
#' `WARNING` (`gap_too_long`) in addition to their existing flag.
#'
#' Negative velocities flagged by [flag_quality()] are kept: reverse flow can
#' be real.
#'
#' @param x A `sapflow` object with velocities.
#' @param reasons Flag reasons whose values are replaced. Rows with no
#'   velocity (missing pulses, failed calculations) are always filled.
#' @param max_gap_hours Longest gap to fill, hours. Default from
#'   `gap_filling.max_gap_hours`.
#' @param method `"linear"` (straight line between the values either side) or
#'   `"moving_average"` (inverse-distance weighted mean of nearby values).
#'   Default from `gap_filling.method`.
#' @param dry_run When `TRUE`, report what would be filled without changing
#'   `x`.
#'
#' @return `x` with `vh_filled_cm_hr` added, or, for `dry_run = TRUE`, a
#'   tibble with one row per gap: method, sensor, start, end, length in pulses
#'   and hours, and whether it would be filled.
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
fill_gaps <- function(x, reasons = c("missing_pulse", "outlier", "rapid_change",
                                     "illogical_value"),
                      max_gap_hours = NULL, method = NULL, dry_run = FALSE) {
  if (dry_run) {
    check_sapflow(x)
  } else {
    x <- begin_step(x, "fill_gaps")
  }
  args <- list(reasons = reasons, max_gap_hours = max_gap_hours, method = method)
  max_gap_hours <- resolve_arg(max_gap_hours, x, "gap_filling.max_gap_hours")
  method <- resolve_arg(method, x, "gap_filling.method")
  if (!method %in% c("linear", "moving_average")) {
    stop("`method` must be \"linear\" or \"moving_average\".", call. = FALSE)
  }

  v <- x$velocity
  row_reasons <- strsplit(v$flag_reason, ";", fixed = TRUE)
  replace <- vapply(row_reasons, function(r) any(r %in% reasons), logical(1))
  vh <- v$vh_cm_hr
  vh[replace] <- NA_real_

  order_time <- order(v$datetime, method = "radix")
  groups <- split(order_time, paste(v$method[order_time], v$sensor_position[order_time],
                                    sep = "\r"))

  filled <- rep(NA_real_, nrow(v))
  too_long <- rep(FALSE, nrow(v))
  report <- list()
  for (rows in groups) {
    if (length(rows) < 2 || !anyNA(vh[rows])) next
    gaps <- identify_gaps_cpp(as.numeric(v$datetime[rows]), vh[rows], is.na(vh[rows]))
    if (length(gaps$start_idx) == 0) next

    report[[length(report) + 1]] <- tibble::tibble(
      method = v$method[rows[1]], sensor_position = v$sensor_position[rows[1]],
      start = v$datetime[rows[gaps$start_idx]], end = v$datetime[rows[gaps$end_idx]],
      n_pulses = gaps$n_missing, duration_hours = gaps$duration_hours,
      filled = gaps$duration_hours <= max_gap_hours
    )
    if (dry_run) next

    result <- interpolate_all_gaps_cpp(
      vh_values = vh[rows], datetimes = as.numeric(v$datetime[rows]),
      gap_starts = gaps$start_idx, gap_ends = gaps$end_idx,
      gap_durations = gaps$duration_hours, max_gap_hours = max_gap_hours,
      method = if (method == "linear") "linear" else "weighted", window_size = 5
    )
    done <- rows[result$interpolated_indices]
    filled[done] <- result$vh_values[result$interpolated_indices]
    too_long[rows[result$large_gap_indices]] <- TRUE
  }

  report <- dplyr::bind_rows(report)
  if (dry_run) return(report)

  v$vh_filled_cm_hr <- filled
  v <- refresh_vh_current(v)
  x$velocity <- v[intersect(velocity_schema()$column, names(v))]
  keys <- function(rows) v[rows, c("pulse_id", "method", "sensor_position")]
  x <- add_flags(x, keys(!is.na(filled)), "WARNING", "interpolated", "fill_gaps",
                 supersedes = TRUE)
  x <- add_flags(x, keys(too_long & is.na(filled)), "WARNING", "gap_too_long",
                 "fill_gaps")
  x$tree$filled_gaps <- report

  x <- record_step(x, "fill_gaps", args = args)
  validate_sapflow(x)
}
