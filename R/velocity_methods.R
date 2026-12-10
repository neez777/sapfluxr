# Heat pulse velocity: the first pipeline step.
#
# The maths is the legacy kernel (calc_vh_single_pulse() and the Rcpp
# functions it calls), unchanged, so results match legacy-0.9.3. What is new
# is the wrapper: it reads its settings from the sapflow object, writes the
# velocity schema, flags with OK/WARNING/SUSPECT/ERROR, gives missing pulses
# their own rows, and records itself for write_script().

#' Velocity methods this release can calculate
#'
#' @return Character vector.
#' @keywords internal
#' @noRd
velocity_methods <- function() {
  c("HRM", "MHR", "Tmax_Coh", "Tmax_Klu")
}

#' Calculate heat pulse velocity
#'
#' Calculates heat velocity (cm hr^-1^) for every pulse with one or more
#' methods, from the raw temperature traces in a `sapflow` object. The
#' results start the velocity table: `vh_raw_cm_hr` holds the uncorrected
#' velocity and is never changed by later steps.
#'
#' Methods:
#' * `"HRM"`, heat ratio method (Burgess et al. 2001): accurate at low,
#'   zero and reverse flow.
#' * `"MHR"`, maximum heat ratio (Lopez-Bernal et al. 2010): ratio of the
#'   peak temperature rises.
#' * `"Tmax_Coh"`, time to maximum temperature (Cohen et al. 1981), for
#'   faster flow.
#' * `"Tmax_Klu"`, Tmax with the finite pulse duration (Kluitenberg & Ham
#'   2004).
#'
#' The Tmax methods have no solution when the time to peak is longer than
#' \eqn{x^2 / 4k}, which happens at slow flow, so those pulses are flagged
#' `ERROR` (`calc_failed`).
#'
#' **Savitzky-Golay smoothing.** With `smoothing = "sg"`, the post-pulse
#' temperature rises are smoothed with a local polynomial (Savitzky & Golay
#' 1964) and the time to peak is located between samples. The unsmoothed
#' methods are still calculated; smoothed variants `MHR_SG`, `Tmax_Coh_SG`
#' and `Tmax_Klu_SG` are added for each of MHR and the Tmax methods requested.
#' HRM is not smoothed (it already averages over a 40 s window). The smoothed
#' methods are ordinary methods downstream: like MHR and Tmax they are brought
#' onto the HRM scale by [calibrate_methods()].
#'
#' For raw traces the time to peak of the downstream and upstream needles is
#' also recorded for every pulse and sensor (`tm_down_sec`, `tm_up_sec`, s
#' after the pulse, between samples), for `correct_spacing(math =
#' "tmax_geometry")` and `estimate_from_tmax()`.
#'
#' Pulses missing from the record are added as rows with no velocity and the
#' flag `ERROR` (`missing_pulse`), so gaps show in plots and can be filled by
#' [fill_gaps()]. Pulses recovered from a time gap, which have no logger
#' pulse number, get negative `pulse_id`s.
#'
#' For velocities imported from a logger, `calc_velocity()` instead
#' recalculates HRM and MHR from the stored temperature ratio, for example
#' with a measured thermal diffusivity `k`. The imported values are kept so
#' undoing this step restores them.
#'
#' Calculating from raw traces reports its progress through the progressr
#' package. Nothing is shown unless you ask for it, for example by wrapping
#' the call in `progressr::with_progress()`.
#'
#' @param x A `sapflow` object.
#' @param methods Methods to calculate (see Details).
#' @param baseline Pre-pulse baseline: `"mean_30s"` (mean of the 30 s before
#'   the pulse), `"mean_3s"` (last 3 s) or `"slope_intercept"` (linear trend
#'   projected to the pulse). Default from the `baseline.method` setting.
#' @param hrm_averaging How the HRM ratio is formed over the window:
#'   `"ratio_of_means"` (mean downstream rise over mean upstream rise, the ICT
#'   International / Sap Flow Tool convention) or `"mean_of_ratios"` (the
#'   ratio at each sample, averaged; Burgess et al. 2001). Default from the
#'   `hrm.averaging` setting (`"ratio_of_means"`). Raw traces only.
#' @param hrm_timing Where the HRM window (`hrm.start_seconds` to
#'   `hrm.end_seconds`, 60 to 100 s) is counted from: `"pulse_end"`, the end of
#'   the heat pulse (ICT International / Sap Flow Tool), so it starts the
#'   probe's `heat_pulse_duration` later; or `"pulse_start"`, the start of the
#'   pulse. Default from the `hrm.timing` setting (`"pulse_end"`). Raw traces
#'   only.
#' @param smoothing `"none"` or `"sg"` (Savitzky-Golay). Default from
#'   `smoothing.method`. Raw traces only.
#' @param sg_window Smoothing window, s; converted to an odd number of samples
#'   at the logger's sampling interval. Default from `smoothing.sg_window_s`.
#' @param sg_order Polynomial order of the smoothing. Default from
#'   `smoothing.sg_order`.
#' @param k Thermal diffusivity of the sapwood, cm^2^ s^-1^. Default from the
#'   wood properties (the measured value when available). Imported velocities
#'   need `k` or the wood properties.
#' @param probe_spacing Distance between heater and temperature needles, cm.
#'   Default from the probe configuration; for imported velocities, the
#'   spacing the logger used.
#' @param fill_missing Add rows for pulses missing from the record.
#'
#' @return `x` with its velocity table created (or recalculated).
#' @section Prerequisites: raw temperature traces, or imported velocities with
#'   a temperature ratio.
#' @references
#' Burgess S.S.O., Adams M.A., Turner N.C., Beverly C.R., Ong C.K., Khan A.A.H.
#'   & Bleby T.M. (2001) An improved heat pulse method to measure low and
#'   reverse rates of sap flow in woody plants. *Tree Physiology* 21, 589-598.
#'   \doi{10.1093/treephys/21.9.589}
#'
#' Cohen Y., Fuchs M. & Green G.C. (1981) Improvement of the heat pulse method
#'   for determining sap flow in trees. *Plant, Cell & Environment* 4, 391-397.
#'   \doi{10.1111/j.1365-3040.1981.tb02117.x}
#'
#' Kluitenberg G.J. & Ham J.M. (2004) Improved theory for calculating sap flow
#'   with the heat pulse method. *Agricultural and Forest Meteorology* 126,
#'   169-173. \doi{10.1016/j.agrformet.2004.05.008}
#'
#' Lopez-Bernal A., Alcantara E., Testi L. & Villalobos F.J. (2010) Spatial sap
#'   flow and xylem anatomical characteristics in olive trees under different
#'   irrigation regimes. *Tree Physiology* 30, 1536-1544.
#'   \doi{10.1093/treephys/tpq095}
#'
#' Marshall D.C. (1958) Measurement of sap flow in conifers by heat transport.
#'   *Plant Physiology* 33, 385-396. \doi{10.1104/pp.33.6.385}
#'
#' Savitzky A. & Golay M.J.E. (1964) Smoothing and differentiation of data by
#'   simplified least squares procedures. *Analytical Chemistry* 36, 1627-1639.
#'   \doi{10.1021/ac60214a047}
#'
#' @seealso [sapflow()], [flag_quality()]
#' @export
#'
#' @examples
#' # Velocities imported from a logger, recalculated with a measured k
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:1 * 1800,
#'   pulse_id = 1:2, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = c(4.5, 5.4), temp_ratio = c(1.35, 1.43)
#' )
#' x <- sapflow(velocity = vh, probe = "symmetrical")
#' x <- calc_velocity(x, k = 0.0027)
#' velocity(x)$vh_cm_hr
calc_velocity <- function(x, methods = c("HRM", "MHR"), baseline = NULL,
                          hrm_averaging = NULL, hrm_timing = NULL,
                          smoothing = NULL, sg_window = NULL, sg_order = NULL,
                          k = NULL, probe_spacing = NULL, fill_missing = TRUE) {
  x <- begin_step(x, "calc_velocity")
  args <- list(methods = methods, baseline = baseline,
               hrm_averaging = hrm_averaging, hrm_timing = hrm_timing,
               smoothing = smoothing,
               sg_window = sg_window, sg_order = sg_order, k = k,
               probe_spacing = probe_spacing, fill_missing = fill_missing)

  if (identical(x$capabilities$input_type, "velocity")) {
    x <- recalc_velocity_from_ratio(x, k = k, probe_spacing = probe_spacing)
  } else {
    hrm_averaging <- resolve_arg(hrm_averaging, x, "hrm.averaging")
    if (!is.character(hrm_averaging) || length(hrm_averaging) != 1L ||
        !hrm_averaging %in% c("ratio_of_means", "mean_of_ratios")) {
      stop("`hrm_averaging` must be \"ratio_of_means\" or \"mean_of_ratios\".",
           call. = FALSE)
    }
    hrm_timing <- resolve_arg(hrm_timing, x, "hrm.timing")
    if (!is.character(hrm_timing) || length(hrm_timing) != 1L ||
        !hrm_timing %in% c("pulse_end", "pulse_start")) {
      stop("`hrm_timing` must be \"pulse_end\" or \"pulse_start\".", call. = FALSE)
    }
    smoothing <- resolve_arg(smoothing, x, "smoothing.method")
    if (!smoothing %in% c("none", "sg")) {
      stop("`smoothing` must be \"none\" or \"sg\".", call. = FALSE)
    }
    sg <- if (smoothing == "sg") {
      list(window_s = resolve_arg(sg_window, x, "smoothing.sg_window_s"),
           order = resolve_arg(sg_order, x, "smoothing.sg_order"))
    }
    x <- calc_velocity_from_pulses(x, methods = methods, baseline = baseline,
                                   k = k, probe_spacing = probe_spacing,
                                   fill_missing = fill_missing, sg = sg,
                                   hrm_averaging = hrm_averaging,
                                   hrm_timing = hrm_timing)
  }

  x <- record_step(x, "calc_velocity", args = args)
  validate_sapflow(x)
}

#' Velocity calculation settings for a sapflow object
#'
#' @param x A `sapflow` object.
#' @param k,probe_spacing Overrides, or `NULL`.
#' @return List with `k` (cm^2^ s^-1^), `probe_spacing` (cm) and
#'   `heat_pulse_duration` (s).
#' @keywords internal
#' @noRd
velocity_parameters <- function(x, k = NULL, probe_spacing = NULL) {
  wood <- x$tree$wood
  probe <- x$tree$probe

  if (is.null(k) && !is.null(wood)) {
    k <- wood$derived_properties$thermal_diffusivity_actual_cm2_s %||%
      wood$wood_constants$thermal_diffusivity_default_cm2_s
  }
  if (is.null(k)) {
    stop("Thermal diffusivity is unknown: supply `wood` to sapflow() or ",
         "give `k` (cm^2/s).", call. = FALSE)
  }
  if (is.null(probe_spacing) && !is.null(probe)) {
    probe_spacing <- probe$required_parameters$x
  }
  if (is.null(probe_spacing)) {
    stop("Probe spacing is unknown: supply `probe` to sapflow() or give ",
         "`probe_spacing` (cm).", call. = FALSE)
  }
  if (!is.numeric(k) || length(k) != 1 || !is.finite(k) || k <= 0) {
    stop("`k` must be a single positive number (cm^2/s).", call. = FALSE)
  }
  if (!is.numeric(probe_spacing) || length(probe_spacing) != 1 ||
      !is.finite(probe_spacing) || probe_spacing <= 0) {
    stop("`probe_spacing` must be a single positive number (cm).", call. = FALSE)
  }

  list(k = k, probe_spacing = probe_spacing,
       heat_pulse_duration = (if (!is.null(probe)) probe$heat_pulse_duration) %||%
         x$tree$device$heat_pulse_duration %||% 2)
}

#' Shift of the HRM window from the start of the heat pulse
#'
#' @param x A `sapflow` object.
#' @return Seconds: the heat pulse duration when the window is counted from
#'   the end of the pulse, otherwise 0.
#' @keywords internal
#' @noRd
hrm_window_offset <- function(x) {
  vp <- x$tree$velocity_parameters
  timing <- vp$hrm_timing %||% config_value(x, "hrm.timing", default = "pulse_end")
  if (!identical(timing, "pulse_end")) return(0)
  heat_pulse_duration_s(x)
}

#' Heat pulse duration of an analysis
#'
#' The duration `calc_velocity()` used, else the probe's, else the one the
#' logger file recorded, else 2 s, as in `velocity_parameters()`.
#'
#' @param x A `sapflow` object.
#' @return Duration in seconds.
#' @keywords internal
#' @noRd
heat_pulse_duration_s <- function(x) {
  x$tree$velocity_parameters$heat_pulse_duration %||%
    x$tree$probe$heat_pulse_duration %||%
    x$tree$device$heat_pulse_duration %||% 2
}

#' Calculate velocities from raw temperature traces
#'
#' @inheritParams calc_velocity
#' @return `x` with a new velocity table and flags.
#' @keywords internal
#' @noRd
calc_velocity_from_pulses <- function(x, methods, baseline, k, probe_spacing,
                                      fill_missing, sg = NULL,
                                      hrm_averaging = "ratio_of_means",
                                      hrm_timing = "pulse_end") {
  bad <- setdiff(methods, velocity_methods())
  if (length(bad) > 0 || length(methods) == 0) {
    stop("Unknown or unsupported method(s): ", paste(bad, collapse = ", "),
         ". Choose from: ", paste(velocity_methods(), collapse = ", "), ".",
         call. = FALSE)
  }
  methods <- velocity_methods()[velocity_methods() %in% methods]
  baseline <- resolve_arg(baseline, x, "baseline.method")
  baselines <- c("mean_30s", "mean_3s", "slope_intercept")
  if (!baseline %in% baselines) {
    stop("`baseline` must be one of: ", paste(baselines, collapse = ", "), ".",
         call. = FALSE)
  }

  vp <- velocity_parameters(x, k, probe_spacing)
  params <- list(
    diffusivity = vp$k, probe_spacing = vp$probe_spacing,
    tp_1 = vp$heat_pulse_duration, L = 0.5, H = 0.8,
    HRM_start = config_value(x, "hrm.start_seconds"),
    HRM_end = config_value(x, "hrm.end_seconds"),
    HRM_averaging = hrm_averaging, HRM_timing = hrm_timing,
    pre_pulse = config_value(x, "pulse.pre_pulse_seconds")
  )

  measurements <- x$pulses$measurements
  by_pulse <- split(measurements, measurements$pulse_id)
  pulse_ids <- as.integer(names(by_pulse))

  # Progress through progressr: silent unless the caller turns it on, for
  # example with progressr::with_progress() (the app shows it as a bar).
  n_pulses <- length(by_pulse)
  tick <- pulse_ticker(n_pulses)

  failed <- integer()
  rows <- lapply(seq_along(by_pulse), function(i) {
    tick(i, "Calculating velocities")
    tryCatch(
      calc_vh_single_pulse(by_pulse[[i]], pulse_ids[i], params, methods,
                           baseline_method = baseline),
      error = function(e) {
        failed <<- c(failed, pulse_ids[i])
        NULL
      }
    )
  })
  calculated <- dplyr::bind_rows(rows)

  velocity <- tibble::tibble(
    datetime = calculated$datetime,
    pulse_id = as.integer(calculated$pulse_id),
    method = calculated$method,
    sensor_position = calculated$sensor_position,
    vh_raw_cm_hr = calculated$Vh_cm_hr_raw,
    temp_ratio = calculated$temp_ratio,
    prepulse_temp_c = calculated$prepulse_temp_c,
    hrm_window_start_sec = calculated$hrm_window_start_sec,
    hrm_window_end_sec = calculated$hrm_window_end_sec,
    mhr_upstream_peak_sec = calculated$mhr_upstream_peak_sec,
    mhr_downstream_peak_sec = calculated$mhr_downstream_peak_sec,
    tmax_peak_time_sec = calculated$tmax_peak_time_sec,
    baseline_method = baseline,
    smoothing = "none"
  )

  # Per-needle times to peak for every pulse, and the smoothed methods.
  methods_sg <- if (is.null(sg)) character() else
    paste0(intersect(methods, c("MHR", "Tmax_Coh", "Tmax_Klu")), "_SG")
  ok <- !pulse_ids %in% failed
  extras <- dplyr::bind_rows(lapply(which(ok), function(i) {
    tick(n_pulses + i, "Finding times to peak")
    tryCatch(pulse_extras(by_pulse[[i]], pulse_ids[i], params, baseline,
                          methods_sg, sg),
             error = function(e) NULL)
  }))
  if (nrow(extras) > 0) {
    tm <- extras[is.na(extras$method), , drop = FALSE]
    tm_key <- paste(tm$pulse_id, tm$sensor_position)
    at <- match(paste(velocity$pulse_id, velocity$sensor_position), tm_key)
    velocity$tm_down_sec <- tm$tm_down_sec[at]
    velocity$tm_up_sec <- tm$tm_up_sec[at]

    smoothed <- extras[!is.na(extras$method), , drop = FALSE]
    if (nrow(smoothed) > 0) {
      same <- match(paste(smoothed$pulse_id, smoothed$sensor_position),
                    paste(velocity$pulse_id, velocity$sensor_position))
      velocity <- dplyr::bind_rows(velocity, tibble::tibble(
        datetime = velocity$datetime[same],
        pulse_id = as.integer(smoothed$pulse_id),
        method = smoothed$method,
        sensor_position = smoothed$sensor_position,
        vh_raw_cm_hr = smoothed$vh,
        temp_ratio = smoothed$temp_ratio,
        prepulse_temp_c = velocity$prepulse_temp_c[same],
        mhr_upstream_peak_sec = smoothed$mhr_upstream_peak_sec,
        mhr_downstream_peak_sec = smoothed$mhr_downstream_peak_sec,
        tmax_peak_time_sec = smoothed$tmax_peak_time_sec,
        tm_down_sec = smoothed$tm_down_sec,
        tm_up_sec = smoothed$tm_up_sec
      ))
    }
  }
  tick(2L * n_pulses, "Finding times to peak")
  methods <- c(methods, methods_sg)

  failed_start <- vapply(by_pulse[as.character(failed)],
                         function(p) as.numeric(p$datetime[1]), numeric(1))
  missing <- list(
    failed = pulse_time_table(failed, failed_start),
    logged = logged_missing_pulses(x$pulses$diagnostics),
    gaps = NULL
  )
  gap_report <- NULL
  if (fill_missing) {
    known <- c(velocity$datetime, missing$logged$datetime, missing$failed$datetime)
    gaps <- find_pulse_gaps(known, config_value(x, "quality_calculation.max_gap_to_fill_hours"))
    gap_report <- gaps$report
    missing$gaps <- gaps$missing
  }
  placeholder <- dplyr::bind_rows(missing)
  velocity <- dplyr::bind_rows(velocity, placeholder_rows(placeholder, methods))
  velocity$baseline_method <- baseline
  velocity$smoothing <- ifelse(grepl("_SG$", velocity$method), "sg", "none")
  velocity <- velocity[order(velocity$datetime, velocity$pulse_id), , drop = FALSE]
  attr(velocity$datetime, "tzone") <- x$tree$site$tz

  x$velocity <- refresh_vh_current(velocity)
  x$flags <- empty_flags()
  x <- refresh_flags(x)
  x <- set_vh_raw_signature(x)
  x$capabilities$methods <- methods
  x$tree$velocity_parameters <- c(vp, list(baseline = baseline, sg = sg,
                                           hrm_averaging = hrm_averaging,
                                           hrm_timing = hrm_timing))
  x$tree$pulse_gaps <- gap_report

  x <- flag_velocity_calculation(x, missing_keys = placeholder)
  if (length(failed) > 0) {
    warning(length(failed), " pulse(s) could not be processed and are flagged ",
            "ERROR (pulse_failed).", call. = FALSE)
  }
  x
}

#' Pulse ids and times as a table
#'
#' @param pulse_id Integer vector.
#' @param seconds Start times, seconds since the epoch.
#' @return Tibble with `pulse_id` and `datetime` (UTC).
#' @keywords internal
#' @noRd
pulse_time_table <- function(pulse_id, seconds) {
  tibble::tibble(pulse_id = as.integer(pulse_id),
                 datetime = as.POSIXct(as.numeric(seconds), origin = "1970-01-01",
                                       tz = "UTC"),
                 reason = rep("pulse_failed", length(pulse_id)))
}

#' Pulses the logger recorded as missing
#'
#' @param diagnostics Pulse diagnostics table, or `NULL`.
#' @return Tibble with `pulse_id`, `datetime` and `reason`, or `NULL`.
#' @keywords internal
#' @noRd
logged_missing_pulses <- function(diagnostics) {
  if (!is.data.frame(diagnostics) || !"is_missing_pulse" %in% names(diagnostics)) {
    return(NULL)
  }
  missing <- diagnostics[diagnostics$is_missing_pulse %in% TRUE, , drop = FALSE]
  if (nrow(missing) == 0) return(NULL)
  tibble::tibble(pulse_id = as.integer(missing$pulse_id),
                 datetime = missing$datetime, reason = "missing_pulse")
}

#' Find pulses missing from gaps in the record
#'
#' The usual pulse interval is the most common gap between pulses. A gap
#' longer than 1.5 intervals holds `round(gap / interval) - 1` missing
#' pulses, spaced evenly. Gaps longer than `max_gap_hours` are reported but
#' not filled.
#'
#' @param datetimes POSIXct times of the known pulses.
#' @param max_gap_hours Largest gap to fill, hours.
#' @return List with `missing` (tibble of `pulse_id`, `datetime`, `reason`,
#'   with negative pulse ids) and `report` (one row per gap).
#' @keywords internal
#' @noRd
find_pulse_gaps <- function(datetimes, max_gap_hours) {
  times <- sort(unique(datetimes))
  if (length(times) < 3) return(list(missing = NULL, report = NULL))

  steps <- as.numeric(diff(times), units = "hours")
  positive <- steps[steps > 0]
  counts <- table(round(positive, 4))
  interval <- as.numeric(names(counts)[which.max(counts)])
  if (!is.finite(interval) || interval <= 0) interval <- 1

  gap <- which(steps > interval * 1.5)
  if (length(gap) == 0) return(list(missing = NULL, report = NULL))

  n_missing <- round(steps[gap] / interval) - 1
  keep <- n_missing > 0
  gap <- gap[keep]
  n_missing <- n_missing[keep]
  if (length(gap) == 0) return(list(missing = NULL, report = NULL))

  report <- tibble::tibble(
    gap_start = times[gap], gap_end = times[gap + 1], n_missing = n_missing,
    duration_hours = steps[gap], filled = steps[gap] <= max_gap_hours
  )

  fill <- which(report$filled)
  filled_times <- unlist(lapply(fill, function(i) {
    start <- as.numeric(report$gap_start[i])
    end <- as.numeric(report$gap_end[i])
    start + (end - start) * seq_len(report$n_missing[i]) / (report$n_missing[i] + 1)
  }))
  missing <- NULL
  if (length(filled_times) > 0) {
    missing <- tibble::tibble(
      pulse_id = -seq_along(filled_times),
      datetime = as.POSIXct(filled_times, origin = "1970-01-01",
                            tz = attr(times, "tzone") %||% "UTC"),
      reason = "missing_pulse"
    )
  }
  list(missing = missing, report = report)
}

#' Velocity rows for pulses without a calculation
#'
#' @param missing Tibble with `pulse_id`, `datetime` and `reason`.
#' @param methods Methods calculated.
#' @return Velocity rows with `NA` velocities, one per pulse, method and
#'   sensor.
#' @keywords internal
#' @noRd
placeholder_rows <- function(missing, methods) {
  if (is.null(missing) || nrow(missing) == 0) return(NULL)
  grid <- expand.grid(i = seq_len(nrow(missing)), method = methods,
                      sensor_position = c("outer", "inner"),
                      stringsAsFactors = FALSE)
  tibble::tibble(
    datetime = missing$datetime[grid$i],
    pulse_id = missing$pulse_id[grid$i],
    method = grid$method,
    sensor_position = grid$sensor_position,
    vh_raw_cm_hr = NA_real_
  )
}

#' Flag the results of the velocity calculation
#'
#' * missing or failed pulses: `ERROR` with the reason given;
#' * no result from the method: `ERROR` (`calc_failed`);
#' * infinite result: `ERROR` (`calc_infinite`);
#' * outside the extreme limits (`quality_calculation` settings):
#'   `WARNING` (`extreme_velocity`).
#'
#' @param x A `sapflow` object with a new velocity table.
#' @param missing_keys Tibble of placeholder pulses with `pulse_id` and
#'   `reason`.
#' @return `x` with flags added.
#' @keywords internal
#' @noRd
flag_velocity_calculation <- function(x, missing_keys = NULL) {
  v <- x$velocity
  keys <- function(rows) v[rows, c("pulse_id", "method", "sensor_position")]

  placeholder <- v$pulse_id %in% missing_keys$pulse_id
  reasons <- missing_keys$reason[match(v$pulse_id, missing_keys$pulse_id)]
  for (reason in unique(stats::na.omit(reasons[placeholder]))) {
    x <- add_flags(x, keys(placeholder & reasons %in% reason), "ERROR", reason,
                   "calc_velocity")
  }

  vh <- v$vh_raw_cm_hr
  x <- add_flags(x, keys(!placeholder & is.na(vh)), "ERROR", "calc_failed",
                 "calc_velocity")
  x <- add_flags(x, keys(is.infinite(vh)), "ERROR", "calc_infinite",
                 "calc_velocity")
  flag_extreme_velocity(x, "calc_velocity")
}

#' Flag velocities outside the extreme limits
#'
#' Shared by calculated and imported velocities, so a logger's out-of-range
#' value is flagged the same way as one sapfluxr calculated.
#'
#' @param x A `sapflow` object with a velocity table.
#' @param step Step name recorded with the flags.
#' @return `x` with `WARNING` (`extreme_velocity`) flags added.
#' @keywords internal
#' @noRd
flag_extreme_velocity <- function(x, step) {
  v <- x$velocity
  vh <- v$vh_raw_cm_hr
  high <- config_value(x, "quality_calculation.calc_extreme_vh_cm_hr")
  low <- config_value(x, "quality_calculation.extreme_negative_vh_cm_hr")
  extreme <- is.finite(vh) & (abs(vh) > high | vh < low)
  add_flags(x, v[extreme, c("pulse_id", "method", "sensor_position")], "WARNING",
            "extreme_velocity", step)
}

#' Recalculate imported HRM and MHR velocities from their ratios
#'
#' Vh = (k / x) ln(ratio) * 3600, with the ratio stored linear.
#'
#' @inheritParams calc_velocity
#' @return `x` with `vh_raw_cm_hr` recalculated where a ratio exists.
#' @keywords internal
#' @noRd
recalc_velocity_from_ratio <- function(x, k, probe_spacing) {
  v <- x$velocity
  if (!"temp_ratio" %in% names(v)) {
    stop("The imported velocities have no temperature ratio to recalculate from.",
         call. = FALSE)
  }
  if (is.null(k) && is.null(x$tree$wood)) {
    stop("Give `k` (cm^2/s) or supply `wood` to sapflow(): recalculating ",
         "imported velocities needs the new thermal diffusivity.", call. = FALSE)
  }
  if (is.null(probe_spacing)) {
    probe_spacing <- x$tree$device$probe_spacing %||%
      (if (!is.null(x$tree$probe)) x$tree$probe$required_parameters$x)
  }
  vp <- velocity_parameters(x, k, probe_spacing)

  if (is.null(x$integrity$imported_vh_raw)) {
    x$integrity$imported_vh_raw <- v$vh_raw_cm_hr
  }

  usable <- v$method %in% c("HRM", "MHR") & !is.na(v$temp_ratio) & v$temp_ratio > 0
  vh <- x$integrity$imported_vh_raw
  vh[usable] <- (vp$k / vp$probe_spacing) * log(v$temp_ratio[usable]) * 3600
  v$vh_raw_cm_hr <- vh

  not_ratio <- setdiff(unique(v$method), c("HRM", "MHR"))
  if (length(not_ratio) > 0) {
    warning("Not recalculated (no ratio): ", paste(not_ratio, collapse = ", "),
            ".", call. = FALSE)
  }

  x$velocity <- refresh_vh_current(v)
  x$tree$velocity_parameters <- vp
  set_vh_raw_signature(x)
}

#' Progress reporter for the pulse loops
#'
#' Reports through progressr in about 100 steps per loop, so long records
#' do not pay for an update on every pulse. The two loops over `n` pulses
#' (velocities, then times to peak) count as `2 * n` steps.
#'
#' @param n Number of pulses.
#' @return A function `tick(done, message)`: `done` is the number of steps
#'   finished so far (out of `2 * n`).
#' @keywords internal
#' @noRd
pulse_ticker <- function(n) {
  total <- max(1L, 2L * as.integer(n))
  # Bound to the caller's frame: a progressor shuts down when the function
  # it belongs to returns, which here must be calc_velocity(), not this one.
  report <- progressr::progressor(steps = total, envir = parent.frame())
  every <- max(1L, as.integer(n) %/% 100L)
  reported <- 0L
  function(done, message) {
    done <- min(as.integer(done), total)
    if (done - reported >= every || done == total) {
      if (done > reported) report(amount = done - reported, message = message)
      reported <<- done
    }
    invisible(NULL)
  }
}
