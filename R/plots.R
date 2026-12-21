# Plots of each pipeline stage, all on ggplot2::theme_classic(), and
# plot_data(), which returns the tidy data behind each plot so the Shiny app
# can draw interactive versions without repeating the wrangling.
#
# Drafted by the Antigravity CLI from a spec and reviewed.

utils::globalVariables(c(
  "date",
  "datetime",
  "direction",
  "end_s",
  "hour",
  "in_use",
  "jv_cm3_cm2_hr",
  "label",
  "method",
  "peak",
  "primary",
  "q_cumulative_l",
  "q_total_l",
  "q_total_l_hr",
  "quality_flag",
  "rise_c",
  "secondary",
  "sensor_position",
  "stage",
  "temperature_c",
  "thermistor",
  "start_s",
  "time_s",
  "timestamp",
  "value",
  "variant",
  "vh_cm_hr",
  "vh_value",
  "window"
))

#' Extract tidy plotting data from a sapflow object
#'
#' Extracts the prepared data used by each `plot_*()` function in `sapfluxr`.
#' This allows ecophysiologists and interactive applications (such as Shiny
#' dashboards) to inspect or re-plot heat velocity, raw heat-pulse traces,
#' zero-flow diagnostics, correction stages, method calibrations, and scaled
#' sap flux without repeating data-wrangling logic.
#'
#' @param x A `sapflow` object.
#' @param what Character string naming the plot dataset to extract: one of
#'   `"velocity"`, `"pulse"`, `"zero_flow"`, `"corrections"`, `"wound"`,
#'   `"calibration"`, `"flux"`, or one of the journal-style figures of
#'   [plot_figure()]: `"diel"`, `"fingerprint"`, `"seasonal"`,
#'   `"night_day"`, `"hysteresis"`, `"pulse_window"`, `"dendro_flux"` or
#'   `"radial_profile"`.
#' @param ... Additional arguments passed to the underlying helper:
#'   - `"velocity"`: `column` (character, default `"vh_cm_hr"`), `methods`
#'     (character vector or `NULL`), `sensors` (character vector or `NULL`).
#'   - `"pulse"`: `pulse_id` (scalar pulse identifier or `NULL` for the median
#'     pulse present).
#'   - `"corrections"`: `method` (character, default `"HRM"`), `sensors`
#'     (character vector or `NULL`).
#'   - `"wound"`: `wound_diameter`, `reinstall_dates` and
#'     `reinstall_diameters`, as in [correct_wound()], to see a choice before
#'     running it.
#'   - `"flux"`: `level` (`"daily"`, `"hourly"`, `"tree"`, `"density"`, or
#'     `"cumulative"`, the daily totals with a running total `q_cumulative_l`).
#'   - The figures: as listed under `...` in [plot_figure()].
#'
#' @return Depends on `what`:
#'   - `"velocity"`: a tibble with columns `datetime`, `pulse_id`, `method`,
#'     `sensor_position`, `value` (cm/hr), `quality_flag` and `flag_reason`.
#'   - `"pulse"`: a tibble with columns `time_s` (seconds since the heat
#'     pulse; 0 is the last sample before it), `needle`, `sensor_position`,
#'     `direction`, and `rise_c` (degrees C above the pre-pulse baseline the
#'     analysis used). Attributes: `"pulse_id"`, `"datetime"` (time of the
#'     pulse), `"baseline_method"`, `"windows"` (a tibble of
#'     `sensor_position`, `window`, `start_s` and `end_s` for the pre-pulse
#'     baseline and the HRM window) and `"markers"` (a tibble of
#'     `sensor_position`, `direction`, `time_s`, `rise_c`, `methods`,
#'     `smoothing` and `label`, one row per sensor and direction, for the
#'     peak rise MHR and Tmax use: both take the downstream peak, and MHR
#'     also the upstream peak; `methods` names the methods that use it).
#'     With Savitzky-Golay smoothing, the peaks of the smoothed trace that
#'     the `_SG` methods use are added with `smoothing = "sg"`, their times
#'     found between samples. Windows and markers come from
#'     [calc_velocity()], so they are empty before it has run.
#'   - `"zero_flow"`: a list with `series` (tibble of `datetime` and `value`
#'     in cm/hr), `anchors` (tibble of zero-flow anchors), and `breaks` (`Date`
#'     vector of segment boundaries).
#'   - `"corrections"`: a long tibble with columns `datetime`,
#'     `sensor_position`, `stage` (ordered factor of correction steps), and
#'     `value` (cm/hr).
#'   - `"wound"`: a tibble with columns `datetime` (each reference-method
#'     reading) and `wound_diameter_cm`, the wound [correct_wound()] uses;
#'     attribute `"reinstall_dates"` holds any reinstallations.
#'   - `"calibration"`: a long tibble with columns `sensor_position`, `method`,
#'     `primary` (HRM heat velocity, cm/hr), and `secondary` (secondary method
#'     heat velocity, cm/hr), with the calibration fits tibble attached as
#'     attribute `"fits"`.
#'   - `"flux"`: the requested flux tibble (`daily` in L/day, `hourly` or
#'     `tree` in L/hr, or `density` in cm3/cm2/hr).
#'   - `"diel"`: `method`, `sensor_position` (`"tree"` for whole-tree flow),
#'     `group` (month or season), `time_of_day` (hours, the middle of each
#'     bin), `mean_value`, `se` (standard error) and `n`; attribute `"night"`
#'     holds the mean sunrise and sunset hours.
#'   - `"fingerprint"`: `date`, `time_of_day`, `method`, `sensor_position`
#'     and `value` (the mean in each bin).
#'   - `"seasonal"`: `date`, `panel`, `series`, `value` and `panel_id`, one
#'     panel each for daily VPD, air temperature, soil moisture, tree water
#'     deficit and sap flow, as available.
#'   - `"night_day"`: `date`, `method`, `sensor_position`, `day_total` and
#'     `night_total` (flow over the day and the night after it, in L for
#'     whole-tree flow), their completeness, `ratio` (night over day) and
#'     `night_fraction` (night over day plus night).
#'   - `"hysteresis"`: `datetime` (middle of each bin), `method`,
#'     `sensor_position`, `flow`, `driver_value`, `date`, `period`
#'     (`"Morning"` before solar noon, else `"Afternoon"`) and `time_of_day`.
#'   - `"pulse_window"`: `time_s`, `sensor_position`, `ratio` (downstream
#'     over upstream rise) and `in_window`; attribute `"summary"` holds, per
#'     sensor, the window, mean ratio, `rsd_pct`, `slope_per_s` and a
#'     `quality_flag` of `"OK"` or `"WARNING"`.
#'   - `"dendro_flux"`: `datetime`, `panel`, `series` and `value`: sap flow,
#'     stem radius change from the first reading, and tree water deficit.
#'   - `"radial_profile"`: one row per method and sapwood ring: `ring`
#'     (`"Outer sensor"`, `"Inner sensor"` or `"Unmeasured"`), `ring_name`,
#'     `measured`, `sensor_source`, `depth_from_mm` and `depth_to_mm` (from
#'     the cambium), `area_cm2`, `jv_mean` (mean flux density of the sensor
#'     the ring takes its value from) and `share` (the ring's share of tree
#'     water use over the days shown). Attributes: `"profile"` (each ring's
#'     level as integrated: `method`, `depth_from_mm`, `depth_to_mm`,
#'     `level`; the unmeasured ring is half its sensor's value under linear
#'     decay), `"simulated"` (a curve that is zero at the cambium and at the
#'     heartwood, with its mean over each ring fitted to the ring's level:
#'     `method`, `depth_mm`, `jv`), `"sensors"`, `"integration"`,
#'     `"sapwood_depth_mm"` and `"dates"`.
#'
#' @seealso [plot_velocity()], [plot_pulse()], [plot_zero_flow()],
#'   [plot_corrections()], [plot_calibration()], [plot_flux()].
#'
#' @export
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-01 00:00", tz = "UTC") +
#'     rep(0:143, 2) * 1800,
#'   pulse_id = rep(1:144, 2),
#'   method = "HRM",
#'   sensor_position = rep(c("outer", "inner"), each = 144),
#'   vh_raw_cm_hr = rep(
#'     -0.3 + 6 * pmax(0, sin(((0:143) %% 48 - 12) / 48 * 2 * pi)),
#'     2
#'   )
#' )
#' x <- sapflow(velocity = vh, site = list(tz = "UTC"))
#' plot_data(x, "velocity")
#'
#' x <- find_zero_flow(x, sources = "velocity", min_segment_days = 1)
#' plot_data(x, "zero_flow")
plot_data <- function(
  x,
  what = c(
    "velocity",
    "pulse",
    "zero_flow",
    "corrections",
    "wound",
    "calibration",
    "flux",
    "diel",
    "fingerprint",
    "seasonal",
    "night_day",
    "hysteresis",
    "pulse_window",
    "dendro_flux",
    "radial_profile"
  ),
  ...
) {
  check_sapflow(x)
  what <- match.arg(what)
  switch(
    what,
    velocity = velocity_plot_data(x, ...),
    pulse = pulse_plot_data(x, ...),
    zero_flow = zero_flow_plot_data(x, ...),
    corrections = corrections_plot_data(x, ...),
    wound = wound_plot_data(x, ...),
    calibration = calibration_plot_data(x, ...),
    flux = flux_plot_data(x, ...),
    diel = diel_figure_data(x, ...),
    fingerprint = fingerprint_figure_data(x, ...),
    seasonal = seasonal_figure_data(x, ...),
    night_day = night_day_figure_data(x, ...),
    hysteresis = hysteresis_figure_data(x, ...),
    pulse_window = pulse_window_figure_data(x, ...),
    dendro_flux = dendro_flux_figure_data(x, ...),
    radial_profile = radial_profile_figure_data(x, ...)
  )
}

#' Prepare velocity plot data
#'
#' @keywords internal
#' @noRd
velocity_plot_data <- function(
  x,
  column = "vh_cm_hr",
  methods = NULL,
  sensors = NULL
) {
  check_sapflow(x)
  vel <- x$velocity
  if (is.null(vel) || !is.data.frame(vel)) {
    stop("No velocity table in sapflow object.", call. = FALSE)
  }
  if (!is.character(column) || length(column) != 1L || is.na(column)) {
    stop("'column' must be a single character string.", call. = FALSE)
  }
  if (!(column %in% names(vel))) {
    stop(
      sprintf("Column '%s' is not in the velocity table.", column),
      call. = FALSE
    )
  }

  vel <- velocity_with_sdma_rows(vel)

  keep <- rep(TRUE, nrow(vel))
  if (!is.null(methods)) {
    keep <- keep & vel$method %in% methods
  }
  if (!is.null(sensors)) {
    keep <- keep & vel$sensor_position %in% sensors
  }
  sub <- vel[keep, , drop = FALSE]
  qflag <- if ("quality_flag" %in% names(sub)) {
    sub$quality_flag
  } else {
    rep("OK", nrow(sub))
  }
  reason <- if ("flag_reason" %in% names(sub)) {
    as.character(sub$flag_reason)
  } else {
    rep(NA_character_, nrow(sub))
  }

  tibble::tibble(
    datetime = sub$datetime,
    pulse_id = sub$pulse_id,
    method = sub$method,
    sensor_position = sub$sensor_position,
    value = column_or_filled(sub, column),
    quality_flag = qflag,
    flag_reason = reason
  )
}

#' Values of a velocity column, with gaps filled over the raw velocities
#'
#' `vh_filled_cm_hr` holds only the filled values, so it is shown over
#' `vh_raw_cm_hr`.
#'
#' @param vel Velocity table.
#' @param column Column name.
#' @return Numeric vector.
#' @keywords internal
#' @noRd
column_or_filled <- function(vel, column) {
  value <- vel[[column]]
  if (identical(column, "vh_filled_cm_hr") && "vh_raw_cm_hr" %in% names(vel)) {
    value <- ifelse(is.na(value), vel$vh_raw_cm_hr, value)
  }
  value
}

#' The velocity table with sDMA as a method of its own
#'
#' [apply_sdma()] writes the combined velocity on the HRM rows
#' (`vh_sdma_cm_hr`), where it also becomes their current velocity. For
#' plotting, those values become rows of method `"sDMA"`, and the HRM rows go
#' back to HRM's own current velocity.
#'
#' @param vel Velocity table.
#' @return `vel`, with `"sDMA"` rows added when sDMA has been applied.
#' @keywords internal
#' @noRd
velocity_with_sdma_rows <- function(vel) {
  if (!"vh_sdma_cm_hr" %in% names(vel) || !any(!is.na(vel$vh_sdma_cm_hr))) {
    return(vel)
  }
  has_sdma <- !is.na(vel$vh_sdma_cm_hr)
  sdma <- vel[has_sdma, , drop = FALSE]
  sdma$method <- "sDMA"
  stages <- intersect(setdiff(velocity_chain(), "vh_sdma_cm_hr"), names(sdma))
  sdma[stages] <- NA_real_
  sdma$vh_cm_hr <- sdma$vh_sdma_cm_hr

  own <- vel
  own$vh_sdma_cm_hr <- NA_real_
  own <- refresh_vh_current(own)
  rbind(own, sdma)
}

#' Prepare single heat-pulse trace plot data
#'
#' Times and the pre-pulse baseline follow the velocity calculation exactly:
#' t = 0 is the first sample at the heat pulse, and each needle's rise is measured from
#' the baseline method the analysis used. The calculation windows and peak
#' times recorded by `calc_velocity()` are attached as attributes.
#'
#' @keywords internal
#' @noRd
pulse_plot_data <- function(x, pulse_id = NULL) {
  check_sapflow(x)
  if (is.null(x$pulses) || is.null(x$pulses$measurements)) {
    stop(
      paste0(
        "No raw temperature traces: ",
        "this object was built from imported velocities."
      ),
      call. = FALSE
    )
  }
  meas <- x$pulses$measurements
  ids <- sort(unique(meas$pulse_id))
  if (length(ids) == 0L) {
    stop("No pulses found in raw temperature traces.", call. = FALSE)
  }

  if (is.null(pulse_id)) {
    pulse_id <- ids[as.integer((length(ids) + 1L) / 2L)]
  }
  if (length(pulse_id) != 1L || is.na(pulse_id) || !(pulse_id %in% ids)) {
    stop(
      sprintf(
        "Pulse '%s' is not in the raw temperature traces.",
        as.character(pulse_id[1L])
      ),
      call. = FALSE
    )
  }

  sub <- meas[meas$pulse_id == pulse_id, , drop = FALSE]
  sub <- sub[order(sub$datetime), , drop = FALSE]
  n <- nrow(sub)

  # As in the velocity kernel: sampling interval from the time steps, the
  # pre-pulse period as a row count, and t = 0 at the first sample after the
  # pre-pulse period, when the heat pulse starts.
  steps <- diff(as.numeric(sub$datetime))
  interval <- if (length(steps) > 0L && any(steps > 0, na.rm = TRUE)) {
    stats::median(steps[steps > 0], na.rm = TRUE)
  } else {
    1
  }
  pre_pulse <- config_value(x, "pulse.pre_pulse_seconds", default = 30)
  pre_pulse_rows <- max(1L, round(pre_pulse / interval))
  time_s <- (seq_len(n) - 1L - pre_pulse_rows) * interval

  baseline_method <- x$tree$velocity_parameters$baseline %||%
    config_value(x, "baseline.method", default = "mean_30s")

  needles <- c("do", "uo", "di", "ui")
  sensor_map <- c(do = "outer", uo = "outer", di = "inner", ui = "inner")
  dir_map <- c(
    do = "downstream",
    uo = "upstream",
    di = "downstream",
    ui = "upstream"
  )
  present <- needles[needles %in% names(sub)]
  if (length(present) == 0L) {
    stop("No thermistor columns (do, uo, di, ui) found.", call. = FALSE)
  }

  baselines <- if (all(needles %in% names(sub))) {
    calculate_baseline(sub, pre_pulse_rows, method = baseline_method,
                       sampling_interval = interval,
                       short_window_seconds = config_value(
                         x, "baseline.short_window_seconds",
                         default = get_analysis_param("baseline.short_window_seconds")
                       ))
  } else {
    pre_idx <- seq_len(min(pre_pulse_rows, n))
    stats::setNames(lapply(present, function(nd) mean(sub[[nd]][pre_idx], na.rm = TRUE)),
                    present)
  }
  rise_list <- lapply(present, function(nd) sub[[nd]] - baselines[[nd]])

  out <- tibble::tibble(
    time_s = rep(time_s, times = length(present)),
    needle = rep(present, each = n),
    sensor_position = rep(unname(sensor_map[present]), each = n),
    direction = rep(unname(dir_map[present]), each = n),
    rise_c = unlist(rise_list, use.names = FALSE)
  )

  sensors <- unique(out$sensor_position)
  baseline_s <- if (identical(baseline_method, "mean_3s")) {
    config_value(x, "baseline.short_window_seconds", default = 3)
  } else {
    pre_pulse
  }
  windows <- tibble::tibble(
    sensor_position = rep(sensors, 2),
    window = rep(c("Pre-pulse baseline", "Heat pulse"), each = length(sensors)),
    start_s = rep(c(-baseline_s, 0), each = length(sensors)),
    end_s = rep(c(0, heat_pulse_duration_s(x)), each = length(sensors))
  )
  markers <- tibble::tibble(
    sensor_position = character(), direction = character(),
    time_s = numeric(), rise_c = numeric(), methods = character(),
    smoothing = character(), label = character()
  )

  vel <- x$velocity
  if (is.data.frame(vel) && nrow(vel) > 0L) {
    v <- vel[vel$pulse_id == pulse_id & vel$sensor_position %in% sensors, ,
             drop = FALSE]
    col <- function(name) if (name %in% names(v)) v[[name]] else rep(NA_real_, nrow(v))
    hrm <- v$method == "HRM" & !is.na(col("hrm_window_start_sec"))
    if (any(hrm)) {
      windows <- rbind(windows, tibble::tibble(
        sensor_position = v$sensor_position[hrm],
        window = "HRM",
        start_s = col("hrm_window_start_sec")[hrm],
        end_s = col("hrm_window_end_sec")[hrm]
      ))
    }
    # MHR and Tmax take the downstream peak from the same sample of the raw
    # trace, and MHR also takes the upstream peak, so each sensor has one
    # peak per direction. The smoothed (_SG) variants have their own peaks,
    # added below.
    # Peak times and this axis both count from the start of the heat pulse,
    # so each marker sits on the sample the kernel picked.
    is_sg <- grepl("_SG$", v$method)
    raw <- !is_sg
    peak_times <- list(
      downstream = ifelse(grepl("^MHR", v$method), col("mhr_downstream_peak_sec"),
                          ifelse(grepl("^Tmax", v$method),
                                 col("tmax_peak_time_sec"), NA_real_)),
      upstream = ifelse(grepl("^MHR", v$method), col("mhr_upstream_peak_sec"),
                        NA_real_)
    )
    for (s in sensors) {
      for (d in names(peak_times)) {
        rows <- raw & v$sensor_position == s & !is.na(peak_times[[d]])
        if (!any(rows)) next
        t_peak <- peak_times[[d]][rows][[1L]]
        on_trace <- out$sensor_position == s & out$direction == d
        at <- which(on_trace & abs(out$time_s - t_peak) < interval / 2)
        markers <- rbind(markers, tibble::tibble(
          sensor_position = s,
          direction = d,
          time_s = t_peak,
          rise_c = if (length(at) > 0L) out$rise_c[at[[1L]]] else NA_real_,
          methods = paste(sort(unique(v$method[rows])), collapse = ", "),
          smoothing = "none",
          label = if (d == "downstream") "Downstream peak" else "Upstream peak"
        ))
      }
    }

    # The smoothed methods find each peak on the Savitzky-Golay smoothed
    # trace, between samples. All of them use the downstream peak; only
    # MHR_SG uses the upstream one. The rise at the peak is read from the
    # smoothed trace, using the same parabola through the three samples
    # around the peak that located it.
    sg <- x$tree$velocity_parameters$sg
    if (any(is_sg) && is.list(sg) && !is.null(sg$window_s) && !is.null(sg$order)) {
      coefs <- sg_coefficients(sg_window_points(sg$window_s, interval, sg$order),
                               sg$order)
      smoothed <- lapply(rise_list, smooth_after_pulse,
                         pre_pulse_rows = pre_pulse_rows, coefs = coefs)
      names(smoothed) <- present
      sg_times <- list(downstream = col("tm_down_sec"),
                       upstream = ifelse(grepl("^MHR", v$method), col("tm_up_sec"),
                                         NA_real_))
      for (s in sensors) {
        for (d in names(sg_times)) {
          rows <- is_sg & v$sensor_position == s & !is.na(sg_times[[d]])
          if (!any(rows)) next
          t_peak <- sg_times[[d]][rows][[1L]]
          nd <- names(sensor_map)[sensor_map == s & dir_map == d]
          y <- if (nd %in% present) smoothed[[nd]] else NULL
          markers <- rbind(markers, tibble::tibble(
            sensor_position = s,
            direction = d,
            time_s = t_peak,
            rise_c = if (is.null(y)) NA_real_ else
              value_between_samples(y, t_peak / interval + pre_pulse_rows + 1),
            methods = paste(sort(unique(v$method[rows])), collapse = ", "),
            smoothing = "sg",
            label = if (d == "downstream") "Downstream peak (SG)" else
              "Upstream peak (SG)"
          ))
        }
      }
    }
  }

  attr(out, "pulse_id") <- pulse_id
  attr(out, "datetime") <- sub$datetime[min(pre_pulse_rows, n)]
  attr(out, "baseline_method") <- baseline_method
  attr(out, "windows") <- windows
  attr(out, "markers") <- markers
  out
}

#' Value of a sampled curve between samples
#'
#' Evaluates the parabola through the three samples nearest `pos`, the same
#' parabola `calc_velocity()` fits to locate a peak between samples.
#'
#' @param y Numeric vector of samples.
#' @param pos Position as a fractional 1-based index into `y`.
#' @return Numeric scalar, or `NA` when `pos` is outside `y`.
#' @keywords internal
#' @noRd
value_between_samples <- function(y, pos) {
  i <- round(pos)
  if (!is.finite(pos) || i < 1L || i > length(y)) return(NA_real_)
  if (i < 2L || i >= length(y) || !all(is.finite(y[i + -1:1]))) return(y[[i]])
  delta <- pos - i
  y[[i]] + delta * (y[[i + 1L]] - y[[i - 1L]]) / 2 +
    delta^2 * (y[[i + 1L]] - 2 * y[[i]] + y[[i - 1L]]) / 2
}

#' Prepare zero-flow diagnostic plot data
#'
#' @keywords internal
#' @noRd
zero_flow_plot_data <- function(x) {
  check_sapflow(x)
  if (is.null(x$zero_flow)) {
    stop("Run find_zero_flow() first.", call. = FALSE)
  }
  vel <- x$velocity
  if (is.null(vel) || !is.data.frame(vel)) {
    stop("No velocity table in sapflow object.", call. = FALSE)
  }

  ref <- x$zero_flow$reference
  ref_method <- if (!is.null(ref$method)) {
    ref$method
  } else {
    config_value(x, "zero_flow.reference_method")
  }
  ref_sensor <- if (!is.null(ref$sensor_position)) {
    ref$sensor_position
  } else {
    config_value(x, "zero_flow.reference_sensor")
  }

  val_col <- if ("vh_raw_cm_hr" %in% names(vel)) {
    "vh_raw_cm_hr"
  } else {
    "vh_cm_hr"
  }
  keep <- vel$method == ref_method & vel$sensor_position == ref_sensor
  sub <- vel[keep, , drop = FALSE]

  list(
    series = tibble::tibble(
      datetime = sub$datetime,
      value = sub[[val_col]]
    ),
    anchors = x$zero_flow$anchors,
    breaks = x$zero_flow$breaks
  )
}

#' Prepare correction-chain plot data
#'
#' @keywords internal
#' @noRd
corrections_plot_data <- function(x, method = "HRM", sensors = NULL) {
  check_sapflow(x)
  vel <- x$velocity
  if (is.null(vel) || !is.data.frame(vel)) {
    stop("No velocity table in sapflow object.", call. = FALSE)
  }
  if (!is.character(method) || length(method) != 1L || is.na(method)) {
    stop("'method' must be a single character string.", call. = FALSE)
  }

  chain <- c(
    vh_raw_cm_hr = "Raw",
    vh_filled_cm_hr = "Gap-filled",
    vh_spacing_cm_hr = "Spacing corrected",
    vh_wound_cm_hr = "Wound corrected",
    vh_cal_cm_hr = "Calibrated",
    vh_sdma_cm_hr = "sDMA"
  )

  keep <- vel$method == method
  if (!is.null(sensors)) {
    keep <- keep & vel$sensor_position %in% sensors
  }
  sub <- vel[keep, , drop = FALSE]

  cols <- names(chain)[names(chain) %in% names(sub)]
  cols <- cols[vapply(cols, function(nm) any(!is.na(sub[[nm]])), logical(1L))]
  if (length(cols) == 0L) {
    return(tibble::tibble(
      datetime = sub$datetime[0L],
      sensor_position = character(0L),
      stage = factor(character(0L), levels = unname(chain)),
      value = numeric(0L)
    ))
  }

  n <- nrow(sub)
  labels <- unname(chain[cols])
  values <- lapply(stats::setNames(cols, cols), function(nm) as.numeric(sub[[nm]]))
  # fill_gaps() stores only the values it filled; the series after that step
  # is the raw series with those gaps filled.
  if ("vh_filled_cm_hr" %in% cols && "vh_raw_cm_hr" %in% names(sub)) {
    filled <- values[["vh_filled_cm_hr"]]
    raw <- as.numeric(sub$vh_raw_cm_hr)
    values[["vh_filled_cm_hr"]] <- ifelse(is.na(filled), raw, filled)
  }
  vals <- unlist(values, use.names = FALSE)

  tibble::tibble(
    datetime = rep(sub$datetime, times = length(cols)),
    sensor_position = rep(sub$sensor_position, times = length(cols)),
    stage = factor(rep(labels, each = n), levels = labels),
    value = vals
  )
}

#' Prepare wound diameter plot data
#'
#' @keywords internal
#' @noRd
wound_plot_data <- function(x, wound_diameter = NULL, reinstall_dates = NULL,
                            reinstall_diameters = NULL) {
  check_sapflow(x)
  vel <- x$velocity
  if (is.null(vel) || !is.data.frame(vel)) {
    stop("No velocity table in sapflow object.", call. = FALSE)
  }
  method <- x$zero_flow$reference$method %||% config_value(x, "zero_flow.reference_method")
  times <- sort(unique(vel$datetime[vel$method %in% method & !is.na(vel$datetime)]))
  out <- tibble::tibble(
    datetime = times,
    wound_diameter_cm = wound_diameters(x, times, wound_diameter, reinstall_dates,
                                        reinstall_diameters)
  )
  tz <- x$tree$site$tz %||% attr(times, "tzone") %||% ""
  # Reinstallations shown: those given, else the wood properties' own (none
  # with a fixed diameter).
  dates <- if (!is.null(wound_diameter)) {
    NULL
  } else if (!is.null(reinstall_dates)) {
    reinstall_dates
  } else {
    x$tree$wood$wound_correction$reinstall_dates
  }
  when <- if (length(dates) == 0L) {
    times[0]
  } else if (inherits(dates, "POSIXct")) {
    dates
  } else {
    as.POSIXct(as.character(dates), tz = tz)
  }
  attr(out, "reinstall_dates") <- sort(when)
  out
}

#' Prepare method-calibration plot data
#'
#' @keywords internal
#' @noRd
calibration_plot_data <- function(x) {
  check_sapflow(x)
  if (is.null(x$calibration)) {
    stop("Run calibrate_methods() first.", call. = FALSE)
  }

  cal_data <- x$calibration$data
  nms <- names(cal_data)
  parts <- list()
  for (nm in nms) {
    df <- cal_data[[nm]]
    if (is.null(df) || nrow(df) == 0L) {
      next
    }
    pos <- regexpr("_", nm, fixed = TRUE)
    if (pos > 0L) {
      sensor <- substr(nm, 1L, pos - 1L)
      meth <- substr(nm, pos + 1L, nchar(nm))
    } else {
      sensor <- nm
      meth <- NA_character_
    }
    parts[[length(parts) + 1L]] <- data.frame(
      sensor_position = rep(sensor, nrow(df)),
      method = rep(meth, nrow(df)),
      primary = df$Vh_cm_hr_primary,
      secondary = df$Vh_cm_hr_secondary,
      stringsAsFactors = FALSE
    )
  }

  out <- if (length(parts) > 0L) {
    tibble::as_tibble(do.call(rbind, parts))
  } else {
    tibble::tibble(
      sensor_position = character(0L),
      method = character(0L),
      primary = numeric(0L),
      secondary = numeric(0L)
    )
  }
  attr(out, "fits") <- x$calibration$fits
  out
}

#' Prepare sap flux plot data
#'
#' @keywords internal
#' @noRd
flux_plot_data <- function(x, level = c("daily", "hourly", "tree", "density", "cumulative")) {
  check_sapflow(x)
  level <- match.arg(level)
  table <- if (level == "cumulative") "daily" else level
  creator <- switch(
    table,
    daily = "aggregate_flux()",
    hourly = "aggregate_flux()",
    tree = "integrate_flux()",
    density = "calc_flux_density()"
  )
  if (is.null(x$flux) || is.null(x$flux[[table]])) {
    stop(
      sprintf("No %s flux data available. Run %s first.", table, creator),
      call. = FALSE
    )
  }
  d <- tibble::as_tibble(x$flux[[table]])
  if (level == "cumulative") d <- cumulative_flux(d)
  d
}

#' Running total of daily tree sap flow
#'
#' Adds, per method in date order, `q_cumulative_l` (litres since the first
#' day) and `days_missing` (days so far with no total). A day with no total
#' (for example one below the completeness limit) adds nothing, so the line
#' runs flat across it; `days_missing` says how many such days the total
#' leaves out.
#'
#' @param daily Daily totals from `aggregate_flux()`.
#' @return `daily` ordered by method and date with the two columns added.
#' @keywords internal
#' @noRd
cumulative_flux <- function(daily) {
  daily <- daily[order(daily$method, daily$date), , drop = FALSE]
  by_method <- split(seq_len(nrow(daily)), daily$method)
  daily$q_cumulative_l <- NA_real_
  daily$days_missing <- NA_integer_
  for (rows in by_method) {
    q <- daily$q_total_l[rows]
    daily$q_cumulative_l[rows] <- cumsum(ifelse(is.na(q), 0, q))
    daily$days_missing[rows] <- cumsum(is.na(q))
  }
  daily
}

#' Plot heat velocity time series
#'
#' Visualises heat pulse velocity (cm/hr) over time by calculation method and
#' radial sensor position, with optional overlays for quality-flagged
#' observations.
#'
#' @param x A `sapflow` object.
#' @param column Character string naming the velocity column in `x$velocity` to
#'   plot (cm/hr). Defaults to `"vh_cm_hr"`. `"vh_filled_cm_hr"` shows the
#'   uncorrected velocities with the values [fill_gaps()] filled in.
#' @param methods Optional character vector of heat pulse calculation methods
#'   to include (e.g. `"HRM"`, `"MHR"`). After [apply_sdma()], `"sDMA"` is a
#'   method of its own, and `"HRM"` shows HRM's own velocity rather than the
#'   combined one. `NULL` includes all methods.
#' @param sensors Optional character vector of radial sensor positions
#'   (`"outer"`, `"inner"`). `NULL` includes all positions.
#' @param show_flags Logical; if `TRUE` (default), observations whose
#'   `quality_flag` is not `"OK"` are highlighted as shaped points.
#'
#' @return A ggplot object.
#'
#' @seealso [plot_data()], [plot_corrections()], [plot_zero_flow()].
#'
#' @export
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-01 00:00", tz = "UTC") +
#'     rep(0:143, 2) * 1800,
#'   pulse_id = rep(1:144, 2),
#'   method = "HRM",
#'   sensor_position = rep(c("outer", "inner"), each = 144),
#'   vh_raw_cm_hr = rep(
#'     -0.3 + 6 * pmax(0, sin(((0:143) %% 48 - 12) / 48 * 2 * pi)),
#'     2
#'   )
#' )
#' x <- sapflow(velocity = vh, site = list(tz = "UTC"))
#' plot_velocity(x)
#' plot(x)
plot_velocity <- function(
  x,
  column = "vh_cm_hr",
  methods = NULL,
  sensors = NULL,
  show_flags = TRUE
) {
  df <- velocity_plot_data(
    x,
    column = column,
    methods = methods,
    sensors = sensors
  )
  shown_methods <- unique(df$method)
  method_text <- if (length(shown_methods) > 0L) {
    paste(shown_methods, collapse = ", ")
  } else {
    "none"
  }

  p <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = datetime, y = value, colour = method)
  ) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::facet_grid(sensor_position ~ .) +
    ggplot2::scale_colour_brewer(palette = "Dark2") +
    ggplot2::labs(
      title = "Heat velocity",
      subtitle = sprintf("%s for %s", column, method_text),
      x = NULL,
      y = "Heat velocity (cm/hr)",
      colour = "Method"
    ) +
    ggplot2::theme_classic()

  if (isTRUE(show_flags)) {
    flagged <- df[
      !is.na(df$quality_flag) & df$quality_flag != "OK",
      ,
      drop = FALSE
    ]
    if (nrow(flagged) > 0L) {
      p <- p +
        ggplot2::geom_point(
          data = flagged,
          ggplot2::aes(shape = quality_flag),
          na.rm = TRUE
        ) +
        ggplot2::labs(shape = "Quality flag")
    }
  }
  p
}

#' @rdname plot_velocity
#' @param ... Arguments passed to [plot_velocity()].
#' @export
plot.sapflow <- function(x, ...) {
  plot_velocity(x, ...)
}

#' Plot velocity variants side by side
#'
#' Draws the uncorrected heat velocity of every variant of the chosen methods
#' (see [velocity_variants()]) for one sensor, one line per variant. The
#' variants the analysis uses are drawn thicker.
#'
#' @param x A `sapflow` object with raw temperature traces.
#' @param methods Methods to compare, as in [velocity_variants()]. For
#'   example `c("MHR", "MHR_SG")` compares MHR with and without smoothing.
#' @param sensor `"outer"` or `"inner"`.
#' @param variants Optional labels from the `variant` column of
#'   [velocity_variants()]: only these are drawn. `NULL` draws them all.
#' @param k,probe_spacing Passed to [velocity_variants()].
#'
#' @return A ggplot object.
#' @seealso [velocity_variants()], [plot_velocity()]
#' @export
#'
#' @examples
#' x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical")
#' plot_velocity_variants(x, methods = c("MHR", "MHR_SG"), k = 0.0025)
plot_velocity_variants <- function(x, methods = "HRM", sensor = c("outer", "inner"),
                                   variants = NULL, k = NULL, probe_spacing = NULL) {
  sensor <- match.arg(sensor)
  v <- velocity_variants(x, methods = methods, k = k, probe_spacing = probe_spacing)
  v <- v[v$sensor_position == sensor, , drop = FALSE]
  if (!is.null(variants)) {
    unknown <- setdiff(variants, v$variant)
    if (length(unknown) > 0L) {
      stop("Unknown variant(s): ", paste(unknown, collapse = "; "), ".",
           call. = FALSE)
    }
    v <- v[v$variant %in% variants, , drop = FALSE]
  }
  v$variant <- factor(v$variant, levels = unique(v$variant))

  ggplot2::ggplot(
    v,
    ggplot2::aes(x = datetime, y = vh_cm_hr, colour = variant, linewidth = in_use)
  ) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::scale_linewidth_manual(values = c(`FALSE` = 0.3, `TRUE` = 0.9),
                                    guide = "none") +
    ggplot2::labs(
      title = "Velocity variants",
      subtitle = sprintf("Uncorrected heat velocity, %s sensor; thicker: in use",
                         sensor),
      x = NULL,
      y = "Heat velocity (cm/hr)",
      colour = NULL
    ) +
    ggplot2::theme_classic() +
    ggplot2::theme(legend.position = "bottom") +
    ggplot2::guides(colour = ggplot2::guide_legend(ncol = 2))
}

#' Plot each thermistor's mean temperature, pulse by pulse
#'
#' A quick check of the raw data: the mean of each pulse's temperature
#' readings, for each of the four thermistors, over the record. The four
#' normally track each other and the air, a degree or two apart. A thermistor
#' that has failed or lost contact stands out: far from the others, flat, or
#' drifting away from them.
#'
#' @param x Raw heat pulse data from [read_heat_pulse()], or a `sapflow`
#'   object with raw temperature traces.
#'
#' @return A ggplot object. Its data are those of [pulse_temperatures()].
#' @seealso [pulse_temperatures()], [plot_pulse()]
#' @export
#'
#' @examples
#' plot_pulse_temperatures(example_heat_pulse)
plot_pulse_temperatures <- function(x) {
  d <- pulse_temperatures(x)
  ggplot2::ggplot(d, ggplot2::aes(x = datetime, y = temperature_c,
                                  colour = thermistor)) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::scale_colour_brewer(palette = "Dark2") +
    ggplot2::labs(
      title = "Thermistor temperatures",
      subtitle = "Mean of each pulse's raw readings",
      x = NULL,
      y = "Temperature (\u00b0C)",
      colour = NULL
    ) +
    ggplot2::theme_classic() +
    ggplot2::theme(legend.position = "bottom")
}

#' Each thermistor's mean temperature, pulse by pulse
#'
#' @inheritParams plot_pulse_temperatures
#' @return A tibble with one row per pulse and thermistor: `datetime` (the
#'   pulse's first reading), `pulse_id`, `thermistor` (a factor: downstream
#'   outer, downstream inner, upstream outer, upstream inner) and
#'   `temperature_c` (the mean of its readings, `NA` when it has none).
#' @seealso [plot_pulse_temperatures()]
#' @export
#'
#' @examples
#' head(pulse_temperatures(example_heat_pulse))
pulse_temperatures <- function(x) {
  m <- if (inherits(x, "sapflow")) {
    x$pulses$measurements
  } else if (inherits(x, "heat_pulse_data")) {
    x$measurements
  }
  if (is.null(m) || !all(c("datetime", "pulse_id", "do", "di", "uo", "ui") %in% names(m))) {
    stop("`x` must be raw heat pulse data from read_heat_pulse(), or a sapflow ",
         "object with raw temperature traces.", call. = FALSE)
  }
  m <- m[!is.na(m$pulse_id), , drop = FALSE]
  sensors <- c(do = "Downstream outer", di = "Downstream inner",
               uo = "Upstream outer", ui = "Upstream inner")
  temps <- as.matrix(m[, names(sensors)])
  # rowsum() sorts its groups, so the pulse times are taken in the same order.
  sums <- rowsum(temps, m$pulse_id, na.rm = TRUE)
  counts <- rowsum(1 * !is.na(temps), m$pulse_id)
  means <- sums / counts
  means[counts == 0] <- NA_real_
  ids <- as.integer(rownames(sums))
  first <- !duplicated(m$pulse_id)
  start <- m$datetime[first][match(ids, m$pulse_id[first])]
  tibble::tibble(
    datetime = rep(start, times = 4L),
    pulse_id = rep(ids, times = 4L),
    thermistor = factor(rep(unname(sensors), each = length(ids)),
                        levels = unname(sensors)),
    temperature_c = as.vector(means)
  )
}

#' Plot a single heat-pulse temperature trace
#'
#' Displays the temperature rise (degrees C) above the pre-pulse baseline for
#' the downstream and upstream thermistors at the outer and inner radial
#' positions. The pre-pulse baseline period is shaded grey and the heat pulse
#' light red, from 0 s for the pulse duration (the probe's, or the one the
#' logger file recorded). After [calc_velocity()] the Heat Ratio Method (HRM)
#' averaging window is shaded too, and the peak rise on each thermistor is
#' marked: the downstream peak, used by MHR and Tmax, and the upstream peak,
#' used by MHR. With Savitzky-Golay smoothing, the peaks of the smoothed
#' trace used by the `_SG` methods are marked with open circles.
#'
#' @param x A `sapflow` object containing raw temperature traces in `x$pulses`.
#' @param pulse_id Optional scalar identifier of the pulse to plot. When `NULL`
#'   (default), plots the median pulse identifier present in the dataset.
#'
#' @return A ggplot object.
#'
#' @seealso [plot_data()], [plot_velocity()].
#'
#' @export
#' @examples
#' # A synthetic 150 s trace: 30 s before the pulse, then the temperature rise.
#' t_s <- 0:149
#' post <- pmax(0, t_s - 30)
#' rise_d <- ifelse(post > 0, 1.2 * (post / 60) * exp(1 - post / 60), 0)
#' rise_u <- ifelse(post > 0, 0.8 * (post / 60) * exp(1 - post / 60), 0)
#' traces <- data.frame(
#'   datetime = as.POSIXct("2024-10-01 00:00", tz = "UTC") + t_s,
#'   pulse_id = 1L,
#'   do = 20 + rise_d, di = 20 + 0.9 * rise_d,
#'   uo = 20 + rise_u, ui = 20 + 0.9 * rise_u
#' )
#' x <- sapflow(pulses = traces, site = list(tz = "UTC"))
#' plot_pulse(x)
plot_pulse <- function(x, pulse_id = NULL) {
  df <- pulse_plot_data(x, pulse_id = pulse_id)
  pid <- attr(df, "pulse_id")
  windows <- attr(df, "windows")
  markers <- attr(df, "markers")

  p <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = time_s, y = rise_c, colour = direction)
  ) +
    ggplot2::geom_rect(
      data = windows,
      ggplot2::aes(xmin = start_s, xmax = end_s, ymin = -Inf, ymax = Inf,
                   fill = window),
      inherit.aes = FALSE,
      alpha = 0.15
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey40",
      na.rm = TRUE
    ) +
    ggplot2::geom_line(na.rm = TRUE)

  if (nrow(markers) > 0L) {
    markers$peak <- ifelse(markers$smoothing == "sg", "Smoothed (SG)", "Raw trace")
    p <- p +
      ggplot2::geom_segment(
        data = markers,
        ggplot2::aes(x = time_s, xend = time_s, y = 0, yend = rise_c,
                     colour = direction),
        linetype = "dotted",
        na.rm = TRUE
      ) +
      ggplot2::geom_point(
        data = markers,
        ggplot2::aes(x = time_s, y = rise_c, colour = direction, shape = peak),
        size = 2,
        na.rm = TRUE
      ) +
      ggplot2::scale_shape_manual(
        values = c("Raw trace" = 16, "Smoothed (SG)" = 1),
        guide = if (any(markers$smoothing == "sg")) "legend" else "none"
      )
  }

  p +
    ggplot2::facet_grid(sensor_position ~ .) +
    ggplot2::scale_colour_brewer(palette = "Dark2") +
    ggplot2::scale_fill_manual(
      values = c("Pre-pulse baseline" = "grey50", "Heat pulse" = "#E31A1C",
                 "HRM" = "#1F78B4"),
      breaks = c("Pre-pulse baseline", "Heat pulse", "HRM")
    ) +
    ggplot2::labs(
      title = sprintf("Heat pulse %s", as.character(pid)),
      subtitle = "Temperature rise above the pre-pulse baseline",
      x = "Time since heat pulse (s)",
      y = "Temperature rise (\u00b0C)",
      colour = "Direction",
      fill = NULL,
      shape = "Peak"
    ) +
    ggplot2::theme_classic()
}

#' Plot zero-flow diagnostic series and anchors
#'
#' Visualises the reference heat velocity series (cm/hr) alongside identified
#' zero-flow anchor points and segment break dates so ecophysiologists can
#' verify baseline drift and sensor step changes before spacing correction.
#'
#' @param x A `sapflow` object processed with [find_zero_flow()].
#'
#' @return A ggplot object.
#'
#' @seealso [plot_data()], [plot_corrections()], [plot_velocity()].
#'
#' @export
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-01 00:00", tz = "UTC") +
#'     rep(0:143, 2) * 1800,
#'   pulse_id = rep(1:144, 2),
#'   method = "HRM",
#'   sensor_position = rep(c("outer", "inner"), each = 144),
#'   vh_raw_cm_hr = rep(
#'     -0.3 + 6 * pmax(0, sin(((0:143) %% 48 - 12) / 48 * 2 * pi)),
#'     2
#'   )
#' )
#' x <- sapflow(velocity = vh, site = list(tz = "UTC"))
#' x <- find_zero_flow(x, sources = "velocity", min_segment_days = 1)
#' plot_zero_flow(x)
plot_zero_flow <- function(x) {
  zf <- zero_flow_plot_data(x)
  series <- zf$series
  anchors <- zf$anchors
  breaks <- zf$breaks

  ref <- x$zero_flow$reference
  ref_method <- if (!is.null(ref$method)) {
    ref$method
  } else {
    config_value(x, "zero_flow.reference_method")
  }
  ref_sensor <- if (!is.null(ref$sensor_position)) {
    ref$sensor_position
  } else {
    config_value(x, "zero_flow.reference_sensor")
  }

  tz <- x$tree$site$tz
  if (is.null(tz) || !is.character(tz) || length(tz) != 1L || !nzchar(tz)) {
    tz <- attr(series$datetime, "tzone")
    if (is.null(tz) || !nzchar(tz)) {
      tz <- "UTC"
    }
  }

  subtitle <- sprintf(
    "%s %s velocity with zero-flow anchors (points) and segment breaks (dashed)",
    ref_method,
    ref_sensor
  )

  p <- ggplot2::ggplot(
    series,
    ggplot2::aes(x = datetime, y = value)
  ) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey30", na.rm = TRUE) +
    ggplot2::geom_line(colour = "grey50", na.rm = TRUE)

  if (!is.null(breaks) && length(breaks) > 0L) {
    valid_breaks <- breaks[!is.na(breaks)]
    if (length(valid_breaks) > 0L) {
      break_times <- as.POSIXct(
        paste(format(valid_breaks, "%Y-%m-%d"), "00:00:00"),
        format = "%Y-%m-%d %H:%M:%S",
        tz = tz
      )
      p <- p +
        ggplot2::geom_vline(
          xintercept = break_times,
          linetype = "dashed",
          colour = "grey30",
          na.rm = TRUE
        )
    }
  }

  if (!is.null(anchors) && nrow(anchors) > 0L) {
    p <- p +
      ggplot2::geom_point(
        data = anchors,
        ggplot2::aes(x = timestamp, y = vh_value),
        colour = "red",
        na.rm = TRUE
      )
  }

  p +
    ggplot2::labs(
      title = "Zero-flow periods",
      subtitle = subtitle,
      x = NULL,
      y = "Heat velocity (cm/hr)"
    ) +
    ggplot2::theme_classic()
}

#' Plot heat velocity across correction stages
#'
#' Overlays heat velocity (cm/hr) after each sequential correction step (raw,
#' gap-filled, spacing corrected, wound corrected, calibrated, and sDMA) for a
#' chosen method, faceted by radial sensor position.
#'
#' @param x A `sapflow` object.
#' @param method Character string naming the heat pulse calculation method to
#'   display. Defaults to `"HRM"`.
#' @param sensors Optional character vector of radial sensor positions
#'   (`"outer"`, `"inner"`). `NULL` includes all positions.
#' @param stages Optional character vector of correction stages to show, by
#'   their names in the legend (`"Raw"`, `"Gap-filled"`, `"Spacing corrected"`,
#'   `"Wound corrected"`, `"Calibrated"`, `"sDMA"`). `NULL` shows every stage
#'   the object has.
#'
#' @return A ggplot object.
#'
#' @seealso [plot_data()], [plot_velocity()], [plot_zero_flow()].
#'
#' @export
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-01 00:00", tz = "UTC") +
#'     rep(0:143, 2) * 1800,
#'   pulse_id = rep(1:144, 2),
#'   method = "HRM",
#'   sensor_position = rep(c("outer", "inner"), each = 144),
#'   vh_raw_cm_hr = rep(
#'     -0.3 + 6 * pmax(0, sin(((0:143) %% 48 - 12) / 48 * 2 * pi)),
#'     2
#'   )
#' )
#' x <- sapflow(velocity = vh, site = list(tz = "UTC"))
#' x <- find_zero_flow(x, sources = "velocity", min_segment_days = 1)
#' x <- correct_spacing(x, model = "gradient", math = "linear")
#' plot_corrections(x)
#' plot_corrections(x, stages = "Spacing corrected", sensors = "outer")
plot_corrections <- function(x, method = "HRM", sensors = NULL, stages = NULL) {
  df <- corrections_plot_data(x, method = method, sensors = sensors)
  if (!is.null(stages)) {
    if (!is.character(stages) || length(stages) == 0L || anyNA(stages)) {
      stop("'stages' must be a character vector of stage names.", call. = FALSE)
    }
    present <- unique(as.character(df$stage))
    if (!any(stages %in% present)) {
      stop("None of the stages ", paste0("\"", stages, "\"", collapse = ", "),
           " are in the object. Stages available: ",
           paste(present, collapse = ", "), ".", call. = FALSE)
    }
    df <- df[as.character(df$stage) %in% stages, , drop = FALSE]
    if (is.factor(df$stage)) df$stage <- droplevels(df$stage)
  }

  ggplot2::ggplot(
    df,
    ggplot2::aes(x = datetime, y = value, colour = stage)
  ) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::facet_grid(sensor_position ~ .) +
    ggplot2::scale_colour_brewer(palette = "Dark2") +
    ggplot2::labs(
      title = "Corrections",
      subtitle = sprintf("%s velocity after each correction step", method),
      x = NULL,
      y = "Heat velocity (cm/hr)",
      colour = "Stage"
    ) +
    ggplot2::theme_classic()
}

#' Plot cross-method calibration fits
#'
#' Plots paired heat velocities (cm/hr) of the primary method (HRM) against
#' each calibrated secondary method across the calibration window, overlaid with
#' a 1:1 reference line and the fitted linear or quadratic calibration curve.
#' Panels whose fit is not marked as calibrated are omitted.
#'
#' @param x A `sapflow` object processed with [calibrate_methods()].
#' @param methods Optional secondary methods to show (for example `"MHR"`).
#'   `NULL` shows every calibrated method.
#'
#' @return A ggplot object.
#'
#' @seealso [plot_data()], [plot_corrections()], [plot_velocity()].
#'
#' @export
#' @examples
#' set.seed(1)
#' n <- 200L
#' times <- as.POSIXct("2024-01-01 00:00", tz = "UTC") + (seq_len(n) - 1) * 1800
#' mhr <- seq(0, 30, length.out = n)
#' vh <- data.frame(
#'   datetime = rep(times, 2), pulse_id = rep(seq_len(n), 2),
#'   method = rep(c("HRM", "MHR"), each = n), sensor_position = "outer",
#'   vh_raw_cm_hr = c(0.2 + 0.9 * mhr + stats::rnorm(n, sd = 0.2), mhr)
#' )
#' x <- sapflow(velocity = vh, probe = "symmetrical", wood = "eucalyptus",
#'              site = list(tz = "UTC"))
#' x <- calibrate_methods(x, threshold = 20, min_points = 20)
#' plot_calibration(x)
plot_calibration <- function(x, methods = NULL) {
  df <- calibration_plot_data(x)
  fits <- attr(df, "fits")
  if (is.null(fits) || nrow(fits) == 0L) {
    stop("No calibration fits available to plot.", call. = FALSE)
  }

  cal_fits <- fits[!is.na(fits$calibrated) & fits$calibrated, , drop = FALSE]
  if (nrow(cal_fits) == 0L) {
    stop("No calibrated methods available to plot.", call. = FALSE)
  }
  if (!is.null(methods)) {
    cal_fits <- cal_fits[cal_fits$method %in% methods, , drop = FALSE]
    if (nrow(cal_fits) == 0L) {
      stop("None of `methods` was calibrated. Calibrated: ",
           paste(unique(fits$method[fits$calibrated %in% TRUE]), collapse = ", "), ".",
           call. = FALSE)
    }
  }

  cal_keys <- paste(cal_fits$sensor_position, cal_fits$method, sep = "\r")
  df_keys <- paste(df$sensor_position, df$method, sep = "\r")
  df <- df[df_keys %in% cal_keys, , drop = FALSE]

  line_parts <- list()
  for (i in seq_len(nrow(cal_fits))) {
    s <- cal_fits$sensor_position[i]
    m <- cal_fits$method[i]
    panel_df <- df[df$sensor_position == s & df$method == m, , drop = FALSE]
    sec_vals <- panel_df$secondary[is.finite(panel_df$secondary)]
    if (length(sec_vals) == 0L) {
      next
    }
    x_grid <- seq(min(sec_vals), max(sec_vals), length.out = 100L)
    y_fit <- cal_fits$intercept[i] + cal_fits$slope[i] * x_grid
    quad <- cal_fits$quadratic[i]
    if (!is.na(quad)) {
      y_fit <- y_fit + quad * x_grid^2
    }
    line_parts[[length(line_parts) + 1L]] <- data.frame(
      sensor_position = rep(s, length(x_grid)),
      method = rep(m, length(x_grid)),
      secondary = x_grid,
      primary = y_fit,
      stringsAsFactors = FALSE
    )
  }

  fit_lines <- if (length(line_parts) > 0L) {
    tibble::as_tibble(do.call(rbind, line_parts))
  } else {
    tibble::tibble(
      sensor_position = character(0L),
      method = character(0L),
      secondary = numeric(0L),
      primary = numeric(0L)
    )
  }

  subtitle <- paste0(
    "Corrected HRM against each secondary method in the calibration window, ",
    "with the fitted calibration"
  )

  p <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = secondary, y = primary)
  ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed",
      colour = "grey50",
      na.rm = TRUE
    ) +
    ggplot2::geom_point(alpha = 0.5, colour = "grey40", na.rm = TRUE)

  if (nrow(fit_lines) > 0L) {
    p <- p +
      ggplot2::geom_line(
        data = fit_lines,
        ggplot2::aes(x = secondary, y = primary),
        colour = "#1B9E77",
        na.rm = TRUE
      )
  }

  p +
    ggplot2::facet_wrap(~ sensor_position + method, scales = "free") +
    ggplot2::labs(
      title = "Method calibration",
      subtitle = subtitle,
      x = "Secondary method (cm/hr)",
      y = "HRM (cm/hr)"
    ) +
    ggplot2::theme_classic()
}

#' Plot sap flux density or scaled tree sap flow
#'
#' Visualises sap flux at the requested scaling level: daily total tree sap
#' flow (L/day), hourly tree sap flow (L/hr), instantaneous tree sap flow
#' (L/hr), or sap flux density (cm3/cm2/hr) by radial sensor position.
#'
#' @param x A `sapflow` object with flux outputs computed via
#'   [calc_flux_density()], [integrate_flux()], or [aggregate_flux()].
#' @param level Character string specifying the scaling level to plot: one of
#'   `"daily"` (default), `"hourly"`, `"tree"`, `"density"`, or
#'   `"cumulative"` (running total of the daily totals, in litres; a day with
#'   no total adds nothing).
#' @param methods Optional character vector of velocity methods to include
#'   (for example `"HRM"`, `"sDMA"`). `NULL` includes all methods.
#' @param sensors For `level = "density"`, an optional character vector of
#'   radial sensor positions (`"outer"`, `"inner"`). `NULL` includes all
#'   positions. The other levels are whole-tree totals and ignore it.
#'
#' @return A ggplot object.
#'
#' @seealso [plot_data()], [plot_velocity()].
#'
#' @export
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-01 00:00", tz = "UTC") +
#'     rep(0:143, 2) * 1800,
#'   pulse_id = rep(1:144, 2),
#'   method = "HRM",
#'   sensor_position = rep(c("outer", "inner"), each = 144),
#'   vh_raw_cm_hr = rep(5 * pmax(0, sin(((0:143) %% 48 - 12) / 48 * 2 * pi)), 2)
#' )
#' wood <- system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
#' x <- sapflow(velocity = vh, probe = "symmetrical", wood = wood,
#'              site = list(tz = "UTC"))
#' x <- aggregate_flux(integrate_flux(calc_flux_density(x)))
#' plot_flux(x, level = "daily")
#' plot_flux(x, level = "tree")
#' plot_flux(x, level = "cumulative")
#' plot_flux(x, level = "density", sensors = "outer")
plot_flux <- function(x, level = c("daily", "hourly", "tree", "density", "cumulative"),
                      methods = NULL, sensors = NULL) {
  level <- match.arg(level)
  df <- flux_plot_data(x, level = level)
  if (!is.null(methods)) {
    if (!is.character(methods) || length(methods) == 0L || anyNA(methods)) {
      stop("'methods' must be a character vector of method names.", call. = FALSE)
    }
    df <- df[as.character(df$method) %in% methods, , drop = FALSE]
  }
  if (!is.null(sensors) && level == "density") {
    if (!is.character(sensors) || length(sensors) == 0L || anyNA(sensors)) {
      stop("'sensors' must be a character vector of sensor positions.", call. = FALSE)
    }
    df <- df[as.character(df$sensor_position) %in% sensors, , drop = FALSE]
  }
  if (nrow(df) == 0L) {
    stop("No ", level, " flux rows match the methods and sensors chosen.", call. = FALSE)
  }

  if (level == "cumulative") {
    return(
      ggplot2::ggplot(
        df,
        ggplot2::aes(x = date, y = q_cumulative_l, colour = method)
      ) +
        ggplot2::geom_line(na.rm = TRUE) +
        ggplot2::scale_colour_brewer(palette = "Dark2") +
        ggplot2::labs(
          title = "Cumulative sap flow",
          subtitle = "Running total of daily tree sap flow per method",
          x = NULL,
          y = "Sap flow (L)",
          colour = "Method"
        ) +
        ggplot2::theme_classic()
    )
  }

  if (level == "daily") {
    return(
      ggplot2::ggplot(
        df,
        ggplot2::aes(x = date, y = q_total_l, fill = method)
      ) +
        ggplot2::geom_col(position = "dodge", na.rm = TRUE) +
        ggplot2::scale_fill_brewer(palette = "Dark2") +
        ggplot2::labs(
          title = "Sap flow",
          subtitle = "Daily tree sap flow per method",
          x = NULL,
          y = "Sap flow (L/day)",
          fill = "Method"
        ) +
        ggplot2::theme_classic()
    )
  }

  if (level == "hourly") {
    return(
      ggplot2::ggplot(
        df,
        ggplot2::aes(x = hour, y = q_total_l, colour = method)
      ) +
        ggplot2::geom_line(na.rm = TRUE) +
        ggplot2::scale_colour_brewer(palette = "Dark2") +
        ggplot2::labs(
          title = "Sap flow",
          subtitle = "Hourly tree sap flow per method",
          x = NULL,
          y = "Sap flow (L/hr)",
          colour = "Method"
        ) +
        ggplot2::theme_classic()
    )
  }

  if (level == "tree") {
    return(
      ggplot2::ggplot(
        df,
        ggplot2::aes(x = datetime, y = q_total_l_hr, colour = method)
      ) +
        ggplot2::geom_line(na.rm = TRUE) +
        ggplot2::scale_colour_brewer(palette = "Dark2") +
        ggplot2::labs(
          title = "Sap flow",
          subtitle = "Tree sap flow per method",
          x = NULL,
          y = "Sap flow (L/hr)",
          colour = "Method"
        ) +
        ggplot2::theme_classic()
    )
  }

  y_lab <- "Sap flux density (cm\u00b3 cm\u207b\u00b2 hr\u207b\u00b9)"
  ggplot2::ggplot(
    df,
    ggplot2::aes(x = datetime, y = jv_cm3_cm2_hr, colour = method)
  ) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::facet_grid(sensor_position ~ .) +
    ggplot2::scale_colour_brewer(palette = "Dark2") +
    ggplot2::labs(
      title = "Sap flux density",
      subtitle = "Sap flux density by sensor position per method",
      x = NULL,
      y = plotmath_label(y_lab),
      colour = "Method"
    ) +
    ggplot2::theme_classic()
}
