# Heat pulse velocity: the first pipeline step.
#
# The temperature ratios and times to peak of every pulse are worked out at
# once, in R/velocity_traces.R, as matrices with one row per pulse; this file
# turns them into velocities. The maths matches the legacy 0.9.3 kernel. The
# wrapper reads its settings from the sapflow object, writes the velocity
# schema, flags with OK/WARNING/SUSPECT/ERROR, gives missing pulses their own
# rows, and records itself for write_script(). Reasoning:
# knowledge_docs/function_reasoning/20261215_velocity_matrix_maths_reasoning.md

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
#' Calculates heat velocity (cm/hr) for every pulse with one or more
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
#' Pulses missing from the record are always added as rows with no velocity
#' and the flag `ERROR` (`missing_pulse`), so gaps show in plots and can be
#' filled by [fill_gaps()]. Pulses recovered from a time gap, which have no
#' logger pulse number, get negative `pulse_id`s.
#'
#' [velocity_variants()] calculates every method, baseline and HRM option
#' side by side, to compare them before choosing.
#'
#' For velocities imported from a logger, `calc_velocity()` instead
#' recalculates HRM and MHR from the stored temperature ratio, for example
#' with a measured thermal diffusivity `k`. The imported values are kept so
#' undoing this step restores them. Without this step the velocities keep the
#' logger's diffusivity, and the first step after [sapflow()] warns if that is
#' more than 1% from the tree's (`thermal_diffusivity.logger_tolerance_percent`).
#'
#' Calculating from raw traces reports its progress through the progressr
#' package. Nothing is shown unless you ask for it, for example by wrapping
#' the call in `progressr::with_progress()`.
#'
#' @param x A `sapflow` object.
#' @param methods Methods to calculate (see Details).
#' @param baseline Pre-pulse baseline: `"mean_30s"` (mean of the 30 s before
#'   the pulse), `"mean_3s"` (last 3 s) or `"slope_intercept"` (linear trend
#'   projected to the pulse). Default from the `baseline.method` setting
#'   (`"mean_30s"`).
#' @param hrm_averaging How the HRM ratio is formed over the window:
#'   `"ratio_of_means"` (mean downstream rise over mean upstream rise, the ICT
#'   International / Sap Flow Tool convention) or `"mean_of_ratios"` (the
#'   ratio at each sample, averaged; Burgess et al. 2001). Default from the
#'   `hrm.averaging` setting (`"mean_of_ratios"`). Raw traces only.
#' @param hrm_timing Where the HRM window (`hrm.start_seconds` to
#'   `hrm.end_seconds`, 60 to 100 s) is counted from: `"pulse_end"`, the end of
#'   the heat pulse (ICT International / Sap Flow Tool), so it starts the
#'   probe's `heat_pulse_duration_s` later; or `"pulse_start"`, the start of the
#'   pulse. Default from the `hrm.timing` setting (`"pulse_end"`). Raw traces
#'   only.
#' @param smoothing `"none"` or `"sg"` (Savitzky-Golay). Default from the
#'   `smoothing.method` setting (`"none"`). Raw traces only.
#' @param sg_window Smoothing window, s; converted to an odd number of samples
#'   at the logger's sampling interval. Default from the
#'   `smoothing.sg_window_s` setting (11).
#' @param sg_order Polynomial order of the smoothing. Default from the
#'   `smoothing.sg_order` setting (3).
#' @param k Thermal diffusivity of the sapwood, cm^2/s. Default from the
#'   tree settings: the value given there, else the one calculated from the
#'   wood sample, else 0.0025. Imported velocities need `k` or tree settings.
#' @param probe_spacing Distance between heater and temperature needles, cm.
#'   Default from the probe settings; for imported velocities, the
#'   spacing the logger used.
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
#' @seealso [sapflow()], [flag_quality()], [velocity_variants()]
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
                          k = NULL, probe_spacing = NULL) {
  x <- begin_step(x, "calc_velocity")
  args <- list(methods = methods, baseline = baseline,
               hrm_averaging = hrm_averaging, hrm_timing = hrm_timing,
               smoothing = smoothing,
               sg_window = sg_window, sg_order = sg_order, k = k,
               probe_spacing = probe_spacing)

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
    sg <- if (smoothing == "sg") sg_parameters(x, sg_window, sg_order)
    x <- calc_velocity_from_pulses(x, methods = methods, baseline = baseline,
                                   k = k, probe_spacing = probe_spacing,
                                   sg = sg,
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
#' @return List with `k` (cm^2/s), `probe_spacing` (cm) and
#'   `heat_pulse_duration` (s).
#' @keywords internal
#' @noRd
velocity_parameters <- function(x, k = NULL, probe_spacing = NULL) {
  k <- k %||% x$tree$settings$derived$thermal_diffusivity_cm2_s
  if (is.null(k)) {
    stop("Thermal diffusivity is unknown: supply `tree` to sapflow() or ",
         "give `k` (cm^2/s).", call. = FALSE)
  }
  probe_spacing <- probe_spacing %||% probe_spacing_cm(x$tree$probe)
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
       heat_pulse_duration = x$tree$probe$heat_pulse_duration_s %||%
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
    x$tree$probe$heat_pulse_duration_s %||%
    x$tree$device$heat_pulse_duration %||% 2
}

#' Savitzky-Golay settings of an analysis
#'
#' @param x A `sapflow` object.
#' @param sg_window,sg_order Overrides, or `NULL`.
#' @return List with `window_s` and `order`.
#' @keywords internal
#' @noRd
sg_parameters <- function(x, sg_window = NULL, sg_order = NULL) {
  window_s <- sg_window %||% config_value(x, "smoothing.sg_window_s",
                                          default = get_analysis_param("smoothing.sg_window_s"))
  order <- sg_order %||% config_value(x, "smoothing.sg_order",
                                      default = get_analysis_param("smoothing.sg_order"))
  list(window_s = window_s, order = order)
}

#' Velocity from a temperature ratio
#'
#' Vh = (k / x) ln(ratio) * 3600, where the ratio is finite and positive.
#'
#' @param ratio Temperature ratios.
#' @param k Thermal diffusivity, cm^2/s.
#' @param x Probe spacing, cm.
#' @return Velocities, cm/hr.
#' @keywords internal
#' @noRd
ratio_velocity <- function(ratio, k, x) {
  out <- rep(NA_real_, length(ratio))
  ok <- is.finite(ratio) & ratio > 0
  out[ok] <- k / x * log(ratio[ok]) * 3600
  out
}

#' Heat pulse settings an analysis reads its traces with
#'
#' @param x A `sapflow` object.
#' @return List with `pre_pulse`, `short_window`, `hrm_start` and `hrm_end`,
#'   in seconds.
#' @keywords internal
#' @noRd
trace_settings <- function(x) {
  list(pre_pulse = config_value(x, "pulse.pre_pulse_seconds"),
       short_window = config_value(x, "baseline.short_window_seconds",
                                  default = get_analysis_param("baseline.short_window_seconds")),
       hrm_start = config_value(x, "hrm.start_seconds"),
       hrm_end = config_value(x, "hrm.end_seconds"))
}

#' Velocity rows from the ratios and times to peak
#'
#' @param q Ratios and times from `trace_quantities()`, two rows per pulse.
#' @param traces The pulses, from `pulse_traces()`.
#' @param methods Methods, smoothed ones (`_SG`) included.
#' @param vp Velocity parameters (`k`, `probe_spacing`,
#'   `heat_pulse_duration`).
#' @param smoothed Whether the times to peak recorded for every row
#'   (`tm_down_sec`, `tm_up_sec`) come from the smoothed traces.
#' @return Velocity tibble, one block of rows per method, each in pulse order
#'   with outer before inner.
#' @keywords internal
#' @noRd
velocity_from_quantities <- function(q, traces, methods, vp, smoothed) {
  k <- vp$k
  spacing <- vp$probe_spacing
  t0 <- vp$heat_pulse_duration
  none <- rep(NA_real_, nrow(q))
  fine <- if (smoothed) "_sg" else ""

  block <- function(method, vh, temp_ratio = none, hrm_start = none,
                    hrm_end = none, mhr_up = none, mhr_down = none,
                    tmax = none) {
    tibble::tibble(
      datetime = traces$datetime[q$pulse],
      pulse_id = traces$pulse_id[q$pulse],
      method = rep(method, nrow(q)),
      sensor_position = q$sensor_position,
      vh_raw_cm_hr = vh,
      temp_ratio = temp_ratio,
      prepulse_temp_c = q$prepulse_temp,
      hrm_window_start_sec = hrm_start,
      hrm_window_end_sec = hrm_end,
      mhr_upstream_peak_sec = mhr_up,
      mhr_downstream_peak_sec = mhr_down,
      tmax_peak_time_sec = tmax,
      tm_down_sec = q[[paste0("tm_down_fine", fine)]],
      tm_up_sec = q[[paste0("tm_up_fine", fine)]]
    )
  }
  # MHR's peak times are kept only where the ratio could be formed.
  mhr_block <- function(method, suffix) {
    ratio <- q[[paste0("mhr_ratio", suffix)]]
    valid <- !is.na(ratio)
    block(method, ratio_velocity(ratio, k, spacing), temp_ratio = ratio,
          mhr_up = ifelse(valid, q[[paste0("tm_up", suffix)]], NA_real_),
          mhr_down = ifelse(valid, q[[paste0("tm_down", suffix)]], NA_real_))
  }

  blocks <- lapply(methods, function(method) {
    switch(method,
      HRM = block("HRM", ratio_velocity(q$hrm_ratio, k, spacing),
                  temp_ratio = q$hrm_ratio, hrm_start = q$hrm_window_start,
                  hrm_end = q$hrm_window_end),
      MHR = mhr_block("MHR", ""),
      MHR_SG = mhr_block("MHR_SG", "_sg"),
      Tmax_Coh = block("Tmax_Coh", tmax_coh_velocity(q$tm_down, k, spacing),
                       tmax = q$tm_down),
      Tmax_Klu = block("Tmax_Klu", tmax_klu_velocity(q$tm_down, k, spacing, t0),
                       tmax = q$tm_down),
      Tmax_Coh_SG = block("Tmax_Coh_SG",
                          tmax_coh_velocity(q$tm_down_fine_sg, k, spacing),
                          tmax = q$tm_down_fine_sg),
      Tmax_Klu_SG = block("Tmax_Klu_SG",
                          tmax_klu_velocity(q$tm_down_fine_sg, k, spacing, t0),
                          tmax = q$tm_down_fine_sg)
    )
  })
  dplyr::bind_rows(blocks)
}

#' Calculate velocities from raw temperature traces
#'
#' @inheritParams calc_velocity
#' @param sg Savitzky-Golay settings when smoothing, else `NULL`.
#' @return `x` with a new velocity table and flags.
#' @keywords internal
#' @noRd
calc_velocity_from_pulses <- function(x, methods, baseline, k, probe_spacing,
                                      sg = NULL,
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
  set <- trace_settings(x)

  # Progress through progressr: silent unless the caller turns it on, for
  # example with progressr::with_progress() (the app shows it as a bar).
  report <- progressr::progressor(steps = 3L)
  report(amount = 0, message = "Reading the temperature traces")
  traces <- pulse_traces(x$pulses$measurements, set$pre_pulse, set$short_window)
  report(message = "Calculating velocities")
  q <- trace_quantities(traces, baseline, hrm_averaging, hrm_timing,
                        set$hrm_start, set$hrm_end, vp$heat_pulse_duration, sg)
  report(message = "Calculating velocities")

  methods_sg <- if (is.null(sg)) character() else
    paste0(intersect(methods, c("MHR", "Tmax_Coh", "Tmax_Klu")), "_SG")
  methods <- c(methods, methods_sg)
  velocity <- velocity_from_quantities(q, traces, methods, vp,
                                       smoothed = !is.null(sg))

  failed <- traces$pulse_id[traces$failed]
  missing <- list(
    failed = pulse_time_table(failed, as.numeric(traces$datetime[traces$failed])),
    logged = logged_missing_pulses(x$pulses$diagnostics),
    gaps = NULL
  )
  known <- c(velocity$datetime, missing$logged$datetime, missing$failed$datetime)
  gaps <- find_pulse_gaps(known, config_value(x, "quality_calculation.max_gap_to_fill_hours"))
  missing$gaps <- gaps$missing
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
  x$tree$pulse_gaps <- gaps$report

  x <- flag_velocity_calculation(x, missing_keys = placeholder)
  report(message = "Calculating velocities")
  if (length(failed) > 0) {
    warning(length(failed), " pulse(s) could not be processed and are flagged ",
            "ERROR (pulse_failed).", call. = FALSE)
  }
  x
}

#' Every velocity variant, side by side
#'
#' Calculates heat velocity from the raw traces with every method, pre-pulse
#' baseline, HRM averaging and HRM window timing. Use it to see how much these
#' choices matter for your data before choosing them in [calc_velocity()].
#' Nothing in `x` changes.
#'
#' @details
#' The `variant` column names each variant in words. HRM's averaging is
#' "HRM (Burgess)" for the mean of the ratios (Burgess et al. 2001) and
#' "HRM (ICT)" for the ratio of the mean rises (ICT International's Sap Flow
#' Tool); its window is counted "from start of pulse (Burgess)" or "from end
#' of pulse (ICT)".
#'
#' The Tmax methods do not depend on the baseline (it shifts a trace without
#' moving its peak), so they are calculated once, with `baseline` `NA`.
#' `hrm_averaging` and `hrm_timing` are `NA` for every method but HRM.
#' Smoothed methods (`"MHR_SG"`, `"Tmax_Coh_SG"`, `"Tmax_Klu_SG"`) use the
#' `smoothing.sg_window_s` (11 s) and `smoothing.sg_order` (3) settings.
#'
#' @param x A `sapflow` object with raw temperature traces.
#' @param methods Methods to include: any of `"HRM"`, `"MHR"`, `"Tmax_Coh"`,
#'   `"Tmax_Klu"`, `"MHR_SG"`, `"Tmax_Coh_SG"` and `"Tmax_Klu_SG"`.
#' @param k,probe_spacing Thermal diffusivity (cm^2/s) and probe
#'   spacing (cm). Default: those `calc_velocity()` used, else as in
#'   [calc_velocity()].
#'
#' @return A tibble with one row per pulse, sensor and variant: `datetime`,
#'   `pulse_id`, `sensor_position`, `method`, `baseline`, `hrm_averaging`,
#'   `hrm_timing`, `variant` (the variant in words), `in_use` (`TRUE` for the
#'   variants the analysis's velocity table holds) and `vh_cm_hr` (uncorrected
#'   heat velocity). Pulses that could not be processed are left out.
#' @seealso [calc_velocity()]
#' @export
#'
#' @examples
#' x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical")
#' v <- velocity_variants(x, methods = "HRM", k = 0.0025)
#' table(v$baseline, v$hrm_timing)
velocity_variants <- function(x, methods = c("HRM", "MHR", "Tmax_Coh", "Tmax_Klu",
                                             "MHR_SG", "Tmax_Coh_SG", "Tmax_Klu_SG"),
                              k = NULL, probe_spacing = NULL) {
  check_sapflow(x)
  if (!identical(x$capabilities$input_type, "raw")) {
    stop("velocity_variants() needs raw temperature traces; this analysis has ",
         "imported velocities.", call. = FALSE)
  }
  all_methods <- c(velocity_methods(), "MHR_SG", "Tmax_Coh_SG", "Tmax_Klu_SG")
  bad <- setdiff(methods, all_methods)
  if (length(bad) > 0 || length(methods) == 0) {
    stop("Unknown method(s): ", paste(bad, collapse = ", "), ". Choose from: ",
         paste(all_methods, collapse = ", "), ".", call. = FALSE)
  }
  methods <- intersect(all_methods, methods)
  used <- x$tree$velocity_parameters
  vp <- velocity_parameters(x, k %||% used$k, probe_spacing %||% used$probe_spacing)
  set <- trace_settings(x)
  traces <- pulse_traces(x$pulses$measurements, set$pre_pulse, set$short_window)

  # One calculation per baseline, averaging and timing that is needed; MHR
  # and Tmax take theirs from the first HRM combination of a baseline.
  baselines <- c("mean_30s", "mean_3s", "slope_intercept")
  hrm <- expand.grid(baseline = baselines,
                     hrm_averaging = c("ratio_of_means", "mean_of_ratios"),
                     hrm_timing = c("pulse_end", "pulse_start"),
                     stringsAsFactors = FALSE)
  smoothed <- any(grepl("_SG$", methods))
  sg <- if (smoothed) sg_parameters(x)
  quantities <- function(baseline, averaging = "ratio_of_means",
                         timing = "pulse_end", with_sg = FALSE) {
    trace_quantities(traces, baseline, averaging, timing, set$hrm_start,
                     set$hrm_end, vp$heat_pulse_duration, if (with_sg) sg)
  }
  variant <- function(q, method, baseline = NA_character_,
                      averaging = NA_character_, timing = NA_character_) {
    v <- velocity_from_quantities(q, traces, method, vp, smoothed = FALSE)
    tibble::tibble(datetime = v$datetime, pulse_id = v$pulse_id,
                   sensor_position = v$sensor_position, method = method,
                   baseline = baseline, hrm_averaging = averaging,
                   hrm_timing = timing, vh_cm_hr = v$vh_raw_cm_hr)
  }

  out <- list()
  if ("HRM" %in% methods) {
    out <- c(out, lapply(seq_len(nrow(hrm)), function(i) {
      g <- hrm[i, ]
      variant(quantities(g$baseline, g$hrm_averaging, g$hrm_timing), "HRM",
              g$baseline, g$hrm_averaging, g$hrm_timing)
    }))
  }
  mhr <- intersect(c("MHR", "MHR_SG"), methods)
  if (length(mhr) > 0) {
    out <- c(out, unlist(lapply(baselines, function(b) {
      q <- quantities(b, with_sg = "MHR_SG" %in% mhr)
      lapply(mhr, function(m) variant(q, m, b))
    }), recursive = FALSE))
  }
  tmax <- intersect(c("Tmax_Coh", "Tmax_Klu", "Tmax_Coh_SG", "Tmax_Klu_SG"), methods)
  if (length(tmax) > 0) {
    q <- quantities("mean_30s", with_sg = any(grepl("_SG$", tmax)))
    out <- c(out, lapply(tmax, function(m) variant(q, m)))
  }
  out <- dplyr::bind_rows(out)
  attr(out$datetime, "tzone") <- x$tree$site$tz
  out$variant <- variant_label(out$method, out$baseline, out$hrm_averaging,
                               out$hrm_timing)
  out$in_use <- variant_in_use(out, used, x$capabilities$methods)
  out[, c("datetime", "pulse_id", "sensor_position", "method", "baseline",
          "hrm_averaging", "hrm_timing", "variant", "in_use", "vh_cm_hr")]
}

#' Velocity variants in words
#'
#' @param method,baseline,averaging,timing Columns of [velocity_variants()].
#' @return Character vector of labels, such as "HRM (ICT), from end of pulse
#'   (ICT), 30 s mean".
#' @keywords internal
#' @noRd
variant_label <- function(method, baseline, averaging, timing) {
  baselines <- c(mean_30s = "30 s mean", mean_3s = "3 s mean",
                 slope_intercept = "fitted line")
  averagings <- c(mean_of_ratios = "HRM (Burgess)", ratio_of_means = "HRM (ICT)")
  timings <- c(pulse_start = "from start of pulse (Burgess)",
               pulse_end = "from end of pulse (ICT)")
  methods <- c(MHR = "MHR", MHR_SG = "MHR, smoothed",
               Tmax_Coh = "Tmax (Cohen)", Tmax_Coh_SG = "Tmax (Cohen), smoothed",
               Tmax_Klu = "Tmax (Kluitenberg)",
               Tmax_Klu_SG = "Tmax (Kluitenberg), smoothed")
  label <- unname(methods[method])
  hrm <- method == "HRM"
  label[hrm] <- paste(averagings[averaging[hrm]], timings[timing[hrm]],
                      baselines[baseline[hrm]], sep = ", ")
  mhr <- !hrm & !is.na(baseline)
  label[mhr] <- paste(label[mhr], baselines[baseline[mhr]], sep = ", ")
  label
}

#' Which variants the analysis's velocity table holds
#'
#' @param v Rows of [velocity_variants()].
#' @param used The analysis's velocity parameters, or `NULL` before
#'   [calc_velocity()].
#' @param methods The analysis's methods.
#' @return Logical vector, one per row.
#' @keywords internal
#' @noRd
variant_in_use <- function(v, used, methods) {
  if (is.null(used)) return(rep(FALSE, nrow(v)))
  same <- function(a, b) is.na(a) | (!is.null(b) & a %in% b)
  v$method %in% methods & same(v$baseline, used$baseline) &
    same(v$hrm_averaging, used$hrm_averaging) & same(v$hrm_timing, used$hrm_timing)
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

#' Warn when imported velocities use a different diffusivity from the tree's
#'
#' Loggers calculate velocities with their own thermal diffusivity, and those
#' values are kept until `calc_velocity()` is run. Says nothing when either
#' value is unknown, or when the tree's is only the default because its file
#' gives neither a value nor a wood sample.
#'
#' @param x A `sapflow` object.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
warn_logger_diffusivity <- function(x) {
  logger_k <- x$tree$device$k
  tree_k <- x$tree$settings$derived$thermal_diffusivity_cm2_s
  source <- x$tree$settings$derived$thermal_diffusivity_source
  if (!identical(x$capabilities$input_type, "velocity") || is.null(tree_k) ||
      identical(source, "default") || length(logger_k) != 1L ||
      !is.finite(logger_k)) {
    return(invisible(NULL))
  }
  difference <- 100 * (logger_k / tree_k - 1)
  tolerance <- config_value(x, "thermal_diffusivity.logger_tolerance_percent")
  if (abs(difference) <= tolerance) return(invisible(NULL))

  v <- x$velocity
  from_ratio <- v$method %in% c("HRM", "MHR")
  methods <- unique(v$method[from_ratio])
  has_ratio <- "temp_ratio" %in% names(v) && any(v$temp_ratio[from_ratio] > 0, na.rm = TRUE)
  show_k <- function(k) format(signif(k, 3), scientific = FALSE)
  warning(
    "The imported velocities use the logger's thermal diffusivity (", show_k(logger_k),
    " cm^2/s), not the tree's (", show_k(tree_k), ").",
    if (length(methods) > 0) {
      sprintf(" The %s velocities are %.*f%% %s than the tree's value gives.",
              paste(methods, collapse = " and "), if (abs(difference) < 10) 1L else 0L,
              abs(difference), if (difference > 0) "higher" else "lower")
    },
    if (has_ratio) {
      " Run calc_velocity() before the other steps to use the tree's value."
    } else {
      " They have no temperature ratios, so calc_velocity() can't recalculate them."
    },
    call. = FALSE
  )
  invisible(NULL)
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
  if (is.null(k) && is.null(x$tree$settings)) {
    stop("Give `k` (cm^2/s) or supply `tree` to sapflow(): recalculating ",
         "imported velocities needs the new thermal diffusivity.", call. = FALSE)
  }
  if (is.null(probe_spacing)) {
    probe_spacing <- x$tree$device$probe_spacing %||%
      probe_spacing_cm(x$tree$probe)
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
