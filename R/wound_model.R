# R/wound_model.R
# Numerical heat pulse model for deriving heat ratio method wound correction
# coefficients at probe spacings without a published table. The model follows
# Swanson & Whitfield (1981) and Burgess et al. (2001): a 2D axial-tangential
# slice of sapwood, a band of zero sap flow along the probe line (the wound),
# and stainless steel needles. The C++ solver is wound_pulse_model_cpp().
# Reasoning: knowledge_docs/function_reasoning/20261206_wound_model_spacing.md

#' Wound model settings
#'
#' Reads the `wound_model` block of the package analysis defaults and applies
#' any overrides.
#'
#' @param overrides Named list of settings to replace.
#' @return Named list.
#' @keywords internal
#' @noRd
wound_model_settings <- function(overrides = list()) {
  utils::modifyList(get_analysis_param("wound_model"), overrides)
}

#' Heat ratio velocity measured by a wounded probe set
#'
#' Runs the numerical model once per imposed heat pulse velocity and returns
#' the velocity the heat ratio method would report, using the Burgess et al.
#' (2001) convention that the coefficient tables were made with: the mean of
#' the per-sample temperature ratios over the window counted from the start of
#' the pulse, then `k / x * log(ratio) * 3600`. (calc_velocity()'s default is
#' the ratio of the mean rises, counted from the end of the pulse.)
#'
#' @param vc_cm_hr Imposed (true) heat pulse velocities, cm/hr.
#' @param wound_cm Wound width, cm.
#' @param spacing_cm Distance from the heater to each sensor needle, cm
#'   (symmetrical probes).
#' @param needle_diameter_cm Needle diameter, cm. 0 models the wound alone.
#' @param pulse_s Heat pulse duration, s.
#' @param window_s HRM window, s after the pulse (start, end).
#' @param settings Model settings from `wound_model_settings()`.
#' @return Numeric vector of measured heat pulse velocities, cm/hr.
#' @keywords internal
#' @noRd
simulate_wound_vh <- function(vc_cm_hr,
                              wound_cm,
                              spacing_cm,
                              needle_diameter_cm = 0.13,
                              pulse_s = 2,
                              window_s = c(60, 100),
                              settings = wound_model_settings()) {
  k <- settings$diffusivity_cm2_s
  kx <- settings$wood_conductivity_x
  wood_c <- kx / k
  ky <- kx / settings$anisotropy
  dx <- settings$dx_cm
  dy <- settings$dy_cm
  t_end <- window_s[2]
  sig_x <- sqrt(2 * k * t_end)
  sig_y <- sqrt(2 * (ky / wood_c) * t_end)
  n_sig <- settings$n_sigma
  times <- seq(window_s[1], window_s[2], by = 1)
  needles <- if (needle_diameter_cm > 0) c(-spacing_cm, spacing_cm) else numeric(0)

  vapply(vc_cm_hr, function(vc) {
    v <- vc / 3600
    x_min <- -dx * ceiling((spacing_cm + max(0, -v) * t_end + n_sig * sig_x) / dx)
    x_max <- dx * ceiling((spacing_cm + max(0, v) * t_end + n_sig * sig_x) / dx)
    y_max <- dy * ceiling(n_sig * sig_y / dy)
    temps <- wound_pulse_model_cpp(
      v, kx, ky, wood_c,
      settings$needle_conductivity, settings$needle_capacity,
      needle_diameter_cm, needles, wound_cm, pulse_s,
      x_min, x_max, y_max, dx, dy, settings$dt_s,
      c(-spacing_cm, spacing_cm), times
    )
    k / spacing_cm * log(mean(temps[, 2] / temps[, 1])) * 3600
  }, numeric(1))
}

#' Fit Burgess wound correction coefficients to modelled velocities
#'
#' Fits `Vc = b Vh + c Vh^2 + d Vh^3` and `Vc = B Vh` through the origin, as
#' Burgess et al. (2001) did for their Tables 1A and 1B.
#'
#' @param vh Measured (wounded) velocities, cm/hr.
#' @param vc Imposed (true) velocities, cm/hr.
#' @return One-row data frame: b, c, d, B_linear, r_squared (linear fit).
#' @keywords internal
#' @noRd
fit_wound_coefficients <- function(vh, vc) {
  poly <- stats::lm(vc ~ 0 + vh + I(vh^2) + I(vh^3))
  lin <- stats::lm(vc ~ 0 + vh)
  data.frame(
    b = unname(stats::coef(poly)[1]),
    c = unname(stats::coef(poly)[2]),
    d = unname(stats::coef(poly)[3]),
    B_linear = unname(stats::coef(lin)[1]),
    r_squared = summary(lin)$r.squared
  )
}

#' Model wound correction coefficients for a probe
#'
#' Runs the package's numerical wound model, the one behind the built-in
#' coefficients for 6.5 to 10 mm needle spacing, for any symmetrical probe,
#' and fits the Burgess et al. (2001) wound correction coefficients. Use it
#' when [correct_wound()] has no coefficients for your needle spacing or
#' needle diameter, then give the result to `correct_wound(coefficients = )`.
#'
#' For each wound width the model imposes a range of true heat pulse
#' velocities on wounded sapwood (a band of zero sap flow along the probe
#' line, stainless steel needles, wood that conducts heat better along the
#' grain than across it), computes the velocity the heat ratio method would
#' report, and fits `Vc = b Vh + c Vh^2 + d Vh^3` and `Vc = B Vh` through the
#' origin. With its default settings the model reproduces the published 5 mm
#' and 6 mm tables to within 2%. See the "Wound correction" section of
#' `vignette("zero-flow-and-corrections")`.
#'
#' The model is slow. At the default settings one run takes about 12 s on one
#' core, and a table takes (number of wound widths) x 9 runs: about 50
#' minutes on one core for the default 28 wound widths with 1.3 mm needles.
#' Use `cores` to run in parallel, and save the result (for example with
#' [utils::write.csv()]) so it only has to be made once.
#'
#' @param spacing Distance from the heater to each sensor needle, mm.
#'   Symmetrical probes only.
#' @param needle_diameter Needle diameter, mm. Needles are modelled as
#'   stainless steel.
#' @param pulse_duration Heat pulse duration, s.
#' @param wound_diameters Wound widths to model, cm (the units of
#'   `correct_wound(wound_diameter = )`), at least the needle diameter. The
#'   default runs from the needle diameter (a wound no wider than the drilled
#'   hole) to 0.40 cm in 0.01 cm steps.
#' @param window The heat ratio method window the coefficients assume, s from
#'   the start of the pulse. Burgess et al. (2001) used 60 to 100 s.
#' @param cores Number of R processes to run the model in. More than 1 needs
#'   sapfluxr to be installed, not just loaded with `devtools::load_all()`.
#' @param model_settings Named list replacing any of the `wound_model`
#'   settings in the package's analysis defaults: the wood and needle thermal
#'   properties, the grid and time steps (`dx_cm`, `dy_cm`, `dt_s`) and the
#'   true velocities fitted (`fit_vc_cm_hr`, at least four). The defaults are
#'   the settings calibrated against the published tables.
#'
#' @return A data frame with one row per wound width: `wound_diameter_cm`,
#'   `b`, `c`, `d`, `B_linear`, and `r_squared` (of the linear fit). It has
#'   the attributes `source`, `spacing_mm`, `needle_diameter_mm`, `pulse_s`
#'   and `window_s`.
#'
#' @references
#' Burgess S.S.O., Adams M.A., Turner N.C., Beverly C.R., Ong C.K., Khan A.A.H.
#'   & Bleby T.M. (2001) An improved heat pulse method to measure low and
#'   reverse rates of sap flow in woody plants. *Tree Physiology* 21, 589-598.
#'   \doi{10.1093/treephys/21.9.589}
#'
#' Swanson R.H. & Whitfield D.W.A. (1981) A numerical analysis of heat pulse
#'   velocity theory and practice. *Journal of Experimental Botany* 32, 221-239.
#'   \doi{10.1093/jxb/32.1.221}
#'
#' @seealso [correct_wound()]
#'
#' @examples
#' \donttest{
#' # A coarse, quick version: two wound widths, a coarse grid and four
#' # velocities. Leave out wound_diameters and model_settings for real use.
#' tbl <- model_wound_coefficients(
#'   spacing = 12, needle_diameter = 2.5, wound_diameters = c(0.30, 0.35),
#'   model_settings = list(dx_cm = 0.04, dy_cm = 0.04, dt_s = 0.4,
#'                         fit_vc_cm_hr = c(5, 10, 20, 40))
#' )
#' tbl
#' }
#'
#' @export
model_wound_coefficients <- function(spacing,
                                     needle_diameter = 1.3,
                                     pulse_duration = 2,
                                     wound_diameters = NULL,
                                     window = c(60, 100),
                                     cores = 1,
                                     model_settings = list()) {
  spacing <- positive_number(spacing, "spacing")
  needle_diameter <- positive_number(needle_diameter, "needle_diameter")
  pulse_duration <- positive_number(pulse_duration, "pulse_duration")
  if (needle_diameter >= spacing) {
    stop("The needles overlap: `needle_diameter` must be less than `spacing`.",
         call. = FALSE)
  }
  if (!is.numeric(window) || length(window) != 2L || anyNA(window) ||
      window[1] <= pulse_duration || window[2] <= window[1]) {
    stop("`window` must be two times (s from the start of the pulse), start then ",
         "end, both after the pulse.", call. = FALSE)
  }
  if (is.null(wound_diameters)) {
    first <- ceiling(round(needle_diameter * 10, 6)) / 100
    if (first > 0.40) {
      stop("Give `wound_diameters`: the default range (the needle diameter to ",
           "0.40 cm) is empty for these needles.", call. = FALSE)
    }
    wound_diameters <- round(seq(first, 0.40, by = 0.01), 2)
  }
  if (!is.numeric(wound_diameters) || length(wound_diameters) < 1L ||
      anyNA(wound_diameters) || any(!is.finite(wound_diameters))) {
    stop("`wound_diameters` must be wound widths in cm.", call. = FALSE)
  }
  wound_diameters <- sort(unique(wound_diameters))
  if (any(wound_diameters < needle_diameter / 10 - 1e-9)) {
    stop("`wound_diameters` must be at least as wide as the needles (",
         needle_diameter / 10, " cm or more).", call. = FALSE)
  }
  if (!is.numeric(cores) || length(cores) != 1L || !is.finite(cores) || cores < 1) {
    stop("`cores` must be a whole number of 1 or more.", call. = FALSE)
  }
  cores <- as.integer(cores)
  if (!is.list(model_settings) ||
      (length(model_settings) > 0L && (is.null(names(model_settings)) ||
                                       any(!nzchar(names(model_settings)))))) {
    stop("`model_settings` must be a named list.", call. = FALSE)
  }
  unknown <- setdiff(names(model_settings), names(wound_model_settings()))
  if (length(unknown) > 0L) {
    stop("Unknown `model_settings`: ", paste(unknown, collapse = ", "), ".", call. = FALSE)
  }
  settings <- wound_model_settings(model_settings)
  vc <- settings$fit_vc_cm_hr
  if (!is.numeric(vc) || length(vc) < 4L || anyNA(vc) || any(vc <= 0)) {
    stop("`fit_vc_cm_hr` must be at least four positive velocities (cm/hr).",
         call. = FALSE)
  }

  jobs <- expand.grid(vc = vc, wound = wound_diameters)
  message(sprintf(
    "Modelling %d runs (%d wound widths x %d velocities) on %d core%s; at the default settings each run takes about 12 s on one core.",
    nrow(jobs), length(wound_diameters), length(vc), cores, if (cores == 1L) "" else "s"
  ))
  job_list <- lapply(seq_len(nrow(jobs)), function(i) {
    list(vc = jobs$vc[i], wound = jobs$wound[i], spacing_cm = spacing / 10,
         needle_diameter_cm = needle_diameter / 10, pulse_s = pulse_duration,
         window_s = window, settings = settings)
  })
  vh <- if (cores > 1L) {
    if (!requireNamespace("parallel", quietly = TRUE)) {
      stop("`cores` above 1 needs the parallel package.", call. = FALSE)
    }
    cl <- parallel::makeCluster(cores)
    on.exit(parallel::stopCluster(cl), add = TRUE)
    parallel::clusterCall(cl, set_lib_paths, .libPaths())
    unlist(parallel::parLapplyLB(cl, job_list, wound_job))
  } else {
    vapply(job_list, wound_job, numeric(1))
  }

  rows <- lapply(wound_diameters, function(w) {
    i <- jobs$wound == w
    cbind(data.frame(wound_diameter_cm = w), fit_wound_coefficients(vh[i], jobs$vc[i]))
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  attr(out, "source") <- "sapfluxr wound model"
  attr(out, "spacing_mm") <- spacing
  attr(out, "needle_diameter_mm") <- needle_diameter
  attr(out, "pulse_s") <- pulse_duration
  attr(out, "window_s") <- window
  out
}

#' One wound model run for model_wound_coefficients()
#'
#' @param job List with `vc`, `wound`, `spacing_cm`, `needle_diameter_cm`,
#'   `pulse_s`, `window_s` and `settings`.
#' @return Measured heat pulse velocity, cm/hr.
#' @keywords internal
#' @noRd
wound_job <- function(job) {
  simulate_wound_vh(job$vc, job$wound, job$spacing_cm, job$needle_diameter_cm,
                    job$pulse_s, job$window_s, job$settings)
}

#' Set a worker's library paths
#'
#' @param paths Library paths.
#' @return The paths, invisibly.
#' @keywords internal
#' @noRd
set_lib_paths <- function(paths) {
  invisible(.libPaths(paths))
}
