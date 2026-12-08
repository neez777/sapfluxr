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
#' the velocity the heat ratio method would report, using the same formula as
#' the package (mean temperature ratio over the window, then
#' `k / x * log(ratio) * 3600`).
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

#' Model a wound coefficient table for one probe geometry
#'
#' Runs `simulate_wound_vh()` for each wound width and imposed velocity and
#' fits the coefficients. Slow: one model run per width and velocity.
#'
#' @inheritParams simulate_wound_vh
#' @param wound_cm Wound widths, cm.
#' @param vc_cm_hr Imposed velocities used in the fit, cm/hr.
#' @return Data frame with the columns of the published tables
#'   (`wound_diameter_cm`, `b`, `c`, `d`, `B_linear`, `r_squared`).
#' @keywords internal
#' @noRd
model_wound_coefficients <- function(spacing_cm,
                                     needle_diameter_cm = 0.13,
                                     wound_cm = seq(0.17, 0.30, by = 0.01),
                                     vc_cm_hr = settings$fit_vc_cm_hr,
                                     pulse_s = 2,
                                     window_s = c(60, 100),
                                     settings = wound_model_settings()) {
  rows <- lapply(wound_cm, function(w) {
    vh <- simulate_wound_vh(vc_cm_hr, w, spacing_cm, needle_diameter_cm,
                            pulse_s, window_s, settings)
    cbind(data.frame(wound_diameter_cm = w), fit_wound_coefficients(vh, vc_cm_hr))
  })
  do.call(rbind, rows)
}
