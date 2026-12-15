# Savitzky-Golay smoothing of raw temperature-rise traces (for the pulse-trace
# plot; calc_velocity() smooths every pulse at once, in smooth_rows()), the
# Tmax velocity formulas and needle distance from the zero-flow time to peak.
# Used by calc_velocity() and by correct_spacing(math = "tmax_geometry").
#
# Drafted by the Antigravity CLI from a spec and reviewed. Reasoning:
# knowledge_docs/function_reasoning/20261201_sg_smoothing_tmax_geometry_reasoning.md

#' Savitzky-Golay smoothing coefficients
#'
#' Computes Savitzky-Golay smoothing filter coefficients for a centred window
#' of odd length \code{n} and polynomial order \code{p}.
#'
#' @param n Positive odd integer giving the window length in samples; must be
#'   strictly greater than \code{p}.
#' @param p Non-negative integer giving the polynomial order.
#' @return Numeric vector of length \code{n} containing the smoothing
#'   coefficients.
#' @keywords internal
#' @noRd
sg_coefficients <- function(n, p) {
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) ||
      n < 1 || n %% 1 != 0 || n %% 2 != 1) {
    stop("`n` must be a positive odd integer.", call. = FALSE)
  }
  if (!is.numeric(p) || length(p) != 1L || !is.finite(p) ||
      p < 0 || p %% 1 != 0) {
    stop("`p` must be a non-negative integer.", call. = FALSE)
  }
  if (n <= p) {
    stop("`n` must be strictly greater than `p`.", call. = FALSE)
  }

  m <- (n - 1) / 2
  A <- outer(-m:m, 0:p, "^")
  as.numeric(solve(crossprod(A), t(A))[1L, ])
}

#' Savitzky-Golay window length in samples
#'
#' Converts a smoothing window duration in seconds to an odd integer sample
#' count at sampling interval \code{dt}, bounded below by \code{p + 2}
#' rounded up to the next odd integer.
#'
#' @param window_s Non-negative numeric window duration in seconds.
#' @param dt Positive numeric sampling interval in seconds.
#' @param p Non-negative integer polynomial order.
#' @return Integer scalar giving the odd window length in samples.
#' @keywords internal
#' @noRd
sg_window_points <- function(window_s, dt, p) {
  if (!is.numeric(window_s) || length(window_s) != 1L ||
      !is.finite(window_s) || window_s < 0) {
    stop("`window_s` must be a single non-negative finite number.", call. = FALSE)
  }
  if (!is.numeric(dt) || length(dt) != 1L || !is.finite(dt) || dt <= 0) {
    stop("`dt` must be a single positive finite number.", call. = FALSE)
  }
  if (!is.numeric(p) || length(p) != 1L || !is.finite(p) ||
      p < 0 || p %% 1 != 0) {
    stop("`p` must be a non-negative integer.", call. = FALSE)
  }

  n <- as.integer(round(window_s / dt))
  if (n %% 2L == 0L) {
    n <- n + 1L
  }

  min_n <- as.integer(p) + 2L
  if (min_n %% 2L == 0L) {
    min_n <- min_n + 1L
  }

  as.integer(max(n, min_n))
}

#' Apply Savitzky-Golay smoothing to a numeric vector
#'
#' Convolves \code{y} with \code{coefs} using a two-sided linear filter. Any
#' position where the filtered result is \code{NA} (at the ends or where an
#' \code{NA} falls within the window) retains its original value from \code{y}.
#'
#' @param y Numeric vector to smooth.
#' @param coefs Non-empty finite numeric vector of filter coefficients.
#' @return Numeric vector of the same length as \code{y} with no attributes.
#' @keywords internal
#' @noRd
sg_smooth <- function(y, coefs) {
  if (!is.numeric(y) && !(is.logical(y) && all(is.na(y)))) {
    stop("`y` must be a numeric vector.", call. = FALSE)
  }
  if (!is.numeric(coefs) || length(coefs) == 0L || any(!is.finite(coefs))) {
    stop("`coefs` must be a non-empty finite numeric vector.", call. = FALSE)
  }

  y_num <- as.numeric(y)
  if (length(y_num) < length(coefs)) {
    return(y_num)
  }

  smoothed <- as.numeric(stats::filter(y_num, rev(coefs), sides = 2L))
  na_idx <- is.na(smoothed)
  smoothed[na_idx] <- y_num[na_idx]
  smoothed
}

#' Smooth post-pulse temperature rise trace
#'
#' Applies \code{sg_smooth()} only to the post-pulse portion of \code{delta},
#' leaving pre-pulse samples unchanged. If the post-pulse portion is shorter
#' than \code{coefs}, \code{delta} is returned unchanged.
#'
#' @param delta Numeric vector of temperature rises for a single pulse.
#' @param pre_pulse_rows Non-negative integer count of pre-pulse samples.
#' @param coefs Non-empty finite numeric vector of filter coefficients.
#' @return Numeric vector of the same length as \code{delta}.
#' @keywords internal
#' @noRd
smooth_after_pulse <- function(delta, pre_pulse_rows, coefs) {
  if (!is.numeric(delta) && !(is.logical(delta) && all(is.na(delta)))) {
    stop("`delta` must be a numeric vector.", call. = FALSE)
  }
  if (!is.numeric(pre_pulse_rows) || length(pre_pulse_rows) != 1L ||
      !is.finite(pre_pulse_rows) || pre_pulse_rows < 0 ||
      pre_pulse_rows %% 1 != 0) {
    stop("`pre_pulse_rows` must be a non-negative integer.", call. = FALSE)
  }
  if (!is.numeric(coefs) || length(coefs) == 0L || any(!is.finite(coefs))) {
    stop("`coefs` must be a non-empty finite numeric vector.", call. = FALSE)
  }

  n <- length(delta)
  n_post <- n - as.integer(pre_pulse_rows)
  if (n_post < length(coefs)) {
    return(delta)
  }

  out <- as.numeric(delta)
  idx <- seq.int(as.integer(pre_pulse_rows) + 1L, n)
  out[idx] <- sg_smooth(out[idx], coefs)
  out
}

#' Tmax heat pulse velocity (Cohen et al. 1981)
#'
#' Computes heat pulse velocity in cm/hr from time to peak temperature rise
#' using the instantaneous heat pulse solution of Cohen et al. (1981).
#' Vectorised over \code{tm}.
#'
#' @param tm Numeric vector of times to peak temperature rise in seconds.
#' @param k Numeric thermal diffusivity in cm^2/s.
#' @param x Numeric downstream probe spacing in cm.
#' @return Numeric vector of heat pulse velocities in cm/hr, with
#'   \code{NA_real_} where \code{tm <= 0} or \code{x^2 - 4 * k * tm < 0}.
#' @keywords internal
#' @noRd
tmax_coh_velocity <- function(tm, k, x) {
  if (!is.numeric(tm) && !(is.logical(tm) && all(is.na(tm)))) {
    stop("`tm` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(k) && !(is.logical(k) && all(is.na(k)))) {
    stop("`k` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(x) && !(is.logical(x) && all(is.na(x)))) {
    stop("`x` must be numeric.", call. = FALSE)
  }

  if (length(tm) == 0L || length(k) == 0L || length(x) == 0L) {
    return(numeric(0L))
  }

  n <- max(length(tm), length(k), length(x))
  tm_v <- rep_len(as.numeric(tm), n)
  k_v <- rep_len(as.numeric(k), n)
  x_v <- rep_len(as.numeric(x), n)

  rad <- x_v^2 - 4 * k_v * tm_v
  out <- rep(NA_real_, n)
  valid <- is.finite(tm_v) & tm_v > 0 & is.finite(rad) & rad >= 0
  if (any(valid)) {
    out[valid] <- sqrt(rad[valid]) / tm_v[valid] * 3600
  }
  out
}

#' Tmax heat pulse velocity (Kluitenberg and Ham 2004)
#'
#' Computes heat pulse velocity in cm/hr accounting for finite heat pulse
#' duration \code{t0} after Kluitenberg and Ham (2004). Vectorised over its
#' inputs.
#'
#' @param tm Numeric vector of times to peak temperature rise in seconds.
#' @param k Numeric thermal diffusivity in cm^2/s.
#' @param x Numeric downstream probe spacing in cm.
#' @param t0 Numeric heat pulse duration in seconds.
#' @return Numeric vector of heat pulse velocities in cm/hr, with
#'   \code{NA_real_} where \code{tm <= t0} or the radicand is negative.
#' @keywords internal
#' @noRd
tmax_klu_velocity <- function(tm, k, x, t0) {
  if (!is.numeric(tm) && !(is.logical(tm) && all(is.na(tm)))) {
    stop("`tm` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(k) && !(is.logical(k) && all(is.na(k)))) {
    stop("`k` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(x) && !(is.logical(x) && all(is.na(x)))) {
    stop("`x` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(t0) && !(is.logical(t0) && all(is.na(t0)))) {
    stop("`t0` must be numeric.", call. = FALSE)
  }

  if (length(tm) == 0L || length(k) == 0L || length(x) == 0L ||
      length(t0) == 0L) {
    return(numeric(0L))
  }

  n <- max(length(tm), length(k), length(x), length(t0))
  tm_v <- rep_len(as.numeric(tm), n)
  k_v <- rep_len(as.numeric(k), n)
  x_v <- rep_len(as.numeric(x), n)
  t0_v <- rep_len(as.numeric(t0), n)

  out <- rep(NA_real_, n)
  valid <- is.finite(tm_v) & is.finite(k_v) & is.finite(x_v) &
    is.finite(t0_v) & t0_v > 0 & tm_v > t0_v
  if (any(valid)) {
    tm_ok <- tm_v[valid]
    t0_ok <- t0_v[valid]
    d <- 4 * (k_v[valid] / t0_ok) * log(1 - t0_ok / tm_ok) +
      x_v[valid]^2 / (tm_ok * (tm_ok - t0_ok))
    pos <- is.finite(d) & d >= 0
    if (any(pos)) {
      out[which(valid)[pos]] <- sqrt(d[pos]) * 3600
    }
  }
  out
}

#' Probe spacing from zero-flow time to peak
#'
#' Estimates needle distance in cm at zero sap flow from the time to peak
#' temperature rise \code{tm}, thermal diffusivity \code{k}, and pulse
#' duration \code{t0} (Kluitenberg and Ham 2004). Vectorised over its inputs.
#'
#' @param tm Numeric vector of times to peak temperature rise in seconds.
#' @param k Numeric thermal diffusivity in cm^2/s.
#' @param t0 Numeric heat pulse duration in seconds.
#' @return Numeric vector of probe spacings in cm, with \code{NA_real_} where
#'   \code{tm <= t0} or inputs are invalid.
#' @keywords internal
#' @noRd
spacing_from_tm <- function(tm, k, t0) {
  if (!is.numeric(tm) && !(is.logical(tm) && all(is.na(tm)))) {
    stop("`tm` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(k) && !(is.logical(k) && all(is.na(k)))) {
    stop("`k` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(t0) && !(is.logical(t0) && all(is.na(t0)))) {
    stop("`t0` must be numeric.", call. = FALSE)
  }

  if (length(tm) == 0L || length(k) == 0L || length(t0) == 0L) {
    return(numeric(0L))
  }

  n <- max(length(tm), length(k), length(t0))
  tm_v <- rep_len(as.numeric(tm), n)
  k_v <- rep_len(as.numeric(k), n)
  t0_v <- rep_len(as.numeric(t0), n)

  out <- rep(NA_real_, n)
  valid <- is.finite(tm_v) & is.finite(k_v) & is.finite(t0_v) &
    k_v >= 0 & t0_v > 0 & tm_v > t0_v
  if (any(valid)) {
    tm_ok <- tm_v[valid]
    t0_ok <- t0_v[valid]
    rad <- 4 * k_v[valid] * tm_ok * log(tm_ok / (tm_ok - t0_ok)) *
      (tm_ok - t0_ok) / t0_ok
    pos <- is.finite(rad) & rad >= 0
    if (any(pos)) {
      out[which(valid)[pos]] <- sqrt(rad[pos])
    }
  }
  out
}
