# Savitzky-Golay smoothing of raw temperature-rise traces, sub-sample peak
# times, the Tmax velocity formulas and needle distance from the zero-flow
# time to peak. Used by calc_velocity(smoothing = "sg") and by
# correct_spacing(math = "tmax_geometry").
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

#' Refine sub-sample time to post-pulse peak
#'
#' Finds the first maximum of \code{y} at strictly positive post-pulse times
#' (\code{i > pre_pulse_rows + 1}) and refines its location by three-point
#' parabolic interpolation when both adjacent neighbours are finite.
#'
#' @param y Numeric vector of temperature rises for a single pulse.
#' @param pre_pulse_rows Non-negative integer count of pre-pulse samples.
#' @param dt Positive numeric sampling interval in seconds.
#' @return Numeric scalar giving the refined time to peak in seconds, or
#'   \code{NA_real_} if no finite post-pulse samples exist.
#' @keywords internal
#' @noRd
refine_peak_time <- function(y, pre_pulse_rows, dt) {
  if (!is.numeric(y) && !(is.logical(y) && all(is.na(y)))) {
    stop("`y` must be a numeric vector.", call. = FALSE)
  }
  if (!is.numeric(pre_pulse_rows) || length(pre_pulse_rows) != 1L ||
      !is.finite(pre_pulse_rows) || pre_pulse_rows < 0 ||
      pre_pulse_rows %% 1 != 0) {
    stop("`pre_pulse_rows` must be a non-negative integer.", call. = FALSE)
  }
  if (!is.numeric(dt) || length(dt) != 1L || !is.finite(dt) || dt <= 0) {
    stop("`dt` must be a single positive finite number.", call. = FALSE)
  }

  y_num <- as.numeric(y)
  n <- length(y_num)
  start_idx <- as.integer(pre_pulse_rows) + 2L
  if (n < start_idx) {
    return(NA_real_)
  }

  post_idx <- seq.int(start_idx, n)
  finite_idx <- post_idx[is.finite(y_num[post_idx])]
  if (length(finite_idx) == 0L) {
    return(NA_real_)
  }

  i <- finite_idx[which.max(y_num[finite_idx])]
  delta <- 0
  if (i > 1L && i < n &&
      is.finite(y_num[i - 1L]) && is.finite(y_num[i + 1L])) {
    denom <- y_num[i - 1L] - 2 * y_num[i] + y_num[i + 1L]
    if (is.finite(denom) && denom < 0) {
      delta <- (y_num[i - 1L] - y_num[i + 1L]) / (2 * denom)
      delta <- max(-0.5, min(0.5, delta))
    }
  }

  as.numeric((i - 1 - pre_pulse_rows + delta) * dt)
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

#' Preprocess temperature rise traces for one pulse
#'
#' Reproduces legacy pulse preprocessing by estimating the sampling interval,
#' calculating sensor baselines, and returning baseline-subtracted temperature
#' rise vectors for all four thermistor positions.
#'
#' @param pulse_data Data frame for one heat pulse containing columns
#'   \code{datetime}, \code{do}, \code{di}, \code{uo}, and \code{ui}.
#' @param params List of configuration parameters including \code{pre_pulse}
#'   (pre-pulse duration in seconds).
#' @param baseline_method Character scalar specifying the baseline estimation
#'   method passed to \code{calculate_baseline()}.
#' @return Named list with elements \code{do}, \code{di}, \code{uo}, \code{ui},
#'   \code{pre_pulse_rows}, and \code{dt}.
#' @keywords internal
#' @noRd
pulse_deltas <- function(pulse_data, params, baseline_method) {
  if (!is.data.frame(pulse_data)) {
    stop("`pulse_data` must be a data frame.", call. = FALSE)
  }
  req_cols <- c("datetime", "do", "di", "uo", "ui")
  missing_cols <- setdiff(req_cols, names(pulse_data))
  if (length(missing_cols) > 0L) {
    stop(
      paste0(
        "`pulse_data` is missing required columns: ",
        paste(missing_cols, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }
  if (!is.list(params) || is.null(params$pre_pulse) ||
      !is.numeric(params$pre_pulse) || length(params$pre_pulse) != 1L ||
      !is.finite(params$pre_pulse) || params$pre_pulse < 0) {
    stop(
      "`params$pre_pulse` must be a single non-negative finite number.",
      call. = FALSE
    )
  }

  dt <- 1
  n_rows <- nrow(pulse_data)
  if (n_rows >= 2L) {
    dts <- pulse_data$datetime[seq_len(min(5L, n_rows))]
    if (inherits(dts, "POSIXt")) {
      diffs <- as.numeric(difftime(
        dts[-1L],
        dts[-length(dts)],
        units = "secs"
      ))
    } else {
      diffs <- as.numeric(diff(dts))
    }
    med_dt <- stats::median(diffs, na.rm = TRUE)
    if (is.finite(med_dt) && med_dt > 0) {
      dt <- med_dt
    }
  }

  pre_pulse_rows <- as.integer(round(params$pre_pulse / dt))
  b <- calculate_baseline(
    pulse_data,
    pre_pulse_rows,
    method = baseline_method,
    sampling_interval = dt
  )
  pre <- preprocess_pulse_data_cpp(
    pulse_data$do,
    pulse_data$di,
    pulse_data$uo,
    pulse_data$ui,
    c(b$do, b$di, b$uo, b$ui),
    pre_pulse_rows,
    dt
  )

  list(
    do = pre$deltaT_do,
    di = pre$deltaT_di,
    uo = pre$deltaT_uo,
    ui = pre$deltaT_ui,
    pre_pulse_rows = pre_pulse_rows,
    dt = dt
  )
}

#' Compute per-pulse smoothed velocities and peak times
#'
#' Optionally applies post-pulse Savitzky-Golay smoothing to the temperature
#' rise traces of a single pulse, extracts refined per-needle peak times, and
#' computes any requested smoothed velocity methods (\code{"MHR_SG"},
#' \code{"Tmax_Coh_SG"}, \code{"Tmax_Klu_SG"}).
#'
#' @param pulse_data Data frame for one heat pulse containing columns
#'   \code{datetime}, \code{do}, \code{di}, \code{uo}, and \code{ui}.
#' @param pulse_id Scalar identifier for the pulse.
#' @param params List of configuration parameters including \code{pre_pulse},
#'   \code{diffusivity} (cm^2/s), \code{probe_spacing} (cm), and \code{tp_1}
#'   (pulse duration in seconds, required for \code{"Tmax_Klu_SG"}).
#' @param baseline_method Character scalar specifying the baseline estimation
#'   method passed to \code{pulse_deltas()}.
#' @param methods_sg Character vector of smoothed velocity method names to
#'   compute (subset of \code{"MHR_SG"}, \code{"Tmax_Coh_SG"},
#'   \code{"Tmax_Klu_SG"}).
#' @param sg Optional list with elements \code{window_s} and \code{order} for
#'   Savitzky-Golay smoothing; if \code{NULL}, unsmoothed traces are used.
#' @return Data frame with columns \code{pulse_id}, \code{method},
#'   \code{sensor_position}, \code{vh}, \code{temp_ratio},
#'   \code{mhr_upstream_peak_sec}, \code{mhr_downstream_peak_sec},
#'   \code{tmax_peak_time_sec}, \code{tm_down_sec}, and \code{tm_up_sec}.
#' @keywords internal
#' @noRd
pulse_extras <- function(pulse_data,
                         pulse_id,
                         params,
                         baseline_method,
                         methods_sg,
                         sg = NULL) {
  d <- pulse_deltas(pulse_data, params, baseline_method)

  do_vec <- d$do
  di_vec <- d$di
  uo_vec <- d$uo
  ui_vec <- d$ui

  if (is.list(sg) && !is.null(sg$window_s) && !is.null(sg$order)) {
    n_pts <- sg_window_points(sg$window_s, d$dt, sg$order)
    coefs <- sg_coefficients(n_pts, sg$order)
    do_vec <- smooth_after_pulse(do_vec, d$pre_pulse_rows, coefs)
    di_vec <- smooth_after_pulse(di_vec, d$pre_pulse_rows, coefs)
    uo_vec <- smooth_after_pulse(uo_vec, d$pre_pulse_rows, coefs)
    ui_vec <- smooth_after_pulse(ui_vec, d$pre_pulse_rows, coefs)
  }

  tm_do <- refine_peak_time(do_vec, d$pre_pulse_rows, d$dt)
  tm_di <- refine_peak_time(di_vec, d$pre_pulse_rows, d$dt)
  tm_uo <- refine_peak_time(uo_vec, d$pre_pulse_rows, d$dt)
  tm_ui <- refine_peak_time(ui_vec, d$pre_pulse_rows, d$dt)

  method_col <- c(NA_character_, NA_character_)
  pos_col <- c("outer", "inner")
  vh_col <- c(NA_real_, NA_real_)
  ratio_col <- c(NA_real_, NA_real_)
  mhr_up_col <- c(NA_real_, NA_real_)
  mhr_dn_col <- c(NA_real_, NA_real_)
  tmax_col <- c(NA_real_, NA_real_)

  if ("MHR_SG" %in% methods_sg) {
    r <- calc_mhr_cpp(
      do_vec,
      di_vec,
      uo_vec,
      ui_vec,
      params$diffusivity,
      params$probe_spacing,
      d$pre_pulse_rows,
      d$dt
    )
    method_col <- c(method_col, "MHR_SG", "MHR_SG")
    pos_col <- c(pos_col, "outer", "inner")
    vh_col <- c(vh_col, as.numeric(r$outer), as.numeric(r$inner))
    ratio_col <- c(
      ratio_col,
      as.numeric(r$temp_ratio_outer),
      as.numeric(r$temp_ratio_inner)
    )
    mhr_up_col <- c(
      mhr_up_col,
      as.numeric(r$window_start_outer),
      as.numeric(r$window_start_inner)
    )
    mhr_dn_col <- c(
      mhr_dn_col,
      as.numeric(r$window_end_outer),
      as.numeric(r$window_end_inner)
    )
    tmax_col <- c(tmax_col, NA_real_, NA_real_)
  }

  if ("Tmax_Coh_SG" %in% methods_sg) {
    vh_coh <- tmax_coh_velocity(
      c(tm_do, tm_di),
      params$diffusivity,
      params$probe_spacing
    )
    method_col <- c(method_col, "Tmax_Coh_SG", "Tmax_Coh_SG")
    pos_col <- c(pos_col, "outer", "inner")
    vh_col <- c(vh_col, vh_coh)
    ratio_col <- c(ratio_col, NA_real_, NA_real_)
    mhr_up_col <- c(mhr_up_col, NA_real_, NA_real_)
    mhr_dn_col <- c(mhr_dn_col, NA_real_, NA_real_)
    tmax_col <- c(tmax_col, tm_do, tm_di)
  }

  if ("Tmax_Klu_SG" %in% methods_sg) {
    vh_klu <- tmax_klu_velocity(
      c(tm_do, tm_di),
      params$diffusivity,
      params$probe_spacing,
      params$tp_1
    )
    method_col <- c(method_col, "Tmax_Klu_SG", "Tmax_Klu_SG")
    pos_col <- c(pos_col, "outer", "inner")
    vh_col <- c(vh_col, vh_klu)
    ratio_col <- c(ratio_col, NA_real_, NA_real_)
    mhr_up_col <- c(mhr_up_col, NA_real_, NA_real_)
    mhr_dn_col <- c(mhr_dn_col, NA_real_, NA_real_)
    tmax_col <- c(tmax_col, tm_do, tm_di)
  }

  n_out <- length(method_col)
  n_pairs <- as.integer(n_out / 2L)

  data.frame(
    pulse_id = rep(pulse_id, n_out),
    method = method_col,
    sensor_position = pos_col,
    vh = vh_col,
    temp_ratio = ratio_col,
    mhr_upstream_peak_sec = mhr_up_col,
    mhr_downstream_peak_sec = mhr_dn_col,
    tmax_peak_time_sec = tmax_col,
    tm_down_sec = rep(c(tm_do, tm_di), n_pairs),
    tm_up_sec = rep(c(tm_uo, tm_ui), n_pairs),
    stringsAsFactors = FALSE
  )
}
