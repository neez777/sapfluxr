# Sensor position sanity check
#
# Compares where the probe geometry places each sensor (sapwood or heartwood)
# against whether its velocity trace shows a clear daily cycle of meaningful
# size. Default thresholds live in analysis_defaults.yaml under sensor_check.


#' Measure the daily flow signal for each sensor
#'
#' @keywords internal
#' @noRd
sensor_signal <- function(v, method, min_days, shape_r2_min, amplitude_min,
                          amplitude_rel_min, midday_hours, predawn_hours) {
  empty <- data.frame(
    sensor_position = character(0),
    method = character(0),
    n_days = integer(0),
    shape_r2 = numeric(0),
    amplitude_cm_hr = numeric(0),
    relative_amplitude = numeric(0),
    daily_flow = logical(0),
    stringsAsFactors = FALSE
  )

  if (is.null(v) || nrow(v) == 0L || is.na(method)) {
    return(empty)
  }

  keep <- !is.na(v$method) & as.character(v$method) == method &
    !is.na(v$quality_flag) &
    as.character(v$quality_flag) %in% c("OK", "WARNING") &
    is.finite(v$vh_cm_hr) &
    !is.na(v$datetime) &
    !is.na(v$sensor_position)

  sub_v <- v[keep, , drop = FALSE]
  if (nrow(sub_v) == 0L) {
    return(empty)
  }

  sub_pos <- as.character(sub_v$sensor_position)
  present <- unique(sub_pos)
  preferred <- c("outer", "inner")
  positions <- c(
    intersect(preferred, present),
    setdiff(present, preferred)
  )

  lt <- as.POSIXlt(sub_v$datetime)
  hour_all <- lt$hour + lt$min / 60
  date_all <- format(lt, "%Y-%m-%d")

  in_window <- function(h, win) {
    if (win[1] <= win[2]) {
      h >= win[1] & h < win[2]
    } else {
      h >= win[1] | h < win[2]
    }
  }

  in_midday_all <- in_window(hour_all, midday_hours)
  in_predawn_all <- in_window(hour_all, predawn_hours)

  n_pos <- length(positions)
  n_days <- integer(n_pos)
  shape_r2 <- rep(NA_real_, n_pos)
  amplitude_cm_hr <- rep(NA_real_, n_pos)

  for (i in seq_len(n_pos)) {
    pos <- positions[i]
    idx_pos <- which(sub_pos == pos)
    vh_s <- sub_v$vh_cm_hr[idx_pos]
    hour_s <- hour_all[idx_pos]
    date_s <- date_all[idx_pos]
    mid_s <- in_midday_all[idx_pos]
    pre_s <- in_predawn_all[idx_pos]

    day_groups <- split(seq_along(vh_s), date_s)
    valid_days <- list()
    daily_amps <- numeric(0)

    for (d_idx in day_groups) {
      if (length(d_idx) < 12L) {
        next
      }
      mid_idx <- d_idx[mid_s[d_idx]]
      pre_idx <- d_idx[pre_s[d_idx]]
      if (length(mid_idx) < 1L || length(pre_idx) < 1L) {
        next
      }
      valid_days[[length(valid_days) + 1L]] <- d_idx
      mid_q90 <- stats::quantile(vh_s[mid_idx], probs = 0.9, names = FALSE)
      pre_med <- stats::median(vh_s[pre_idx])
      daily_amps <- c(daily_amps, mid_q90 - pre_med)
    }

    n_days[i] <- length(valid_days)
    if (n_days[i] < min_days || n_days[i] == 0L) {
      next
    }

    amplitude_cm_hr[i] <- stats::median(daily_amps)

    keep_idx <- unlist(valid_days, use.names = FALSE)
    vh_d <- vh_s[keep_idx]
    hour_d <- hour_s[keep_idx]
    date_d <- factor(date_s[keep_idx])

    if (nlevels(date_d) == 1L) {
      x_base <- matrix(1, nrow = length(vh_d), ncol = 1L)
    } else {
      x_base <- stats::model.matrix(~ 0 + date_d)
    }

    fit_base <- stats::lm.fit(x_base, vh_d)
    rss_base <- sum(fit_base$residuals^2)

    if (!is.finite(rss_base) || rss_base <= 0) {
      shape_r2[i] <- 0
    } else {
      w <- 2 * pi * hour_d / 24
      x_full <- cbind(
        x_base,
        cos(w),
        sin(w),
        cos(2 * w),
        sin(2 * w)
      )
      fit_full <- stats::lm.fit(x_full, vh_d)
      rss_full <- sum(fit_full$residuals^2)
      r2_val <- 1 - rss_full / rss_base
      shape_r2[i] <- if (is.finite(r2_val)) {
        max(0, min(1, r2_val))
      } else {
        0
      }
    }
  }

  finite_amps <- amplitude_cm_hr[is.finite(amplitude_cm_hr)]
  max_amp <- if (length(finite_amps) > 0L) max(finite_amps) else NA_real_

  if (is.finite(max_amp) && max_amp > 0) {
    relative_amplitude <- amplitude_cm_hr / max_amp
  } else {
    relative_amplitude <- rep(NA_real_, n_pos)
  }

  daily_flow <- shape_r2 >= shape_r2_min &
    amplitude_cm_hr >= amplitude_min &
    (is.na(relative_amplitude) | relative_amplitude >= amplitude_rel_min)
  daily_flow[n_days < min_days | n_days == 0L] <- NA

  data.frame(
    sensor_position = positions,
    method = rep(method, n_pos),
    n_days = n_days,
    shape_r2 = shape_r2,
    amplitude_cm_hr = amplitude_cm_hr,
    relative_amplitude = relative_amplitude,
    daily_flow = daily_flow,
    stringsAsFactors = FALSE
  )
}


#' Check sensor depths against the daily flow signal
#'
#' Compares where the probe and wood geometry place each sensor (sapwood or
#' heartwood) with whether the sensor's velocity trace shows a clear daily
#' cycle of meaningful size. Two mismatches are flagged as warnings: a sensor
#' placed in heartwood that still shows clear daily flow, or a sensor placed
#' in sapwood that shows no daily flow. Either mismatch suggests checking
#' `sapwood_thickness`, `bark_thickness_probe`, and the probe spacer (or,
#' when no flow is detected, checking whether the sensor has failed or is
#' badly wounded).
#'
#' A sensor sitting in heartwood can still exhibit a very clean 24-hour cycle
#' from heat conducted in from neighbouring active sapwood, but its amplitude
#' is tiny compared with a sapwood sensor. To avoid mistaking conducted heat
#' for genuine sap flow, a sensor is judged to show daily flow only when both
#' its 24-hour harmonic fit (`shape_r2`) and its absolute and relative daily
#' amplitudes exceed their thresholds.
#'
#' @param x A `sapflow` object containing velocity data (and optionally wood
#'   and probe configurations).
#' @param min_days Minimum number of qualifying days (days) with at least 12
#'   readings, including midday and predawn readings, required before judging
#'   a sensor. Defaults to `sensor_check.min_days`.
#' @param shape_r2_min Minimum partial R-squared (dimensionless, 0 to 1) of a
#'   24-hour harmonic model with daily intercepts required to recognise a
#'   daily cycle. Defaults to `sensor_check.shape_r2_min`.
#' @param amplitude_min Minimum median daily amplitude (cm/hr) required for
#'   meaningful sap flow. Defaults to `sensor_check.amplitude_min_cm_hr`.
#' @param amplitude_rel_min Minimum daily amplitude as a proportion
#'   (dimensionless, 0 to 1) of the largest sensor amplitude, used to separate
#'   live sapwood flow from weak heat conduction into heartwood. Defaults to
#'   `sensor_check.amplitude_rel_min`.
#' @param boundary_margin Distance (cm) from the sapwood-heartwood boundary
#'   within which a mismatch is reported as close to the boundary rather than
#'   clearly inside or beyond sapwood. Defaults to
#'   `sensor_check.boundary_margin_cm`.
#'
#' @return A tibble with one row per sensor present in the analysed velocity
#'   method and the following columns:
#'   \describe{
#'     \item{sensor_position}{Sensor label (e.g. `"outer"`, `"inner"`).}
#'     \item{depth_cm}{Sensor depth from the cambium (cm), or `NA` when
#'       geometry is unavailable.}
#'     \item{sapwood_cm}{Sapwood thickness (cm), or `NA` when unavailable.}
#'     \item{expected}{Expected tissue from geometry: `"sapwood"`,
#'       `"heartwood"`, or `NA`.}
#'     \item{method}{Velocity calculation method analysed.}
#'     \item{n_days}{Number of qualifying days with midday and predawn
#'       readings.}
#'     \item{shape_r2}{Partial R-squared of the 24-hour harmonic model.}
#'     \item{amplitude_cm_hr}{Median daily amplitude (cm/hr).}
#'     \item{relative_amplitude}{Amplitude divided by the maximum amplitude
#'       across sensors.}
#'     \item{daily_flow}{Logical indicating whether a meaningful daily cycle
#'       was detected, or `NA` if too few days were available.}
#'     \item{quality_flag}{`"OK"`, `"WARNING"`, or `NA` when not judged.}
#'     \item{flag_reason}{Short machine-readable reason code.}
#'     \item{message}{Plain-language summary for warnings or unjudged
#'       sensors; empty string when `"OK"`.}
#'   }
#'
#' @section Prerequisites:
#' Velocity data must already be present in `x`, produced by
#' [calc_velocity()] or imported directly.
#'
#' @seealso [flag_quality()], [calibrate_methods()], [integrate_flux()]
#'
#' @export
#'
#' @examples
#' set.seed(42)
#' times <- seq(
#'   as.POSIXct("2024-01-01 00:00:00", tz = "UTC"),
#'   by = "30 min",
#'   length.out = 5L * 48L
#' )
#' hour <- as.numeric(format(times, "%H")) +
#'   as.numeric(format(times, "%M")) / 60
#' base_flow <- 2 + 12 * pmax(0, sin(2 * pi * (hour - 6) / 24))
#' n <- length(times)
#' vh <- data.frame(
#'   datetime = rep(times, 2L),
#'   pulse_id = rep(seq_len(n), 2L),
#'   method = "HRM",
#'   sensor_position = rep(c("outer", "inner"), each = n),
#'   vh_raw_cm_hr = c(
#'     base_flow + stats::rnorm(n, sd = 0.2),
#'     0.3 * base_flow + stats::rnorm(n, sd = 0.1)
#'   ),
#'   stringsAsFactors = FALSE
#' )
#' x <- sapflow(
#'   velocity = vh,
#'   probe = "symmetrical",
#'   wood = system.file(
#'     "extdata", "Sample_Wood_Config.yml",
#'     package = "sapfluxr"
#'   ),
#'   site = list(tz = "UTC")
#' )
#' check_sensor_position(x)
check_sensor_position <- function(x,
                                  min_days = NULL,
                                  shape_r2_min = NULL,
                                  amplitude_min = NULL,
                                  amplitude_rel_min = NULL,
                                  boundary_margin = NULL) {
  check_sapflow(x)

  if (is.null(x$velocity)) {
    stop(
      "Velocity data are required before checking sensor positions. ",
      "Run calc_velocity() or import velocity data first.",
      call. = FALSE
    )
  }

  min_days <- resolve_arg(min_days, x, "sensor_check.min_days")
  shape_r2_min <- resolve_arg(shape_r2_min, x, "sensor_check.shape_r2_min")
  amplitude_min <- resolve_arg(
    amplitude_min, x, "sensor_check.amplitude_min_cm_hr"
  )
  amplitude_rel_min <- resolve_arg(
    amplitude_rel_min, x, "sensor_check.amplitude_rel_min"
  )
  boundary_margin <- resolve_arg(
    boundary_margin, x, "sensor_check.boundary_margin_cm"
  )

  validate_non_negative_scalar <- function(val, name) {
    if (!is.numeric(val) || length(val) != 1L || !is.finite(val) || val < 0) {
      stop(
        sprintf("`%s` must be a single finite non-negative number.", name),
        call. = FALSE
      )
    }
    invisible(val)
  }

  validate_non_negative_scalar(min_days, "min_days")
  validate_non_negative_scalar(shape_r2_min, "shape_r2_min")
  validate_non_negative_scalar(amplitude_min, "amplitude_min")
  validate_non_negative_scalar(amplitude_rel_min, "amplitude_rel_min")
  validate_non_negative_scalar(boundary_margin, "boundary_margin")

  midday_hours <- as.numeric(
    unlist(config_value(x, "sensor_check.midday_hours"))
  )
  predawn_hours <- as.numeric(
    unlist(config_value(x, "sensor_check.predawn_hours"))
  )

  primary_method <- config_value(x, "calibration.primary_method")
  vel_methods <- as.character(x$velocity$method)
  valid_methods <- vel_methods[!is.na(vel_methods)]

  if (length(valid_methods) == 0L) {
    method <- if (!is.null(primary_method) && length(primary_method) == 1L) {
      as.character(primary_method)
    } else {
      NA_character_
    }
  } else if (!is.null(primary_method) && length(primary_method) == 1L &&
             primary_method %in% valid_methods) {
    method <- as.character(primary_method)
  } else {
    counts <- table(valid_methods)
    method <- names(counts)[which.max(counts)]
  }

  sig <- sensor_signal(
    v = x$velocity,
    method = method,
    min_days = min_days,
    shape_r2_min = shape_r2_min,
    amplitude_min = amplitude_min,
    amplitude_rel_min = amplitude_rel_min,
    midday_hours = midday_hours,
    predawn_hours = predawn_hours
  )

  n_sensors <- nrow(sig)
  depth_cm <- rep(NA_real_, n_sensors)
  sapwood_cm <- rep(NA_real_, n_sensors)

  wood <- if (!is.null(x$tree)) x$tree$wood else NULL
  probe <- if (!is.null(x$tree)) x$tree$probe else NULL

  if (!is.null(wood) && !is.null(probe)) {
    geom <- tryCatch(
      resolve_tree_geometry(wood, NULL),
      error = function(e) NULL
    )
    if (!is.null(geom) &&
        is.numeric(geom$sapwood_thickness) &&
        length(geom$sapwood_thickness) == 1L &&
        is.finite(geom$sapwood_thickness) &&
        is.numeric(geom$bark_thickness_probe) &&
        length(geom$bark_thickness_probe) == 1L &&
        is.finite(geom$bark_thickness_probe)) {
      depths <- tryCatch(
        probe_sensor_depths(probe, geom$bark_thickness_probe),
        error = function(e) NULL
      )
      if (!is.null(depths) && is.numeric(depths)) {
        sapwood_cm <- rep(as.numeric(geom$sapwood_thickness), n_sensors)
        depth_cm <- as.numeric(unname(depths[sig$sensor_position]))
      }
    }
  }

  has_geom <- is.finite(depth_cm) & is.finite(sapwood_cm)
  expected <- rep(NA_character_, n_sensors)
  expected[has_geom] <- ifelse(
    depth_cm[has_geom] <= sapwood_cm[has_geom],
    "sapwood",
    "heartwood"
  )

  near <- rep(FALSE, n_sensors)
  near[has_geom] <- abs(depth_cm[has_geom] - sapwood_cm[has_geom]) <=
    boundary_margin

  quality_flag <- rep(NA_character_, n_sensors)
  flag_reason <- rep(NA_character_, n_sensors)
  msg <- rep(NA_character_, n_sensors)

  for (i in seq_len(n_sensors)) {
    pos <- sig$sensor_position[i]
    flow <- sig$daily_flow[i]
    exp_zone <- expected[i]
    amp <- sig$amplitude_cm_hr[i]
    dep <- depth_cm[i]
    sw <- sapwood_cm[i]

    if (is.na(flow)) {
      quality_flag[i] <- NA_character_
      flag_reason[i] <- "not_enough_days"
      msg[i] <- sprintf(
        paste0(
          "Fewer than %g days with both midday and predawn readings; ",
          "not checked."
        ),
        min_days
      )
    } else if (is.na(exp_zone)) {
      quality_flag[i] <- NA_character_
      flag_reason[i] <- "no_geometry"
      msg[i] <- paste0(
        "Sapwood depth or probe geometry is not set, ",
        "so only the daily flow signal was measured."
      )
    } else if ((exp_zone == "sapwood" && flow) ||
               (exp_zone == "heartwood" && !flow)) {
      quality_flag[i] <- "OK"
      flag_reason[i] <- "consistent"
      msg[i] <- ""
    } else if (exp_zone == "heartwood" && flow) {
      quality_flag[i] <- "WARNING"
      if (near[i]) {
        flag_reason[i] <- "near_sapwood_boundary"
        msg[i] <- sprintf(
          paste0(
            "The %s sensor shows a clear daily cycle ",
            "(median amplitude %.2f cm/hr) but sits %.2f cm from the ",
            "cambium, within %.2f cm of the %.2f cm sapwood boundary, ",
            "so the sapwood may be slightly deeper than set."
          ),
          pos, amp, dep, boundary_margin, sw
        )
      } else {
        flag_reason[i] <- "flow_beyond_sapwood"
        msg[i] <- sprintf(
          paste0(
            "The %s sensor shows a clear daily cycle ",
            "(median amplitude %.2f cm/hr) but sits %.2f cm from the ",
            "cambium, beyond the %.2f cm of sapwood. Check ",
            "sapwood_thickness, bark_thickness_probe and the probe spacer."
          ),
          pos, amp, dep, sw
        )
      }
    } else {
      quality_flag[i] <- "WARNING"
      if (near[i]) {
        flag_reason[i] <- "near_sapwood_boundary"
        msg[i] <- sprintf(
          paste0(
            "The %s sensor shows no clear daily cycle ",
            "(median amplitude %.2f cm/hr) but sits %.2f cm from the ",
            "cambium, close to the %.2f cm sapwood boundary (within ",
            "%.2f cm), so the sapwood may be shallower than set."
          ),
          pos, amp, dep, sw, boundary_margin
        )
      } else {
        flag_reason[i] <- "no_flow_in_sapwood"
        msg[i] <- sprintf(
          paste0(
            "The %s sensor shows no clear daily cycle ",
            "(median amplitude %.2f cm/hr) but sits %.2f cm from the ",
            "cambium, within the %.2f cm of sapwood. Check ",
            "sapwood_thickness, bark_thickness_probe and the probe ",
            "spacer, or whether the sensor has failed."
          ),
          pos, amp, dep, sw
        )
      }
    }
  }

  tibble::tibble(
    sensor_position = sig$sensor_position,
    depth_cm = depth_cm,
    sapwood_cm = sapwood_cm,
    expected = expected,
    method = sig$method,
    n_days = sig$n_days,
    shape_r2 = sig$shape_r2,
    amplitude_cm_hr = sig$amplitude_cm_hr,
    relative_amplitude = sig$relative_amplitude,
    daily_flow = sig$daily_flow,
    quality_flag = quality_flag,
    flag_reason = flag_reason,
    message = msg
  )
}


#' Emit a consolidated warning for sensor position mismatches
#'
#' @keywords internal
#' @noRd
warn_sensor_position <- function(table) {
  if (is.null(table) || nrow(table) == 0L) {
    return(invisible(NULL))
  }

  is_warn <- !is.na(table$quality_flag) & table$quality_flag == "WARNING"
  if (!any(is_warn)) {
    return(invisible(NULL))
  }

  msgs <- table$message[is_warn]
  text <- paste0(
    "Sensor position check:\n",
    paste0("* ", msgs, collapse = "\n"),
    "\nSee check_sensor_position() for details."
  )
  warning(text, call. = FALSE)
  invisible(NULL)
}
