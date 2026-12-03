# Thermal diffusivity or needle spacing from the time to the peak temperature
# rise at zero flow (Kluitenberg & Ham 2004). A diagnostic: it reads a sapflow
# object and changes nothing. Replaces the legacy estimate_k_from_tmax().
#
# Drafted by the Antigravity CLI from a spec and reviewed.

#' Thermal diffusivity from the zero-flow peak time
#'
#' Vectorised inverse of spacing_from_tm(), solving the Kluitenberg and Ham
#' (2004) zero-flow peak-time equation for thermal diffusivity \eqn{k}
#' (\eqn{\mathrm{cm}^2\,\mathrm{s}^{-1}}):
#' \deqn{k = \frac{x^2 t_0}{4 t_m (t_m - t_0) \ln(t_m / (t_m - t_0))}}
#'
#' @param tm Numeric vector of times from the start of the heat pulse to the
#'   peak temperature rise (s).
#' @param x Numeric vector of needle distances from the heater (cm).
#' @param t0 Numeric vector of heat pulse durations (s).
#'
#' @return Numeric vector of thermal diffusivity values (\eqn{\mathrm{cm}^2/s}),
#'   recycled to the longest input length. Returns `NA_real_` where
#'   `tm <= t0`, `x <= 0`, `t0 <= 0`, or any input is not finite. Returns
#'   `numeric(0)` if any input has length zero.
#'
#' @keywords internal
#' @noRd
k_from_tm <- function(tm, x, t0) {
  if (!is.numeric(tm)) {
    stop("`tm` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(x)) {
    stop("`x` must be numeric.", call. = FALSE)
  }
  if (!is.numeric(t0)) {
    stop("`t0` must be numeric.", call. = FALSE)
  }

  lens <- c(length(tm), length(x), length(t0))
  if (any(lens == 0L)) {
    return(numeric(0))
  }

  n <- max(lens)
  tm <- rep_len(as.numeric(tm), n)
  x <- rep_len(as.numeric(x), n)
  t0 <- rep_len(as.numeric(t0), n)

  out <- rep(NA_real_, n)
  ok <- is.finite(tm) & is.finite(x) & is.finite(t0) &
    (x > 0) & (t0 > 0) & (tm > t0)

  if (any(ok)) {
    tm_ok <- tm[ok]
    x_ok <- x[ok]
    t0_ok <- t0[ok]
    dt <- tm_ok - t0_ok
    denom <- 4 * tm_ok * dt * log(tm_ok / dt)
    val <- (x_ok^2 * t0_ok) / denom
    val[!is.finite(val)] <- NA_real_
    out[ok] <- val
  }

  out
}

#' Check a single positive finite number
#'
#' @param value Value to check.
#' @param name Argument name for error messages.
#'
#' @return `as.numeric(value)` if valid.
#'
#' @keywords internal
#' @noRd
positive_number <- function(value, name) {
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) || value <= 0) {
    stop(
      sprintf("`%s` must be a single positive finite number.", name),
      call. = FALSE
    )
  }
  as.numeric(value)
}

#' First candidate that is present
#'
#' @param ... Candidate values checked in order.
#'
#' @return The first present candidate, or `NULL` if none is present.
#'
#' @keywords internal
#' @noRd
first_present <- function(...) {
  for (val in list(...)) {
    if (!is.null(val) && length(val) > 0L && !all(is.na(val))) {
      return(val)
    }
  }
  NULL
}

#' Estimate thermal diffusivity or needle spacing from zero-flow peak times
#'
#' At zero sap flow, heat spreads from the heater by conduction alone, so the
#' time to the peak temperature rise depends only on the needle distance and the
#' thermal diffusivity of the sapwood. Given one of these quantities, the
#' zero-flow peak time gives the other (Kluitenberg and Ham, 2004).
#'
#' Use `solve_for = "k"` to check the assumed thermal diffusivity given the
#' needle spacing, or `solve_for = "spacing"` to check where the needles
#' actually sit given thermal diffusivity `k` (the in situ spacing check of
#' Ren et al. 2017). Systematic differences between the downstream and
#' upstream needles point to misaligned needles.
#'
#' This function is a diagnostic only: it does not modify `x`, and it is not
#' recorded in the processing history.
#'
#' @param x A `sapflow` object containing calculated velocities (with
#'   `tm_down_sec`) and zero-flow anchors from [find_zero_flow()].
#' @param solve_for Character string specifying which quantity to estimate:
#'   `"k"` for thermal diffusivity (cm^2/s) given needle spacing, or
#'   `"spacing"` for needle distance from the heater (cm) given `k`.
#' @param k Optional single positive finite numeric thermal diffusivity
#'   (cm^2/s). When `solve_for = "spacing"`, this is the known value used in
#'   the calculation (defaulting to the wood property or device setting in `x`).
#'   When `solve_for = "k"`, this is the assumed value used for comparison.
#' @param probe_spacing Optional single positive finite numeric needle spacing
#'   (cm). When `solve_for = "k"`, this is the known value used in the
#'   calculation (defaulting to the probe configuration or device setting in
#'   `x`). When `solve_for = "spacing"`, this is the assumed value used for
#'   comparison.
#' @param heat_pulse_duration Optional single positive finite numeric heat
#'   pulse duration (s). Defaults to the probe configuration or device setting
#'   in `x`.
#' @param window_minutes Optional single positive finite numeric half-width
#'   (minutes) on either side of each zero-flow anchor timestamp within which
#'   pulses are included. Defaults to the `tmax_estimate.window_minutes`
#'   analysis setting in `x`.
#'
#' @return A list of class `"tmax_estimate"` with elements:
#' \describe{
#'   \item{solve_for}{Character scalar, `"k"` or `"spacing"`.}
#'   \item{unit}{Character scalar, `"cm^2/s"` or `"cm"`.}
#'   \item{estimate}{Numeric scalar giving the overall median of
#'     `pulses$estimate`.}
#'   \item{assumed}{Numeric scalar giving the assumed value currently in use
#'     for comparison, or `NULL` if unavailable.}
#'   \item{inputs}{Named list containing the known value (`probe_spacing` when
#'     `solve_for = "k"`, or `k` when `solve_for = "spacing"`),
#'     `heat_pulse_duration`, `window_minutes`, and `n_anchors`.}
#'   \item{summary}{A tibble with one row per `sensor_position` and `needle`
#'     (ordered outer before inner, downstream before upstream) containing `n`,
#'     `tm_median_sec`, `estimate_median`, `estimate_q25`, `estimate_q75`, and
#'     (when `assumed` is not `NULL`) `difference_percent`.}
#'   \item{pulses}{A long tibble of usable zero-flow peak-time estimates with
#'     columns `datetime`, `pulse_id`, `sensor_position`, `needle`,
#'     `anchor_date`, `tm_sec`, and `estimate`.}
#' }
#'
#' @references
#' Kluitenberg G.J. & Ham J.M. (2004) Improved theory for calculating sap flow
#'   with the heat pulse method. *Agricultural and Forest Meteorology* 126,
#'   169-173. \doi{10.1016/j.agrformet.2004.05.008}
#'
#' Ren R., Liu G., Wen M., Horton R., Li B. & Si B. (2017) The effects of probe
#'   misalignment on sap flux density measurements and in situ probe spacing
#'   correction methods. *Agricultural and Forest Meteorology* 232, 176-185.
#'   \doi{10.1016/j.agrformet.2016.08.009}
#'
#' @seealso [find_zero_flow()], [calc_velocity()], [correct_spacing()]
#'
#' @examples
#' times <- as.POSIXct("2024-10-03 00:30", tz = "Etc/GMT-8") + 0:5 * 600
#' vh <- tibble::tibble(
#'   datetime = rep(times, 2),
#'   pulse_id = rep(1:6, 2),
#'   method = "HRM",
#'   sensor_position = rep(c("outer", "inner"), each = 6),
#'   vh_raw_cm_hr = 0.1,
#'   quality_flag = "OK",
#'   tm_down_sec = c(
#'     26.4, 26.6, 26.5, 26.3, 26.7, 26.5,
#'     26.2, 26.5, 26.4, 26.6, 26.3, 26.5
#'   ),
#'   tm_up_sec = c(
#'     26.7, 26.9, 26.8, 26.6, 27.0, 26.8,
#'     26.6, 26.9, 26.7, 26.8, 26.7, 26.9
#'   )
#' )
#' x <- sapflow(
#'   velocity = vh,
#'   probe = "symmetrical",
#'   site = list(latitude = -31.95, longitude = 115.86, tz = "Etc/GMT-8")
#' )
#' x <- find_zero_flow(
#'   x,
#'   approach = "manual",
#'   dates = as.POSIXct("2024-10-03 01:00", tz = "Etc/GMT-8")
#' )
#' est <- estimate_from_tmax(x, solve_for = "k", heat_pulse_duration = 2)
#' est
#' plot(est)
#'
#' @export
estimate_from_tmax <- function(x,
                               solve_for = c("k", "spacing"),
                               k = NULL,
                               probe_spacing = NULL,
                               heat_pulse_duration = NULL,
                               window_minutes = NULL) {
  check_sapflow(x)
  solve_for <- match.arg(solve_for)

  if (is.null(x$velocity)) {
    stop("There are no velocities yet: run calc_velocity() first.", call. = FALSE)
  }
  if (!("tm_down_sec" %in% names(x$velocity))) {
    stop(
      paste0(
        "The velocities have no peak times (tm_down_sec): calculate a Tmax ",
        "method with calc_velocity(), or import a file that records them."
      ),
      call. = FALSE
    )
  }
  if (is.null(x$zero_flow) ||
      is.null(x$zero_flow$anchors) ||
      nrow(x$zero_flow$anchors) == 0L) {
    stop(
      paste0(
        "No zero-flow periods found: run find_zero_flow() first ",
        "(approach = \"manual\" works when you know when flow stopped)."
      ),
      call. = FALSE
    )
  }

  # Validate explicitly supplied numeric arguments before fallback resolution.
  if (!is.null(k)) {
    k <- positive_number(k, "k")
  }
  if (!is.null(probe_spacing)) {
    probe_spacing <- positive_number(probe_spacing, "probe_spacing")
  }
  if (!is.null(heat_pulse_duration)) {
    heat_pulse_duration <- positive_number(
      heat_pulse_duration,
      "heat_pulse_duration"
    )
  }
  if (!is.null(window_minutes)) {
    window_minutes <- positive_number(window_minutes, "window_minutes")
  }

  t0 <- first_present(
    heat_pulse_duration,
    x$tree$probe$heat_pulse_duration,
    x$tree$device$heat_pulse_duration
  )
  if (is.null(t0)) {
    stop("Give `heat_pulse_duration` (s).", call. = FALSE)
  }
  t0 <- positive_number(t0, "heat_pulse_duration")

  wood_k_actual <- x$tree$wood$derived_properties$thermal_diffusivity_actual_cm2_s
  wood_k_default <- x$tree$wood$wood_constants$thermal_diffusivity_default_cm2_s
  device_k <- x$tree$device$k

  probe_x <- x$tree$probe$required_parameters$x
  device_spacing <- x$tree$device$probe_spacing

  if (solve_for == "k") {
    spacing <- first_present(probe_spacing, probe_x, device_spacing)
    if (is.null(spacing)) {
      stop(
        "Give `probe_spacing` (cm) or supply `probe` to sapflow().",
        call. = FALSE
      )
    }
    spacing <- positive_number(spacing, "probe_spacing")

    assumed <- first_present(k, wood_k_actual, wood_k_default, device_k)
    if (!is.null(assumed)) {
      assumed <- positive_number(assumed, "k")
    }
    unit <- "cm^2/s"
  } else {
    k_use <- first_present(k, wood_k_actual, wood_k_default, device_k)
    if (is.null(k_use)) {
      stop("Give `k` (cm^2/s) or supply `wood` to sapflow().", call. = FALSE)
    }
    k_use <- positive_number(k_use, "k")

    assumed <- first_present(probe_spacing, probe_x, device_spacing)
    if (!is.null(assumed)) {
      assumed <- positive_number(assumed, "probe_spacing")
    }
    unit <- "cm"
  }

  window <- window_minutes %||% config_value(x, "tmax_estimate.window_minutes")
  if (is.null(window)) {
    stop("Give `window_minutes`.", call. = FALSE)
  }
  window <- positive_number(window, "window_minutes")

  anchors <- x$zero_flow$anchors
  anchors <- anchors[!is.na(anchors$timestamp), , drop = FALSE]
  if (nrow(anchors) == 0L) {
    stop("No usable peak times in the zero-flow periods.", call. = FALSE)
  }

  anc_sec <- as.numeric(anchors$timestamp)
  anc_ord <- order(anc_sec)
  anc_sec <- anc_sec[anc_ord]
  if ("date" %in% names(anchors)) {
    anc_dates <- anchors$date[anc_ord]
  } else {
    tz_use <- x$tree$site$tz %||% "UTC"
    anc_dates <- as.Date(anchors$timestamp[anc_ord], tz = tz_use)
  }
  n_anchors <- as.integer(length(anc_sec))

  vel <- x$velocity
  if ("quality_flag" %in% names(vel)) {
    vel <- vel[!(vel$quality_flag %in% "ERROR"), , drop = FALSE]
  }
  vel <- vel[!is.na(vel$datetime), , drop = FALSE]
  if (nrow(vel) == 0L) {
    stop("No usable peak times in the zero-flow periods.", call. = FALSE)
  }

  # Match each velocity timestamp to its nearest zero-flow anchor in O(N log M).
  vel_sec <- as.numeric(vel$datetime)
  idx <- findInterval(vel_sec, anc_sec)
  left_idx <- pmax(idx, 1L)
  right_idx <- pmin(idx + 1L, length(anc_sec))
  d_left <- abs(vel_sec - anc_sec[left_idx])
  d_right <- abs(vel_sec - anc_sec[right_idx])
  use_right <- d_right < d_left
  nearest_idx <- ifelse(use_right, right_idx, left_idx)
  nearest_dist <- ifelse(use_right, d_right, d_left)

  in_window <- nearest_dist <= (window * 60)
  if (!any(in_window)) {
    stop("No usable peak times in the zero-flow periods.", call. = FALSE)
  }

  vel <- vel[in_window, , drop = FALSE]
  nearest_dates <- anc_dates[nearest_idx[in_window]]

  # Keep one row per pulse_id and sensor_position, preferring rows that carry a
  # peak time: calculated velocities repeat tm on every method row, but imported
  # ones (e.g. Implexx) record it only on the Tmax rows.
  has_tm <- is.finite(vel$tm_down_sec)
  if ("tm_up_sec" %in% names(vel)) has_tm <- has_tm | is.finite(vel$tm_up_sec)
  tm_first <- order(!has_tm)
  vel <- vel[tm_first, , drop = FALSE]
  nearest_dates <- nearest_dates[tm_first]
  dedup_key <- paste(vel$pulse_id, vel$sensor_position, sep = "\x1f")
  keep <- !duplicated(dedup_key)
  vel <- vel[keep, , drop = FALSE]
  nearest_dates <- nearest_dates[keep]

  solve_tm <- function(tm_vec) {
    if (is.logical(tm_vec) && all(is.na(tm_vec))) {
      tm_vec <- as.numeric(tm_vec)
    }
    if (solve_for == "k") {
      k_from_tm(tm_vec, spacing, t0)
    } else {
      spacing_from_tm(tm_vec, k_use, t0)
    }
  }

  parts <- list()

  tm_down <- vel$tm_down_sec
  est_down <- solve_tm(tm_down)
  ok_down <- is.finite(est_down)
  if (any(ok_down)) {
    parts[[length(parts) + 1L]] <- tibble::tibble(
      datetime = vel$datetime[ok_down],
      pulse_id = vel$pulse_id[ok_down],
      sensor_position = as.character(vel$sensor_position[ok_down]),
      needle = rep("downstream", sum(ok_down)),
      anchor_date = nearest_dates[ok_down],
      tm_sec = as.numeric(tm_down[ok_down]),
      estimate = est_down[ok_down]
    )
  }

  has_up <- "tm_up_sec" %in% names(vel) &&
    is.numeric(vel$tm_up_sec) &&
    any(is.finite(vel$tm_up_sec))
  if (has_up) {
    tm_up <- vel$tm_up_sec
    est_up <- solve_tm(tm_up)
    ok_up <- is.finite(est_up)
    if (any(ok_up)) {
      parts[[length(parts) + 1L]] <- tibble::tibble(
        datetime = vel$datetime[ok_up],
        pulse_id = vel$pulse_id[ok_up],
        sensor_position = as.character(vel$sensor_position[ok_up]),
        needle = rep("upstream", sum(ok_up)),
        anchor_date = nearest_dates[ok_up],
        tm_sec = as.numeric(tm_up[ok_up]),
        estimate = est_up[ok_up]
      )
    }
  }

  if (length(parts) == 0L) {
    stop("No usable peak times in the zero-flow periods.", call. = FALSE)
  }

  pulses <- do.call(rbind, parts)
  pulses <- tibble::as_tibble(pulses)

  if (nrow(pulses) == 0L) {
    stop("No usable peak times in the zero-flow periods.", call. = FALSE)
  }

  # Build per-(sensor_position, needle) summary ordered outer before inner,
  # downstream before upstream.
  grp_key <- paste(pulses$sensor_position, pulses$needle, sep = "\x1f")
  grp_split <- split(seq_len(nrow(pulses)), grp_key)

  summary_rows <- lapply(grp_split, function(rows) {
    est <- pulses$estimate[rows]
    tm_s <- pulses$tm_sec[rows]
    tibble::tibble(
      sensor_position = pulses$sensor_position[rows[1L]],
      needle = pulses$needle[rows[1L]],
      n = as.integer(length(rows)),
      tm_median_sec = stats::median(tm_s),
      estimate_median = stats::median(est),
      estimate_q25 = as.numeric(stats::quantile(est, probs = 0.25, names = FALSE)),
      estimate_q75 = as.numeric(stats::quantile(est, probs = 0.75, names = FALSE))
    )
  })
  summary_tbl <- tibble::as_tibble(do.call(rbind, summary_rows))

  sensor_rank <- match(summary_tbl$sensor_position, c("outer", "inner"))
  sensor_rank[is.na(sensor_rank)] <- 3L
  needle_rank <- match(summary_tbl$needle, c("downstream", "upstream"))
  needle_rank[is.na(needle_rank)] <- 3L
  ord <- order(
    sensor_rank,
    summary_tbl$sensor_position,
    needle_rank,
    summary_tbl$needle
  )
  summary_tbl <- summary_tbl[ord, , drop = FALSE]

  if (!is.null(assumed)) {
    summary_tbl$difference_percent <-
      100 * (summary_tbl$estimate_median - assumed) / assumed
  }

  inputs <- if (solve_for == "k") {
    list(
      probe_spacing = spacing,
      heat_pulse_duration = t0,
      window_minutes = window,
      n_anchors = n_anchors
    )
  } else {
    list(
      k = k_use,
      heat_pulse_duration = t0,
      window_minutes = window,
      n_anchors = n_anchors
    )
  }

  structure(
    list(
      solve_for = solve_for,
      unit = unit,
      estimate = stats::median(pulses$estimate),
      assumed = assumed,
      inputs = inputs,
      summary = summary_tbl,
      pulses = pulses
    ),
    class = "tmax_estimate"
  )
}

#' Print a zero-flow peak-time estimate
#'
#' @param x An object of class `"tmax_estimate"` returned by
#'   [estimate_from_tmax()].
#' @param ... Additional arguments (currently unused).
#'
#' @return `x`, invisibly.
#' @export
print.tmax_estimate <- function(x, ...) {
  header <- if (identical(x$solve_for, "k")) {
    "Thermal diffusivity from zero-flow peak times"
  } else {
    "Needle spacing from zero-flow peak times"
  }

  fmt_val <- function(val) {
    if (identical(x$solve_for, "k")) {
      format(signif(val, 5), scientific = FALSE, trim = TRUE)
    } else {
      sprintf("%.3f", val)
    }
  }

  cat(header, "\n", sep = "")
  cat(sprintf("  Median estimate: %s %s\n", fmt_val(x$estimate), x$unit))

  if (!is.null(x$assumed)) {
    diff_pct <- 100 * (x$estimate - x$assumed) / x$assumed
    cat(sprintf(
      "  Assumed value:   %s %s (%+.1f%%)\n",
      fmt_val(x$assumed),
      x$unit,
      diff_pct
    ))
  }

  n_obs <- as.integer(nrow(x$pulses))
  n_pulses <- as.integer(length(unique(x$pulses$pulse_id)))
  n_anchors <- as.integer(x$inputs$n_anchors)
  obs_word <- if (n_obs == 1L) "peak time" else "peak times"
  pulse_word <- if (n_pulses == 1L) "pulse" else "pulses"
  anchor_word <- if (n_anchors == 1L) "anchor" else "anchors"

  cat(sprintf(
    "  Based on:        %s %s (%s %s) near %s zero-flow %s\n",
    format_count(n_obs),
    obs_word,
    format_count(n_pulses),
    pulse_word,
    format_count(n_anchors),
    anchor_word
  ))

  tbl <- as.data.frame(x$summary)
  tbl$tm_median_sec <- round(tbl$tm_median_sec, 2)
  if (identical(x$solve_for, "k")) {
    tbl$estimate_median <- signif(tbl$estimate_median, 5)
    tbl$estimate_q25 <- signif(tbl$estimate_q25, 5)
    tbl$estimate_q75 <- signif(tbl$estimate_q75, 5)
  } else {
    tbl$estimate_median <- round(tbl$estimate_median, 3)
    tbl$estimate_q25 <- round(tbl$estimate_q25, 3)
    tbl$estimate_q75 <- round(tbl$estimate_q75, 3)
  }
  if ("difference_percent" %in% names(tbl)) {
    tbl$difference_percent <- round(tbl$difference_percent, 1)
  }

  cat("\n")
  print(tbl, row.names = FALSE)
  invisible(x)
}

#' Plot a zero-flow peak-time estimate
#'
#' Produces boxplots of zero-flow peak-time estimates grouped by sensor
#' position and needle, with a dashed horizontal reference line at the assumed
#' value currently in use when available.
#'
#' @param x An object of class `"tmax_estimate"` returned by
#'   [estimate_from_tmax()].
#' @param ... Additional arguments (currently unused).
#'
#' @return A `ggplot2` object.
#' @export
plot.tmax_estimate <- function(x, ...) {
  plot_data <- x$pulses

  present_sensors <- unique(plot_data$sensor_position)
  sensor_levels <- c(
    intersect(c("outer", "inner"), present_sensors),
    setdiff(present_sensors, c("outer", "inner"))
  )
  plot_data$sensor_position <- factor(
    plot_data$sensor_position,
    levels = sensor_levels
  )

  present_needles <- unique(plot_data$needle)
  needle_levels <- c(
    intersect(c("downstream", "upstream"), present_needles),
    setdiff(present_needles, c("downstream", "upstream"))
  )
  plot_data$needle <- factor(plot_data$needle, levels = needle_levels)

  is_k <- identical(x$solve_for, "k")
  title_text <- if (is_k) {
    "Thermal diffusivity at zero flow"
  } else {
    "Needle spacing at zero flow"
  }

  n_obs <- as.integer(nrow(plot_data))
  n_anchors <- as.integer(x$inputs$n_anchors)
  obs_word <- if (n_obs == 1L) "peak time" else "peak times"
  anchor_word <- if (n_anchors == 1L) "anchor" else "anchors"

  subtitle_text <- sprintf(
    "Estimates from %s %s near %s zero-flow %s",
    format_count(n_obs),
    obs_word,
    format_count(n_anchors),
    anchor_word
  )
  if (!is.null(x$assumed)) {
    subtitle_text <- paste0(subtitle_text, "; dashed line: value in use")
  }

  y_label <- if (is_k) {
    expression(k ~ (cm^2 ~ s^-1))
  } else {
    "Needle distance (cm)"
  }

  # Bind aesthetics locally to avoid R CMD check global-variable notes.
  sensor_position <- NULL
  estimate <- NULL
  needle <- NULL

  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = sensor_position, y = estimate, fill = needle)
  ) +
    ggplot2::geom_boxplot(
      position = ggplot2::position_dodge(width = 0.75),
      width = 0.6,
      alpha = 0.85,
      outlier.alpha = 0.5
    ) +
    ggplot2::scale_fill_manual(
      values = c(downstream = "#1b6ca8", upstream = "#e08e0b")
    ) +
    ggplot2::labs(
      title = title_text,
      subtitle = subtitle_text,
      x = "Sensor position",
      y = y_label,
      fill = "Needle"
    ) +
    ggplot2::theme_classic()

  if (!is.null(x$assumed)) {
    p <- p + ggplot2::geom_hline(
      yintercept = x$assumed,
      linetype = "dashed",
      colour = "#333333"
    )
  }

  p
}
