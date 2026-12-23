# Spacing (probe misalignment) correction of HRM velocities.
#
# Ported from legacy apply_spacing_correction(), apply_manual_spacing_correction()
# and apply_gradient_offset_correction(), using the same Burgess coefficient
# table, so corrected values match legacy-0.9.3. Only HRM is corrected
# (Grant, 2026-11-30); other methods are brought into line by calibration.
# As in legacy, the gradient model applies the reference sensor's anchor
# offsets to both sensors (Grant, 2026-12-01).

#' Correct HRM velocities for probe misalignment
#'
#' Needles that are not exactly the nominal distance from the heater make HRM
#' read a non-zero velocity when sap flow is zero. Using the zero-flow
#' periods found by [find_zero_flow()], this step removes that offset from the
#' HRM velocities of both sensors.
#'
#' Models (how the offset changes through time):
#' * `"segment"`: a constant offset within each segment between breaks. Each
#'   sensor's offset is the lowest velocity in the segment (to 0.1 cm/hr),
#'   or a low percentile of its velocities (`segment_percentile`) so that a
#'   few low outliers do not set it. An offset can also be typed for any
#'   segment (`segment_offsets`).
#' * `"gradient"`: the offsets measured on the zero-flow days (the anchors in
#'   `x$zero_flow$anchors`) are joined by straight lines, which avoids steps
#'   between segments. They are measured on one sensor, the outer one unless
#'   the `zero_flow.reference_sensor` setting says otherwise, and used for
#'   both.
#'
#' Maths (how the offset becomes a correction):
#' * `"burgess"`: Vc = a Vh + b, with a and b from the misaligned-probe
#'   solution of Burgess et al. (2001); offsets beyond +/-5 cm/hr fall
#'   back to a plain subtraction.
#' * `"linear"`: Vc = Vh - offset.
#' * `"tmax_geometry"`: the actual distances of the downstream and upstream
#'   needles, xd and xu, are found in situ from their times to peak at zero
#'   flow (Ren et al. 2017), using the finite-pulse Tmax solution of
#'   Kluitenberg & Ham (2004). HRM is then recalculated for those distances
#'   with the misaligned-probe solution of Burgess et al. (2001),
#'   Vc = 2x/(xd + xu) Vh + (xd - xu)/(2(t - t0/2)).
#'   This needs raw temperature traces (for the upstream time to peak) and a
#'   thermal diffusivity measured independently: k and the distances cannot
#'   both be found from the same peaks. `model` is ignored; one pair of
#'   distances per sensor applies to the whole record, and the distances are
#'   stored in `x$tree$spacing$distances`.
#'
#' Rows whose offset is beyond `burgess.fallback_threshold_cm_hr`
#' (5 cm/hr) are flagged `WARNING` (`offset_beyond_correction`): the needles may
#' need reinstalling.
#'
#' @param x A `sapflow` object after [find_zero_flow()].
#' @param model `"segment"` or `"gradient"`.
#' @param math `"burgess"`, `"linear"` or `"tmax_geometry"`.
#' @param edge For `"gradient"`: what to do before the first zero-flow day and
#'   after the last. `"extend"` keeps using the nearest day's offset; `"zero"`
#'   applies no correction.
#' @param measurement_time Time after the pulse at which the Burgess
#'   coefficients are evaluated, s. Default from the
#'   `burgess.default_midpoint_time_s` setting (80, the middle of the HRM
#'   window).
#' @param segment_percentile For `"segment"`: the percentile of each
#'   segment's velocities taken as its offset, from 0 (the lowest reading)
#'   to 100. One value for every segment, or one per segment in time order.
#'   For example 5 sets aside the lowest 5% of readings, the value 95% of
#'   readings lie above. Default from `spacing.segment_percentile` (0).
#' @param segment_offsets For `"segment"`: offsets you set, cm/hr, as a
#'   list named by sensor with one value per segment, `NA` to keep the
#'   calculated offset. For example `list(outer = c(NA, -0.4, NA))` sets the
#'   outer sensor's second segment to -0.4. With the Burgess maths they are
#'   rounded to 0.1 cm/hr, the step of its coefficient table.
#'
#' @return `x` with `vh_spacing_cm_hr`, `spacing_a`, `spacing_b` and
#'   `zero_offset_cm_hr` on the HRM rows. For `"segment"`,
#'   `x$tree$spacing$segments` lists each segment and sensor: its first and
#'   last reading, `n_readings`, `minimum`, `percentile`, the `calculated`
#'   offset, any `manual` offset and the `offset` used.
#' @section Prerequisites: [find_zero_flow()]; the gradient model needs
#'   anchors (stable, manual or cut-stem approaches).
#' @references
#' Burgess S.S.O., Adams M.A., Turner N.C., Beverly C.R., Ong C.K., Khan A.A.H.
#'   & Bleby T.M. (2001) An improved heat pulse method to measure low and
#'   reverse rates of sap flow in woody plants. *Tree Physiology* 21, 589-598.
#'   \doi{10.1093/treephys/21.9.589}
#'
#' Kluitenberg G.J. & Ham J.M. (2004) Improved theory for calculating sap flow
#'   with the heat pulse method. *Agricultural and Forest Meteorology* 126,
#'   169-173. \doi{10.1016/j.agrformet.2004.05.008}
#'
#' Ren R., Liu G., Wen M., Horton R., Li B. & Si B. (2017) The effects of probe
#'   misalignment on sap flux density measurements and in situ probe spacing
#'   correction methods. *Agricultural and Forest Meteorology* 232, 176-185.
#'   \doi{10.1016/j.agrformet.2016.08.009}
#'
#' @seealso [find_zero_flow()], [correct_wound()]
#' @export
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-01 00:00", tz = "UTC") + 0:143 * 1800,
#'   pulse_id = 1:144, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = -0.4 + 5 * pmax(0, sin((0:143 %% 48 - 12) / 48 * 2 * pi))
#' )
#' x <- sapflow(velocity = vh, probe = "symmetrical", site = list(tz = "UTC"))
#' x <- find_zero_flow(x, sources = "velocity", min_segment_days = 1)
#' x <- correct_spacing(x, model = "gradient", math = "linear")
#' range(velocity(x)$zero_offset_cm_hr)
correct_spacing <- function(x, model = c("segment", "gradient"),
                            math = c("burgess", "linear", "tmax_geometry"),
                            edge = c("extend", "zero"), measurement_time = NULL,
                            segment_percentile = NULL, segment_offsets = NULL) {
  model <- match.arg(model)
  math <- match.arg(math)
  edge <- match.arg(edge)
  x <- begin_step(x, "correct_spacing")
  args <- list(model = model, math = math, edge = edge,
               measurement_time = measurement_time,
               segment_percentile = segment_percentile,
               segment_offsets = segment_offsets)

  method <- x$zero_flow$reference$method %||% config_value(x, "zero_flow.reference_method")
  v <- x$velocity
  hrm <- v$method == method & v$sensor_position %in% c("outer", "inner")
  if (!any(hrm)) {
    stop("There are no ", method, " velocities to correct.", call. = FALSE)
  }
  if ((model == "gradient" || math == "tmax_geometry") &&
      nrow(x$zero_flow$anchors) == 0) {
    stop("The gradient model needs zero-flow anchors: use find_zero_flow() ",
         "with approach \"stable\", \"manual\" or \"cut_stem\".", call. = FALSE)
  }

  segmented <- model == "segment" && math != "tmax_geometry"
  bounds <- NULL
  if (segmented) {
    bounds <- segment_bounds(v$datetime[hrm], x$zero_flow$breaks, x$tree$site$tz)
    segment_percentile <- check_segment_percentile(
      resolve_arg(segment_percentile, x, "spacing.segment_percentile"), nrow(bounds)
    )
    segment_offsets <- check_segment_offsets(segment_offsets, nrow(bounds))
  } else if (!is.null(segment_percentile) || !is.null(segment_offsets)) {
    warning("`segment_percentile` and `segment_offsets` are only used by the ",
            "segment model; ignored.", call. = FALSE)
  }

  t_meas <- resolve_arg(measurement_time, x, "burgess.default_midpoint_time_s")
  vp <- list(k = NA_real_, probe_spacing = NA_real_)
  lookup <- NULL
  distances <- NULL
  if (math %in% c("burgess", "tmax_geometry")) {
    vp <- x$tree$velocity_parameters %||% velocity_parameters(x)
  }
  if (math == "burgess") {
    lookup <- calculate_burgess_coefficients(k = vp$k, x = vp$probe_spacing, t = t_meas)
  }
  if (math == "tmax_geometry") {
    distances <- needle_distances(x, method, vp)
  }

  corrected <- rep(NA_real_, nrow(v))
  a <- rep(NA_real_, nrow(v))
  b <- rep(NA_real_, nrow(v))
  offset <- rep(NA_real_, nrow(v))
  segments <- list()

  for (sensor in c("outer", "inner")) {
    rows <- which(hrm & v$sensor_position == sensor)
    if (length(rows) == 0) next
    result <- if (math == "tmax_geometry") {
      d <- distances[distances$sensor_position == sensor, ]
      spacing_tmax_geometry(v$vh_cm_hr[rows], d$x_down_cm, d$x_up_cm,
                            vp$probe_spacing, t_meas, vp$heat_pulse_duration)
    } else if (model == "segment") {
      spacing_segment(v$datetime[rows], v$vh_cm_hr[rows], bounds, math, lookup,
                      percentile = segment_percentile,
                      manual = segment_offsets[[sensor]])
    } else {
      spacing_gradient(v$datetime[rows], v$vh_cm_hr[rows], x$zero_flow$anchors,
                       math, lookup, edge)
    }
    corrected[rows] <- result$corrected
    a[rows] <- result$a
    b[rows] <- result$b
    offset[rows] <- result$offset
    if (!is.null(result$segments)) {
      segments[[sensor]] <- tibble::add_column(result$segments,
                                               sensor_position = sensor, .after = 1)
    }
  }

  v$vh_spacing_cm_hr <- corrected
  v$spacing_a <- a
  v$spacing_b <- b
  v$zero_offset_cm_hr <- offset
  v <- refresh_vh_current(v)
  x$velocity <- v[intersect(velocity_schema()$column, names(v))]

  limit <- config_value(x, "burgess.fallback_threshold_cm_hr")
  beyond <- !is.na(offset) & abs(offset) > limit
  if (any(beyond)) {
    x <- add_flags(x, v[beyond, c("pulse_id", "method", "sensor_position")],
                   "WARNING", "offset_beyond_correction", "correct_spacing")
    warning("Zero-flow offsets beyond ", limit, " cm/hr on ",
            paste(unique(v$sensor_position[beyond]), collapse = " and "),
            ": the needles may be badly misaligned and need reinstalling.",
            call. = FALSE)
  }

  x$tree$spacing <- list(model = model, math = math, k = vp$k,
                         probe_spacing = vp$probe_spacing, measurement_time = t_meas,
                         distances = distances,
                         segments = if (length(segments)) dplyr::bind_rows(segments))
  x <- record_step(x, "correct_spacing", args = args)
  validate_sapflow(x)
}

#' Needle distances from the time to peak at zero flow
#'
#' Zero-flow pulses are those in the predawn window on each stable or manual
#' anchor date, and every pulse from a cut-stem anchor onward. Their mean
#' downstream and upstream times to peak give the needle distances through
#' the Kluitenberg & Ham zero-flow relation (`spacing_from_tm()`).
#'
#' @param x A `sapflow` object with zero-flow anchors.
#' @param method Reference method whose rows carry the peak times.
#' @param vp Velocity parameters (k, nominal spacing, pulse duration).
#' @return Tibble with sensor_position, x_down_cm, x_up_cm, tm_down_s,
#'   tm_up_s and n_pulses.
#' @keywords internal
#' @noRd
needle_distances <- function(x, method, vp) {
  v <- x$velocity
  if (!all(c("tm_down_sec", "tm_up_sec") %in% names(v)) ||
      all(is.na(v$tm_up_sec))) {
    stop("Tmax-geometry spacing needs each needle's time to peak, which is ",
         "calculated from raw temperature traces by calc_velocity().",
         call. = FALSE)
  }
  anchors <- x$zero_flow$anchors
  tz <- x$tree$site$tz
  rows <- v[v$method == method, c("datetime", "sensor_position", "tm_down_sec",
                                  "tm_up_sec")]

  on_dates <- anchors$date[anchors$approach != "cut_stem"]
  window <- config_value(x, "predawn.window")
  hours <- resolve_predawn_hours(window, mode = "static")
  hour <- as.integer(format(rows$datetime, "%H", tz = tz))
  zero <- as.Date(rows$datetime, tz = tz) %in% on_dates & hour %in% hours
  cut <- anchors$timestamp[anchors$approach == "cut_stem"]
  if (length(cut) > 0) zero <- zero | rows$datetime >= min(cut)

  out <- lapply(c("outer", "inner"), function(sensor) {
    z <- rows[zero & rows$sensor_position == sensor, , drop = FALSE]
    tm_down <- mean(z$tm_down_sec, na.rm = TRUE)
    tm_up <- mean(z$tm_up_sec, na.rm = TRUE)
    tibble::tibble(
      sensor_position = sensor,
      x_down_cm = spacing_from_tm(tm_down, vp$k, vp$heat_pulse_duration),
      x_up_cm = spacing_from_tm(tm_up, vp$k, vp$heat_pulse_duration),
      tm_down_s = tm_down, tm_up_s = tm_up,
      n_pulses = sum(!is.na(z$tm_down_sec))
    )
  })
  out <- dplyr::bind_rows(out)
  if (any(out$n_pulses == 0) || anyNA(out$x_down_cm) || anyNA(out$x_up_cm)) {
    stop("Could not find the needle distances: no usable zero-flow pulses for ",
         paste(out$sensor_position[out$n_pulses == 0 | is.na(out$x_down_cm) |
                                      is.na(out$x_up_cm)], collapse = " and "),
         ". Check the zero-flow anchors.", call. = FALSE)
  }
  out
}

#' Tmax-geometry spacing correction for one sensor
#'
#' Vc = a Vh + b with a = 2x / (xd + xu) and
#' b = (xd - xu) / (2 (t - t0 / 2)) * 3600, the misaligned-probe HRM of
#' Burgess et al. (2001) written in terms of HRM at the nominal spacing x.
#'
#' @param vh Current velocities of one sensor, cm/hr.
#' @param x_down,x_up Needle distances, cm.
#' @param x_nominal Nominal spacing used to calculate `vh`, cm.
#' @param t_meas HRM measurement time, s.
#' @param t0 Heat pulse duration, s.
#' @return List of `corrected`, `a`, `b` and `offset` vectors.
#' @keywords internal
#' @noRd
spacing_tmax_geometry <- function(vh, x_down, x_up, x_nominal, t_meas, t0) {
  a <- 2 * x_nominal / (x_down + x_up)
  b <- (x_down - x_up) / (2 * (t_meas - t0 / 2)) * 3600
  n <- length(vh)
  list(corrected = a * vh + b, a = rep(a, n), b = rep(b, n),
       offset = rep(-b / a, n))
}

#' Segment-model spacing correction for one sensor
#'
#' Each segment's offset is a percentile of its readings (0, the lowest, by
#' default), rounded to 0.1 cm/hr, unless an offset is given for it.
#'
#' @param datetime,vh Times and current velocities of one sensor.
#' @param bounds Segment boundaries from `segment_bounds()`.
#' @param math `"burgess"` or `"linear"`.
#' @param lookup Burgess coefficient table.
#' @param percentile Percentile per segment (0-100; recycled).
#' @param manual Offsets per segment, cm/hr; `NA` uses the percentile.
#' @return List of `corrected`, `a`, `b` and `offset` vectors and
#'   `segments`, a tibble with one row per segment.
#' @keywords internal
#' @noRd
spacing_segment <- function(datetime, vh, bounds, math, lookup,
                            percentile = 0, manual = NULL) {
  n <- length(vh)
  out <- list(corrected = vh, a = rep(NA_real_, n), b = rep(NA_real_, n),
              offset = rep(NA_real_, n))

  n_seg <- nrow(bounds)
  percentile <- rep_len(percentile, n_seg)
  manual <- if (is.null(manual)) rep(NA_real_, n_seg) else manual
  segments <- vector("list", n_seg)

  for (i in seq_len(n_seg)) {
    in_segment <- datetime > bounds$start[i] & datetime <= bounds$end[i]
    seg_times <- datetime[in_segment & is.finite(vh)]
    values <- vh[in_segment]
    values <- values[is.finite(values)]
    calculated <- if (length(values) == 0) NA_real_ else round(
      stats::quantile(values, percentile[i] / 100, names = FALSE, type = 7), 1
    )
    # A typed offset replaces the calculated one. The Burgess table steps by
    # 0.1 cm/hr, so its offsets are rounded to that.
    zero_vh <- if (is.finite(manual[i])) {
      if (math == "burgess") round(manual[i], 1) else manual[i]
    } else calculated
    segments[[i]] <- tibble::tibble(
      segment = i,
      first_reading = if (length(seg_times)) min(seg_times) else datetime[NA_integer_],
      last_reading = if (length(seg_times)) max(seg_times) else datetime[NA_integer_],
      n_readings = length(values),
      minimum = if (length(values)) min(values) else NA_real_,
      percentile = percentile[i],
      calculated = calculated,
      manual = manual[i],
      offset = zero_vh
    )
    if (!is.finite(zero_vh)) next

    coef <- tryCatch({
      if (math == "linear") list(coef_a = 1, coef_b = -zero_vh) else
        suppressMessages(get_correction_coefficients(
          zero_vh = zero_vh, lookup_table = lookup, verbose = FALSE))
    }, error = function(e) {
      warning("Segment ", i, " not corrected: ", conditionMessage(e), call. = FALSE)
      NULL
    })
    if (is.null(coef)) next

    out$corrected[in_segment] <- coef$coef_a * vh[in_segment] + coef$coef_b
    out$a[in_segment] <- coef$coef_a
    out$b[in_segment] <- coef$coef_b
    out$offset[in_segment] <- zero_vh
  }
  out$segments <- dplyr::bind_rows(segments)
  out
}

#' Segment boundaries from break dates
#'
#' Segments run from just before the first reading to each break (midnight
#' starting the break date, site time) and on to just after the last reading.
#'
#' @param datetime Reading times.
#' @param breaks Dates starting new segments.
#' @param tz Site time zone.
#' @return Data frame of `start` (excluded) and `end` (included), one row per
#'   segment.
#' @keywords internal
#' @noRd
segment_bounds <- function(datetime, breaks, tz) {
  cuts <- as.POSIXct(as.character(sort(unique(breaks))), tz = tz)
  first <- min(datetime, na.rm = TRUE)
  last <- max(datetime, na.rm = TRUE)
  # Breaks outside the record make no segment of their own. A break at the
  # first reading leaves it a segment of its own, as in legacy.
  cuts <- cuts[cuts >= first & cuts < last]
  data.frame(start = c(first - 1, cuts), end = c(cuts, last + 1))
}

#' Check the segment percentiles
#'
#' @param percentile One percentile, or one per segment.
#' @param n_segments Number of segments.
#' @return `percentile`, one per segment.
#' @keywords internal
#' @noRd
check_segment_percentile <- function(percentile, n_segments) {
  percentile <- unlist(percentile, use.names = FALSE)
  if (!is.numeric(percentile) || anyNA(percentile) || any(percentile < 0 | percentile > 100)) {
    stop("`segment_percentile` must be numbers from 0 (the lowest reading) to 100.",
         call. = FALSE)
  }
  if (!length(percentile) %in% c(1L, n_segments)) {
    stop(sprintf("`segment_percentile` needs one value or one per segment (%d); it has %d.",
                 n_segments, length(percentile)), call. = FALSE)
  }
  rep_len(percentile, n_segments)
}

#' Check the offsets typed for segments
#'
#' @param offsets `NULL`, or a list named by sensor (`outer`, `inner`) of
#'   offsets in cm/hr, one per segment, `NA` where the calculated offset is
#'   kept.
#' @param n_segments Number of segments.
#' @return `offsets` with a numeric vector for each sensor given.
#' @keywords internal
#' @noRd
check_segment_offsets <- function(offsets, n_segments) {
  if (is.null(offsets)) return(list())
  if (!is.list(offsets) || is.null(names(offsets)) ||
      !all(names(offsets) %in% c("outer", "inner"))) {
    stop("`segment_offsets` must be a list named by sensor, for example ",
         "list(outer = c(NA, -0.4)).", call. = FALSE)
  }
  lapply(offsets, function(o) {
    if (!(is.numeric(o) || all(is.na(o))) || length(o) != n_segments) {
      stop(sprintf(paste("Each sensor's `segment_offsets` needs one value per",
                         "segment (%d), NA to keep the calculated offset."),
                   n_segments), call. = FALSE)
    }
    as.numeric(o)
  })
}

#' Gradient-model spacing correction for one sensor
#'
#' The offset is interpolated linearly between anchors; Burgess coefficients
#' come from the table entry nearest the offset (to 0.1 cm/hr).
#'
#' @param datetime,vh Times and current velocities of one sensor.
#' @param anchors Anchor table with `timestamp` and `vh_value`.
#' @param math `"burgess"` or `"linear"`.
#' @param lookup Burgess coefficient table.
#' @param edge `"extend"` or `"zero"`.
#' @return List of `corrected`, `a`, `b` and `offset` vectors.
#' @keywords internal
#' @noRd
spacing_gradient <- function(datetime, vh, anchors, math, lookup, edge) {
  if (nrow(anchors) == 0) {
    stop("The gradient model needs zero-flow anchors: use find_zero_flow() ",
         "with approach \"stable\", \"manual\" or \"cut_stem\".", call. = FALSE)
  }
  anchors <- anchors[order(anchors$timestamp), , drop = FALSE]
  offset <- if (nrow(anchors) == 1) {
    rep(anchors$vh_value, length(vh))
  } else {
    stats::approx(as.numeric(anchors$timestamp), anchors$vh_value,
                  xout = as.numeric(datetime), method = "linear",
                  rule = if (edge == "extend") 2 else 1)$y
  }
  if (edge == "zero") {
    outside <- datetime < min(anchors$timestamp) | datetime > max(anchors$timestamp)
    offset[outside | is.na(offset)] <- 0
  }

  if (math == "linear") {
    return(list(corrected = vh - offset, a = rep(1, length(vh)), b = -offset,
                offset = offset))
  }

  keys <- round(offset, 1)
  index <- match(as.character(keys), as.character(lookup$zero_vh))
  missing <- which(is.na(index) & !is.na(keys))
  for (i in missing) index[i] <- which.min(abs(lookup$zero_vh - keys[i]))
  a <- lookup$coef_a[index]
  b <- lookup$coef_b[index]
  corrected <- ifelse(is.na(index), vh, a * vh + b)
  list(corrected = corrected, a = a, b = b, offset = offset)
}
