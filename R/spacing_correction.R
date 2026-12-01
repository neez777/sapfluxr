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
#'   sensor's offset is the lowest velocity in the segment (to 0.1 cm hr^-1^).
#' * `"gradient"`: the offset changes linearly between zero-flow anchors,
#'   avoiding steps at segment boundaries. The reference sensor's anchor
#'   offsets are used for both sensors.
#'
#' Maths (how the offset becomes a correction):
#' * `"burgess"`: Vc = a Vh + b, with a and b from the misaligned-probe
#'   solution of Burgess et al. (2001); offsets beyond +/-5 cm hr^-1^ fall
#'   back to a plain subtraction.
#' * `"linear"`: Vc = Vh - offset.
#'
#' Rows whose offset is beyond `burgess.fallback_threshold_cm_hr` (5 cm
#' hr^-1^) are flagged `WARNING` (`offset_beyond_correction`): the needles may
#' need reinstalling.
#'
#' @param x A `sapflow` object after [find_zero_flow()].
#' @param model `"segment"` or `"gradient"`.
#' @param math `"burgess"` or `"linear"`.
#' @param edge For `"gradient"`: before the first and after the last anchor,
#'   `"extend"` the nearest anchor's offset or apply no correction
#'   (`"zero"`).
#' @param measurement_time Time after the pulse at which the Burgess
#'   coefficients are evaluated, s. Default from
#'   `burgess.default_midpoint_time_s`.
#'
#' @return `x` with `vh_spacing_cm_hr`, `spacing_a`, `spacing_b` and
#'   `zero_offset_cm_hr` on the HRM rows.
#' @section Prerequisites: [find_zero_flow()]; the gradient model needs
#'   anchors (stable, manual or cut-stem approaches).
#' @references
#' Burgess S.S.O. et al. (2001) Tree Physiology 21, 589-598.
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
                            math = c("burgess", "linear"),
                            edge = c("extend", "zero"), measurement_time = NULL) {
  model <- match.arg(model)
  math <- match.arg(math)
  edge <- match.arg(edge)
  x <- begin_step(x, "correct_spacing")
  args <- list(model = model, math = math, edge = edge,
               measurement_time = measurement_time)

  method <- x$zero_flow$reference$method %||% config_value(x, "zero_flow.reference_method")
  v <- x$velocity
  hrm <- v$method == method & v$sensor_position %in% c("outer", "inner")
  if (!any(hrm)) {
    stop("There are no ", method, " velocities to correct.", call. = FALSE)
  }
  if (model == "gradient" && nrow(x$zero_flow$anchors) == 0) {
    stop("The gradient model needs zero-flow anchors: use find_zero_flow() ",
         "with approach \"stable\", \"manual\" or \"cut_stem\".", call. = FALSE)
  }

  t_meas <- resolve_arg(measurement_time, x, "burgess.default_midpoint_time_s")
  vp <- list(k = NA_real_, probe_spacing = NA_real_)
  lookup <- NULL
  if (math == "burgess") {
    vp <- x$tree$velocity_parameters %||% velocity_parameters(x)
    lookup <- calculate_burgess_coefficients(k = vp$k, x = vp$probe_spacing, t = t_meas)
  }

  corrected <- rep(NA_real_, nrow(v))
  a <- rep(NA_real_, nrow(v))
  b <- rep(NA_real_, nrow(v))
  offset <- rep(NA_real_, nrow(v))

  for (sensor in c("outer", "inner")) {
    rows <- which(hrm & v$sensor_position == sensor)
    if (length(rows) == 0) next
    result <- if (model == "segment") {
      spacing_segment(v$datetime[rows], v$vh_cm_hr[rows], x$zero_flow$breaks,
                      math, lookup, x$tree$site$tz)
    } else {
      spacing_gradient(v$datetime[rows], v$vh_cm_hr[rows], x$zero_flow$anchors,
                       math, lookup, edge)
    }
    corrected[rows] <- result$corrected
    a[rows] <- result$a
    b[rows] <- result$b
    offset[rows] <- result$offset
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
                         probe_spacing = vp$probe_spacing, measurement_time = t_meas)
  x <- record_step(x, "correct_spacing", args = args)
  validate_sapflow(x)
}

#' Segment-model spacing correction for one sensor
#'
#' Each segment's offset is its lowest velocity, rounded to 0.1 cm/hr.
#' Segments run from just before the first reading to each break (midnight
#' starting the break date, site time) and on to just after the last reading.
#'
#' @param datetime,vh Times and current velocities of one sensor.
#' @param breaks Dates starting new segments.
#' @param math `"burgess"` or `"linear"`.
#' @param lookup Burgess coefficient table.
#' @param tz Site time zone.
#' @return List of `corrected`, `a`, `b` and `offset` vectors.
#' @keywords internal
#' @noRd
spacing_segment <- function(datetime, vh, breaks, math, lookup, tz) {
  n <- length(vh)
  out <- list(corrected = vh, a = rep(NA_real_, n), b = rep(NA_real_, n),
              offset = rep(NA_real_, n))

  cuts <- as.POSIXct(as.character(sort(breaks)), tz = tz)
  starts <- c(min(datetime, na.rm = TRUE) - 1, cuts)
  ends <- c(cuts, max(datetime, na.rm = TRUE) + 1)

  for (i in seq_along(starts)) {
    in_segment <- datetime > starts[i] & datetime <= ends[i]
    values <- vh[in_segment]
    values <- values[is.finite(values)]
    if (length(values) == 0) next

    zero_vh <- round(min(values), 1)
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
  out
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
