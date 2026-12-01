# Plots of each pipeline stage, all on ggplot2::theme_classic(), and
# plot_data(), which returns the tidy data behind each plot so the Shiny app
# can draw interactive versions without repeating the wrangling.
#
# Drafted by the Antigravity CLI from a spec and reviewed.

utils::globalVariables(c(
  "date",
  "datetime",
  "direction",
  "hour",
  "jv_cm3_cm2_hr",
  "method",
  "primary",
  "q_total_l",
  "q_total_l_hr",
  "quality_flag",
  "rise_c",
  "secondary",
  "sensor_position",
  "stage",
  "time_s",
  "timestamp",
  "value",
  "vh_value"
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
#'   `"velocity"`, `"pulse"`, `"zero_flow"`, `"corrections"`, `"calibration"`,
#'   or `"flux"`.
#' @param ... Additional arguments passed to the underlying helper:
#'   - `"velocity"`: `column` (character, default `"vh_cm_hr"`), `methods`
#'     (character vector or `NULL`), `sensors` (character vector or `NULL`).
#'   - `"pulse"`: `pulse_id` (scalar pulse identifier or `NULL` for the median
#'     pulse present).
#'   - `"corrections"`: `method` (character, default `"HRM"`), `sensors`
#'     (character vector or `NULL`).
#'   - `"flux"`: `level` (`"daily"`, `"hourly"`, `"tree"`, or `"density"`).
#'
#' @return Depends on `what`:
#'   - `"velocity"`: a tibble with columns `datetime`, `pulse_id`, `method`,
#'     `sensor_position`, `value` (cm/hr), and `quality_flag`.
#'   - `"pulse"`: a tibble with columns `time_s` (seconds since heat pulse),
#'     `needle`, `sensor_position`, `direction`, and `rise_c` (degrees C),
#'     carrying the selected pulse identifier in attribute `"pulse_id"`.
#'   - `"zero_flow"`: a list with `series` (tibble of `datetime` and `value`
#'     in cm/hr), `anchors` (tibble of zero-flow anchors), and `breaks` (`Date`
#'     vector of segment boundaries).
#'   - `"corrections"`: a long tibble with columns `datetime`,
#'     `sensor_position`, `stage` (ordered factor of correction steps), and
#'     `value` (cm/hr).
#'   - `"calibration"`: a long tibble with columns `sensor_position`, `method`,
#'     `primary` (HRM heat velocity, cm/hr), and `secondary` (secondary method
#'     heat velocity, cm/hr), with the calibration fits tibble attached as
#'     attribute `"fits"`.
#'   - `"flux"`: the requested flux tibble (`daily` in L/day, `hourly` or
#'     `tree` in L/hr, or `density` in cm3/cm2/hr).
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
    "calibration",
    "flux"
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
    calibration = calibration_plot_data(x, ...),
    flux = flux_plot_data(x, ...)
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

  tibble::tibble(
    datetime = sub$datetime,
    pulse_id = sub$pulse_id,
    method = sub$method,
    sensor_position = sub$sensor_position,
    value = sub[[column]],
    quality_flag = qflag
  )
}

#' Prepare single heat-pulse trace plot data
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

  pre_pulse <- config_value(x, "pulse.pre_pulse_seconds")
  if (is.null(pre_pulse) || is.na(pre_pulse)) {
    pre_pulse <- 30
  }
  time_s <- as.numeric(
    difftime(sub$datetime, sub$datetime[1L], units = "secs")
  ) - pre_pulse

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

  pre_idx <- !is.na(time_s) & time_s < 0
  n <- nrow(sub)
  rise_list <- lapply(present, function(nd) {
    vals <- sub[[nd]]
    baseline <- if (any(pre_idx & !is.na(vals))) {
      mean(vals[pre_idx], na.rm = TRUE)
    } else {
      NA_real_
    }
    vals - baseline
  })

  out <- tibble::tibble(
    time_s = rep(time_s, times = length(present)),
    needle = rep(present, each = n),
    sensor_position = rep(unname(sensor_map[present]), each = n),
    direction = rep(unname(dir_map[present]), each = n),
    rise_c = unlist(rise_list, use.names = FALSE)
  )
  attr(out, "pulse_id") <- pulse_id
  out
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
  vals <- unlist(
    lapply(cols, function(nm) as.numeric(sub[[nm]])),
    use.names = FALSE
  )

  tibble::tibble(
    datetime = rep(sub$datetime, times = length(cols)),
    sensor_position = rep(sub$sensor_position, times = length(cols)),
    stage = factor(rep(labels, each = n), levels = labels),
    value = vals
  )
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
flux_plot_data <- function(x, level = c("daily", "hourly", "tree", "density")) {
  check_sapflow(x)
  level <- match.arg(level)
  creator <- switch(
    level,
    daily = "aggregate_flux()",
    hourly = "aggregate_flux()",
    tree = "integrate_flux()",
    density = "calc_flux_density()"
  )
  if (is.null(x$flux) || is.null(x$flux[[level]])) {
    stop(
      sprintf("No %s flux data available. Run %s first.", level, creator),
      call. = FALSE
    )
  }
  tibble::as_tibble(x$flux[[level]])
}

#' Plot heat velocity time series
#'
#' Visualises heat pulse velocity (cm/hr) over time by calculation method and
#' radial sensor position, with optional overlays for quality-flagged
#' observations.
#'
#' @param x A `sapflow` object.
#' @param column Character string naming the velocity column in `x$velocity` to
#'   plot (cm/hr). Defaults to `"vh_cm_hr"`.
#' @param methods Optional character vector of heat pulse calculation methods
#'   to include (e.g. `"HRM"`, `"MHR"`). `NULL` includes all methods.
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

#' Plot a single heat-pulse temperature trace
#'
#' Displays the post-pulse temperature rise (degrees C) for downstream and
#' upstream thermistors at the outer and inner radial positions, marking the
#' heat-pulse onset at 0 s and shading the Heat Ratio Method (HRM) averaging
#' window.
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

  hrm_start <- config_value(x, "hrm.start_seconds")
  hrm_end <- config_value(x, "hrm.end_seconds")
  if (is.null(hrm_start) || is.na(hrm_start)) {
    hrm_start <- 60
  }
  if (is.null(hrm_end) || is.na(hrm_end)) {
    hrm_end <- 100
  }

  ggplot2::ggplot(
    df,
    ggplot2::aes(x = time_s, y = rise_c, colour = direction)
  ) +
    ggplot2::annotate(
      "rect",
      xmin = hrm_start,
      xmax = hrm_end,
      ymin = -Inf,
      ymax = Inf,
      alpha = 0.1
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey40",
      na.rm = TRUE
    ) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::facet_grid(sensor_position ~ .) +
    ggplot2::scale_colour_brewer(palette = "Dark2") +
    ggplot2::labs(
      title = sprintf("Heat pulse %s", as.character(pid)),
      subtitle = "Temperature rise after the pulse; shaded: HRM window",
      x = "Time since heat pulse (s)",
      y = "Temperature rise (\u00b0C)",
      colour = "Direction"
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
plot_corrections <- function(x, method = "HRM", sensors = NULL) {
  df <- corrections_plot_data(x, method = method, sensors = sensors)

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
#' each calibrated secondary method across the handover window, overlaid with
#' a 1:1 reference line and the fitted linear or quadratic calibration curve.
#' Panels whose fit is not marked as calibrated are omitted.
#'
#' @param x A `sapflow` object processed with [calibrate_methods()].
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
#' x <- sapflow(velocity = vh, site = list(tz = "UTC"))
#' x <- calibrate_methods(x, threshold = 20, min_points = 20)
#' plot_calibration(x)
plot_calibration <- function(x) {
  df <- calibration_plot_data(x)
  fits <- attr(df, "fits")
  if (is.null(fits) || nrow(fits) == 0L) {
    stop("No calibration fits available to plot.", call. = FALSE)
  }

  cal_fits <- fits[!is.na(fits$calibrated) & fits$calibrated, , drop = FALSE]
  if (nrow(cal_fits) == 0L) {
    stop("No calibrated methods available to plot.", call. = FALSE)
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
    "Corrected HRM against each secondary method in the handover window, ",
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
#'   `"daily"` (default), `"hourly"`, `"tree"`, or `"density"`.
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
plot_flux <- function(x, level = c("daily", "hourly", "tree", "density")) {
  level <- match.arg(level)
  df <- flux_plot_data(x, level = level)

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
      y = y_lab,
      colour = "Method"
    ) +
    ggplot2::theme_classic()
}
