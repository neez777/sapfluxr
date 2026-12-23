# Zero-flow detection: finding the times when sap flow is zero, so that the
# probe-spacing (misalignment) offset can be measured.
#
# Ported from legacy find_dual_stable_periods(), find_stable_vh_dates(),
# detect_stable_vpd_periods() and detect_changepoints(), generalised to
# "multi-stable" detection over any mix of sources, plus manual dates and the
# cut-stem end-of-deployment offset.
# Design: knowledge_docs/function_reasoning/20261130_rebuild_02_pipeline.md section 4

#' Sources the multi-stable test can use
#'
#' @return Character vector.
#' @keywords internal
#' @noRd
zero_flow_sources <- function() {
  c("velocity", "vpd", "soil", "wind", "dendro", "temperature")
}

#' Find zero-flow periods
#'
#' Finds times when no sap is flowing, so that [correct_spacing()] can measure
#' the velocity the probe wrongly reads then (the offset) and remove it. The
#' times can be nights that pass a set of tests, dates you choose, shifts in
#' the daily minimum velocity, or the end of a record after the stem was cut.
#'
#' @details
#' **Choosing an approach**
#' * `"stable"` is the usual choice. It looks for nights with no sap flow: a
#'   night counts when every record named in `sources` passes its test before
#'   dawn. The records can be sap flow (`"velocity"`: low and steady), vapour
#'   pressure deficit (`"vpd"`: almost no evaporative demand), soil moisture
#'   (`"soil"`: wet), wind (`"wind"`: still), a dendrometer (`"dendro"`: the
#'   stem is not changing size) and air temperature (`"temperature"`: steady).
#' * `"changepoint"` suits a probe that moved during the record. It finds the
#'   dates on which the daily minimum velocity shifts (with the PELT method).
#'   The dates split the record into segments but give no offsets, so they
#'   work only with the segment model of [correct_spacing()].
#' * `"manual"` uses dates you already know had no flow, for example from field
#'   notes or rain.
#' * `"cut_stem"` suits a record that ends after the stem was cut below the
#'   sensor. The offset is the mean velocity from `settle_hours` after the cut
#'   to the end of the record.
#'
#' To combine approaches, call the function again with `add = TRUE`.
#'
#' **What each zero-flow day gives.** Each day gives an **anchor**, which is an
#' offset and the time it applies to: the mean HRM velocity over the predawn
#' window, and the middle of that window's readings. The mean is used because
#' the lowest single reading sits below it by the sensor's noise. The days, and
#' the dates of changepoints, are also the **breaks** between segments. HRM
#' from the outer sensor is used unless the `zero_flow.reference_method` and
#' `zero_flow.reference_sensor` settings name another.
#'
#' **The tests, and how to change them.** These are the tests used unless you
#' give `criteria` (they are the `zero_flow.criteria` settings). Each applies
#' to the readings in the predawn window:
#' * `velocity`: `mean_max = 2` and `sd_max = 0.5` (cm/hr)
#' * `vpd`: `mean_max = 0.2` and `sd_max = 0.1` (kPa)
#' * `soil`: `mean_min = "p90"`
#' * `wind`: `mean_max = 1` (m/s)
#' * `dendro`: `rate_steps_max = 1` (sensor steps)
#' * `temperature`: `range_max = 2` (degrees C)
#'
#' A test's name is a statistic followed by `_max` (it must be at most this) or
#' `_min` (it must be at least this). So `mean_max = 2` means a mean of at most
#' 2, and `max_max = 0.05` means that even the highest reading is at most 0.05.
#' `"p90"` stands for the 90th percentile of the whole record. The statistics
#' are:
#' * `mean`, `sd` (standard deviation), `max` (highest reading) and `range`
#'   (highest less lowest).
#' * `rate`: the fastest change over any hour, up or down, in units per hour.
#'   The record is first smoothed with a moving average (60 minutes, the
#'   `zero_flow.rate_smooth_minutes` setting).
#' * `rate_steps`: `rate` in sensor steps, the smallest change the sensor
#'   shows, so it means the same for any dendrometer. The step comes from
#'   [clean_dendro()], or is the smallest change in the record.
#' * `rate_rel`: `rate` divided by the usual daily swing around that night (the
#'   median daily range over 7 days, the `zero_flow.rate_swing_days` setting).
#' * `slope`: the slope of a straight line through the whole window, per hour,
#'   and `slope_rel`, the slope divided by the record's median daily range.
#'
#' **Why the dendrometer test asks for a steady stem, not a full one.** Low
#' VPD alone does not rule out water moving into the stem overnight (Wang et
#' al. 2026). A stem whose size is not changing is not taking up water,
#' whatever its water deficit (Steppe et al. 2006). In wet soil it stops
#' changing when it is full; in dry soil it stops sooner, once it is in
#' balance with the soil (Peters et al. 2023). So the test does not ask for a
#' small water deficit or a return to the previous day's size. The default
#' passes a night when the stem changed by at most one sensor step in every
#' hour, which is no change the sensor can show. Averaged readings have no
#' clear step: give one with `clean_dendro(resolution = )`, or use `rate_max`
#' instead.
#'
#' **Dendrometer records checked by [clean_dendro()].** The test uses the
#' values with jumps removed (`value_clean`). Nights flagged as not responding
#' or settling in are left to the other sources; a night needs at least one
#' source that could judge it.
#'
#' **Why test air temperature.** Falling temperature can shrink the stem and
#' the sensor's frame enough to hide slow swelling. The limit of 2 degrees C is
#' provisional, as no published threshold exists.
#'
#' @param x A `sapflow` object with velocities.
#' @param approach One of `"stable"`, `"changepoint"`, `"manual"` or
#'   `"cut_stem"`.
#' @param sources For `"stable"`: which records to test, any of `"velocity"`,
#'   `"vpd"`, `"soil"`, `"wind"`, `"dendro"` and `"temperature"`. Default:
#'   velocity and VPD.
#' @param criteria For `"stable"`: tests to use in place of the defaults, as a
#'   list named by source. A list such as `list(vpd = list(sd_max = 0.02))`
#'   changes or adds that test and keeps the source's others; set one to `NULL`
#'   to drop it. A named vector such as `list(vpd = c(mean_max = 0.1))`
#'   replaces all of that source's tests. See Details for the names.
#' @param series For `"stable"`: which series to use for `"soil"` and
#'   `"dendro"` when `x$series` holds several, for example
#'   `list(dendro = "e2")`.
#' @param predawn_window The hours tested each night, as `c(start, end)`. In
#'   `"static"` mode they are clock hours, the end not included, and can cross
#'   midnight. In `"dynamic"` mode they are hours before dawn: `c(4, 1)` is
#'   from 4 h to 1 h before dawn. Default from the `predawn.window` setting,
#'   `c(2, 6)`: 02:00 to 06:00.
#' @param predawn_mode `"static"` for the same clock hours every night, or
#'   `"dynamic"` for hours before dawn, which follow the seasons and need the
#'   site's latitude and longitude. Default from the `predawn.mode` setting
#'   (`"static"`).
#' @param min_n_points Fewest readings in the window for a day to be judged.
#'   Nights with fewer fail and are marked `<source>_enough_points = FALSE`
#'   in the per-night table. With hourly readings a 1.5 h window holds only
#'   one or two a night, so widen the window or lower this. Default from the
#'   `zero_flow.min_n_points` setting (4).
#' @param min_segment_days Least spacing between selected days. Days with the
#'   lowest mean predawn velocity are kept first. For `"changepoint"`: the
#'   shortest segment between breaks. Default from the
#'   `zero_flow.min_segment_days` setting (7).
#' @param max_anchors Optional largest number of zero-flow days to keep.
#' @param dates For `"manual"`: dates (`Date`) or times (`POSIXct`).
#' @param cut_time For `"cut_stem"`: when the stem was cut (`POSIXct`, or
#'   text in site standard time).
#' @param settle_hours For `"cut_stem"`: hours after cutting left out while
#'   the reading settles. Default from the
#'   `zero_flow.cut_stem_settle_hours` setting (2).
#' @param penalty For `"changepoint"`: how strongly PELT avoids adding another
#'   break. `"MBIC"` finds the fewest, `"AIC"` the most, with `"BIC"` between.
#'   Default from the `zero_flow.changepoint_penalty` setting (`"MBIC"`).
#' @param add Add to zero-flow results already found instead of replacing
#'   them.
#'
#' @return `x` with `$zero_flow` holding `breaks` (Dates), `anchors` (a
#'   tibble of `approach`, `date`, `timestamp` and `vh_value`, the offset in
#'   cm/hr) and `runs`
#'   (settings and per-day statistics for each call). For `"stable"`, a
#'   run's `daily` table has every night with readings in the window and,
#'   per source, its statistics, `n_points`, `enough_points`, `judged` and
#'   `pass`, plus `pass_all` and `selected`.
#' @section Prerequisites: velocities; `"vpd"`, `"wind"` and
#'   `"temperature"` need weather,
#'   `"soil"` and `"dendro"` need the matching series.
#' @references
#' Burgess S.S.O., Adams M.A., Turner N.C., Beverly C.R., Ong C.K., Khan A.A.H.
#'   & Bleby T.M. (2001) An improved heat pulse method to measure low and
#'   reverse rates of sap flow in woody plants. *Tree Physiology* 21, 589-598.
#'   \doi{10.1093/treephys/21.9.589}
#'
#' Hogg E.H. & Hurdle P.A. (1997) Sap flow in trembling aspen: implications for
#'   stomatal responses to vapor pressure deficit. *Tree Physiology* 17,
#'   501-509. \doi{10.1093/treephys/17.8-9.501}
#'
#' Peters R.L., Steppe K., Pappas C., Zweifel R., Babst F., Dietrich L.,
#'   von Arx G., Poyatos R., Fonti M., Fonti P., Grossiord C., Gharun M.,
#'   Buchmann N., Steger D.N. & Kahmen A. (2023) Daytime stomatal regulation
#'   in mature temperate trees prioritizes stem rehydration at night. *New
#'   Phytologist* 239, 533-546. \doi{10.1111/nph.18964}
#'
#' Steppe K., De Pauw D.J.W., Lemeur R. & Vanrolleghem P.A. (2006) A
#'   mathematical model linking tree sap flow dynamics to daily stem diameter
#'   fluctuations and radial stem growth. *Tree Physiology* 26, 257-273.
#'   \doi{10.1093/treephys/26.3.257}
#'
#' Wang M., Rasanen M. & Holtta T. (2026) Partitioning nighttime sap flux into
#'   transpiration and stem refilling: towards improved baselining and sap
#'   flux interpretation. *Journal of Hydrology* 676, 135675.
#'   \doi{10.1016/j.jhydrol.2026.135675}
#'
#' Zweifel R., Haeni M., Buchmann N. & Eugster W. (2016) Are trees able to grow
#'   in periods of stem shrinkage? *New Phytologist* 211, 839-849.
#'   \doi{10.1111/nph.13995}
#'
#' @seealso [correct_spacing()]
#' @export
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-01 00:00", tz = "UTC") + 0:143 * 1800,
#'   pulse_id = 1:144, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = 0.3 + 5 * pmax(0, sin((0:143 %% 48 - 12) / 48 * 2 * pi))
#' )
#' x <- sapflow(velocity = vh, site = list(tz = "UTC"))
#' x <- find_zero_flow(x, approach = "stable", sources = "velocity",
#'                     min_segment_days = 1)
#' x$zero_flow$anchors
find_zero_flow <- function(x, approach = c("stable", "changepoint", "manual", "cut_stem"),
                           sources = c("velocity", "vpd"), criteria = NULL,
                           series = NULL, predawn_window = NULL, predawn_mode = NULL,
                           min_n_points = NULL, min_segment_days = NULL,
                           max_anchors = NULL, dates = NULL, cut_time = NULL,
                           settle_hours = NULL, penalty = NULL, add = FALSE) {
  approach <- match.arg(approach)
  if (!is.null(series) && (is.null(names(series)) || any(!nzchar(names(series))))) {
    stop("`series` must be named by source, for example list(dendro = \"b1\").",
         call. = FALSE)
  }
  x <- begin_step(x, "find_zero_flow", append = add)
  args <- list(approach = approach, sources = sources, criteria = criteria,
               series = series, predawn_window = predawn_window,
               predawn_mode = predawn_mode, min_n_points = min_n_points,
               min_segment_days = min_segment_days, max_anchors = max_anchors,
               dates = dates, cut_time = cut_time, settle_hours = settle_hours,
               penalty = penalty, add = add)

  reference <- reference_series(x)
  run <- switch(approach,
    stable = zero_flow_stable(
      x, reference, sources = sources, criteria = criteria, series = series,
      window = resolve_arg(predawn_window, x, "predawn.window"),
      mode = resolve_arg(predawn_mode, x, "predawn.mode"),
      min_n_points = resolve_arg(min_n_points, x, "zero_flow.min_n_points"),
      min_segment_days = resolve_arg(min_segment_days, x, "zero_flow.min_segment_days"),
      max_anchors = max_anchors),
    changepoint = zero_flow_changepoint(
      x, reference,
      penalty = resolve_arg(penalty, x, "zero_flow.changepoint_penalty"),
      min_segment_days = resolve_arg(min_segment_days, x, "zero_flow.min_segment_days")),
    manual = zero_flow_manual(
      x, reference, dates = dates,
      window = resolve_arg(predawn_window, x, "predawn.window"),
      mode = resolve_arg(predawn_mode, x, "predawn.mode")),
    cut_stem = zero_flow_cut_stem(
      x, reference, cut_time = cut_time,
      settle_hours = resolve_arg(settle_hours, x, "zero_flow.cut_stem_settle_hours"))
  )
  run$approach <- approach

  previous <- if (add && !is.null(x$zero_flow)) x$zero_flow else
    list(breaks = as.Date(character()), anchors = empty_anchors(), runs = list())
  anchors <- dplyr::bind_rows(previous$anchors, run$anchors)
  anchors <- anchors[order(anchors$timestamp), , drop = FALSE]
  anchors <- anchors[!duplicated(anchors$timestamp), , drop = FALSE]
  attr(anchors$timestamp, "tzone") <- x$tree$site$tz
  x$zero_flow <- list(
    breaks = sort(unique(c(previous$breaks, run$breaks))),
    anchors = anchors,
    reference = reference[c("method", "sensor_position")],
    runs = c(previous$runs, list(run[setdiff(names(run), c("breaks", "anchors"))]))
  )

  x <- record_step(x, "find_zero_flow", args = args)
  validate_sapflow(x)
}

#' The reference velocity series for zero-flow detection
#'
#' @param x A `sapflow` object.
#' @return List with `method`, `sensor_position` and `data` (tibble of
#'   `datetime` and `value`).
#' @keywords internal
#' @noRd
reference_series <- function(x) {
  method <- config_value(x, "zero_flow.reference_method")
  sensor <- config_value(x, "zero_flow.reference_sensor")
  v <- x$velocity
  rows <- v$method == method & v$sensor_position == sensor
  if (!any(rows)) {
    stop("No ", method, " velocities for the ", sensor, " sensor to find zero ",
         "flow from.", call. = FALSE)
  }
  list(method = method, sensor_position = sensor,
       data = tibble::tibble(datetime = v$datetime[rows], value = v$vh_cm_hr[rows]))
}

#' An empty anchor table
#'
#' @return Zero-row tibble.
#' @keywords internal
#' @noRd
empty_anchors <- function() {
  tibble::tibble(approach = character(), date = as.Date(character()),
                 timestamp = as.POSIXct(character(), tz = "UTC"),
                 vh_value = numeric())
}

#' Rows of a series inside the predawn window
#'
#' @param data Tibble with `datetime` and `value`.
#' @param window,mode Predawn window settings.
#' @param x The `sapflow` object (site location for dynamic windows).
#' @return `data` restricted to the window, with a `date` column (site
#'   standard time).
#' @keywords internal
#' @noRd
predawn_rows <- function(data, window, mode, x) {
  tz <- x$tree$site$tz
  if (identical(mode, "dynamic")) {
    site <- x$tree$site
    if (!is.finite(site$latitude) || !is.finite(site$longitude)) {
      stop("A dynamic predawn window needs the site latitude and longitude.",
           call. = FALSE)
    }
    if (!requireNamespace("suncalc", quietly = TRUE)) {
      stop("A dynamic predawn window needs the 'suncalc' package.", call. = FALSE)
    }
    days <- unique(as.Date(data$datetime, tz = tz))
    dawn <- suncalc::getSunlightTimes(date = days, lat = site$latitude,
                                      lon = site$longitude, keep = "dawn", tz = tz)$dawn
    out <- filter_predawn(data, window = window, mode = "dynamic",
                          dawn_times = dawn, tz = tz)
    return(out[intersect(c(names(data), "date"), names(out))])
  }
  hours <- resolve_predawn_hours(window, mode = "static")
  hour <- as.integer(format(data$datetime, "%H", tz = tz))
  out <- data[hour %in% hours, , drop = FALSE]
  out$date <- as.Date(out$datetime, tz = tz)
  out
}

#' Hourly rate of change of a series, absolute and relative to its swing
#'
#' The series is smoothed with a centred moving average of
#' `smooth_minutes`, and the rate at each reading is the change in the
#' smoothed value over the hour before it (units per hour; its size). The
#' relative rate divides that by the typical daily swing around the
#' reading's day: the median of the daily ranges (maximum minus minimum,
#' site calendar days) of the `swing_days` days centred on it. Dividing by
#' the swing removes the sensor's units and scale (a point dendrometer on
#' the radius reads half the change of a band on the circumference), and
#' the rolling median follows the seasons.
#'
#' @param data Tibble with `datetime` and `value`.
#' @param tz Site time zone (for calendar days).
#' @param smooth_minutes Width of the moving average, minutes.
#' @param swing_days Days in the rolling median of the daily swing.
#' @return `data` with `rate` and `rate_rel` columns; `NA` where there are
#'   no readings within half the smoothing width of either end of the hour.
#' @keywords internal
#' @noRd
add_hourly_rates <- function(data, tz, smooth_minutes, swing_days) {
  data$rate <- NA_real_
  data$rate_rel <- NA_real_
  ok <- is.finite(data$value) & !is.na(data$datetime)
  if (sum(ok) < 2) return(data)
  t_all <- as.numeric(data$datetime)
  ord <- order(t_all[ok])
  t_ok <- t_all[ok][ord]
  v_ok <- data$value[ok][ord]
  sums <- c(0, cumsum(v_ok))
  half <- smooth_minutes * 60 / 2
  smoothed_at <- function(t) {
    lo <- findInterval(t - half, t_ok, left.open = TRUE)
    hi <- findInterval(t + half, t_ok)
    n <- hi - lo
    out <- (sums[hi + 1] - sums[lo + 1]) / n
    out[n == 0] <- NA_real_
    out
  }
  data$rate <- abs(smoothed_at(t_all) - smoothed_at(t_all - 3600))

  day <- as.Date(data$datetime, tz = tz)
  ranges <- vapply(split(data$value, day), function(v) {
    v <- v[is.finite(v)]
    if (length(v) >= 2) max(v) - min(v) else NA_real_
  }, numeric(1))
  days <- as.Date(names(ranges))
  reach <- floor(swing_days / 2)
  swing <- vapply(seq_along(days), function(i) {
    near <- abs(as.numeric(days - days[i])) <= reach
    stats::median(ranges[near], na.rm = TRUE)
  }, numeric(1))
  swing[!is.finite(swing) | swing <= 0] <- NA_real_
  data$rate_rel <- data$rate / swing[match(day, days)]
  data
}

#' Per-day statistics of a series over the predawn window
#'
#' @param data Predawn rows with `datetime`, `value` and `date`, and
#'   optionally `rate` and `rate_rel` from `add_hourly_rates()`.
#' @param amplitude Median daily range of the whole series (for `slope_rel`).
#' @return Tibble with `date`, `n_points`, `mean`, `sd`, `min`, `max`,
#'   `range`, `slope` (per hour), `slope_rel`, and `rate` and `rate_rel`
#'   (the fastest hourly change in the window).
#' @keywords internal
#' @noRd
daily_window_stats <- function(data, amplitude) {
  if (nrow(data) == 0) {
    return(tibble::tibble(date = as.Date(character()), n_points = integer(),
                          mean = numeric(), sd = numeric(), min = numeric(),
                          max = numeric(), slope = numeric(), rate = numeric(),
                          rate_rel = numeric(), range = numeric(),
                          slope_rel = numeric()))
  }
  fastest <- function(r) {
    r <- r[is.finite(r)]
    if (length(r)) max(r) else NA_real_
  }
  by_day <- split(data, data$date)
  stats <- lapply(by_day, function(d) {
    ok <- !is.na(d$value)
    v <- d$value[ok]
    hours <- as.numeric(d$datetime[ok]) / 3600
    slope <- if (length(v) >= 2 && stats::var(hours) > 0) {
      stats::cov(hours, v) / stats::var(hours)
    } else NA_real_
    c(n_points = length(v),
      mean = if (length(v)) mean(v) else NA_real_,
      sd = if (length(v) >= 2) stats::sd(v) else NA_real_,
      min = if (length(v)) min(v) else NA_real_,
      max = if (length(v)) max(v) else NA_real_,
      slope = slope,
      rate = fastest(d[["rate"]]),
      rate_rel = fastest(d[["rate_rel"]]))
  })
  out <- tibble::as_tibble(as.data.frame(do.call(rbind, stats)))
  out <- tibble::tibble(date = as.Date(names(by_day)), out)
  out$n_points <- as.integer(out$n_points)
  out$range <- out$max - out$min
  out$slope_rel <- if (is.finite(amplitude) && amplitude > 0) out$slope / amplitude else NA_real_
  out
}

#' The data series for one multi-stable source
#'
#' @param x A `sapflow` object.
#' @param source Source name.
#' @param reference Reference velocity series.
#' @param series Named list choosing series for soil and dendrometer.
#' @return Tibble with `datetime` and `value`.
#' @keywords internal
#' @noRd
source_data <- function(x, source, reference, series) {
  weather_column <- function(column, what) {
    if (is.null(x$weather) || !column %in% names(x$weather)) {
      stop("The '", source, "' source needs ", what, " (`", column,
           "`) in the weather data.", call. = FALSE)
    }
    tibble::tibble(datetime = x$weather$datetime, value = x$weather[[column]])
  }
  series_values <- function(variable) {
    s <- x$series
    if (!is.null(s)) s <- s[s$variable == variable, , drop = FALSE]
    if (is.null(s) || nrow(s) == 0) {
      stop("The '", source, "' source needs a '", variable, "' series: supply ",
           "`series` to sapflow().", call. = FALSE)
    }
    chosen <- series[[source]] %||% unique(s$series)[1]
    if (!chosen %in% s$series) {
      stop("No ", variable, " series called '", chosen, "'. Available: ",
           paste(unique(s$series), collapse = ", "), ".", call. = FALSE)
    }
    s <- s[s$series == chosen, , drop = FALSE]
    s <- s[order(s$datetime), , drop = FALSE]
    # A record cleaned by clean_dendro(): its corrected values, and which
    # readings it flagged as unusable.
    cleaned <- all(c("value_clean", "quality_flag") %in% names(s))
    out <- tibble::tibble(
      datetime = s$datetime,
      value = if (cleaned) s$value_clean else s$value,
      usable = if (cleaned) s$quality_flag %in% "OK" else rep(TRUE, nrow(s))
    )
    step <- if ("resolution" %in% names(s)) unique(stats::na.omit(s$resolution)) else numeric()
    attr(out, "resolution") <- if (length(step)) step[1] else series_resolution(out$value)
    out
  }

  switch(source,
    velocity = reference$data,
    vpd = weather_column("vpd_kpa", "vapour pressure deficit"),
    wind = weather_column("wind_speed_m_s", "wind speed"),
    soil = series_values("soil_moisture"),
    dendro = series_values("dendrometer"),
    temperature = weather_column("air_temp_c", "air temperature")
  )
}

#' Does each day pass one source's criteria?
#'
#' @param stats Daily statistics from `daily_window_stats()`.
#' @param criteria Named vector or list, for example
#'   `c(mean_max = 0.5, sd_max = 0.1)`.
#' @param values All values of the series (for percentile thresholds).
#' @return Logical vector, one per day.
#' @keywords internal
#' @noRd
passes_criteria <- function(stats, criteria, values) {
  pass <- rep(TRUE, nrow(stats))
  for (name in names(criteria)) {
    parts <- regmatches(name, regexec(
      "^(mean|sd|max|min|slope_rel|slope|rate_rel|rate_steps|rate|range)_(max|min)$", name
    ))[[1]]
    if (length(parts) == 0) {
      stop("Unknown criterion '", name, "'. Use a statistic (mean, sd, max, min, ",
           "slope, slope_rel, rate, rate_steps, rate_rel, range) followed by _max ",
           "or _min.",
           call. = FALSE)
    }
    statistic <- parts[2]
    threshold <- criteria[[name]]
    if (is.character(threshold) && grepl("^p[0-9]+$", threshold)) {
      threshold <- stats::quantile(values, as.numeric(sub("^p", "", threshold)) / 100,
                                   na.rm = TRUE, names = FALSE)
    }
    threshold <- as.numeric(threshold)
    value <- stats[[statistic]]
    if (statistic %in% c("slope", "slope_rel")) value <- abs(value)
    # Whole sensor steps: one step must read as exactly one.
    if (identical(statistic, "rate_steps")) value <- round(value, 6)
    ok <- if (parts[3] == "max") value <= threshold else value >= threshold
    # A day with too few points for a spread (sd NA) passes the spread test,
    # as in legacy; any other missing statistic fails.
    if (statistic == "sd") ok[is.na(value)] <- TRUE
    ok[is.na(ok)] <- FALSE
    pass <- pass & ok
  }
  pass & !is.na(stats$mean)
}

#' Multi-stable zero-flow detection
#'
#' @return List with `breaks`, `anchors`, `daily` and `parameters`.
#' @keywords internal
#' @noRd
zero_flow_stable <- function(x, reference, sources, criteria, series, window,
                             mode, min_n_points, min_segment_days, max_anchors) {
  bad <- setdiff(sources, zero_flow_sources())
  if (length(sources) == 0 || length(bad) > 0) {
    stop("Unknown source(s): ", paste(bad, collapse = ", "), ". Choose from: ",
         paste(zero_flow_sources(), collapse = ", "), ".", call. = FALSE)
  }
  defaults <- config_value(x, "zero_flow.criteria")
  criteria <- utils::modifyList(defaults[sources], criteria %||% list())

  smooth_minutes <- config_value(x, "zero_flow.rate_smooth_minutes")
  swing_days <- config_value(x, "zero_flow.rate_swing_days")
  tz <- x$tree$site$tz
  per_source <- lapply(c(stats::setNames(nm = sources)), function(source) {
    data <- source_data(x, source, reference, series %||% list())
    resolution <- attr(data, "resolution")
    # Days with readings flagged by clean_dendro() are not judged by this
    # source; their readings are left out of every statistic.
    usable <- if ("usable" %in% names(data)) data$usable else rep(TRUE, nrow(data))
    unjudged <- unique(as.Date(data$datetime[!usable], tz = tz))
    data$value[!usable] <- NA_real_
    data <- add_hourly_rates(data[c("datetime", "value")], tz, smooth_minutes, swing_days)
    days <- split(data$value, as.Date(data$datetime, tz = tz))
    amplitude <- stats::median(vapply(days, function(v) {
      v <- v[!is.na(v)]
      if (length(v)) max(v) - min(v) else NA_real_
    }, numeric(1)), na.rm = TRUE)
    stats <- daily_window_stats(predawn_rows(data, window, mode, x), amplitude)
    # The fastest hourly change in sensor steps, for series with a known step.
    has_step <- length(resolution) == 1L && is.finite(resolution) && resolution > 0
    stats$rate_steps <- if (has_step) stats$rate / resolution else rep(NA_real_, nrow(stats))
    # Nights with too few readings in the window are kept, so that the table
    # shows why they were not judged, and fail this source.
    stats$enough_points <- stats$n_points >= min_n_points
    flagged <- stats$date %in% unjudged
    stats$judged <- !flagged & stats$enough_points
    stats$pass <- passes_criteria(stats, criteria[[source]], data$value) & stats$enough_points
    stats$pass[flagged] <- TRUE
    attr(stats, "interval_min") <- reading_interval_minutes(data$datetime)
    stats
  })

  # Ranking uses the reference velocity's predawn mean, whatever the sources.
  ranking <- if ("velocity" %in% sources) per_source$velocity else {
    daily_window_stats(predawn_rows(reference$data, window, mode, x), NA_real_)
  }

  candidates <- Reduce(intersect, lapply(per_source, function(s) as.character(s$date[s$pass])))
  # A night needs at least one source that judged it.
  judged <- Reduce(union, lapply(per_source, function(s) as.character(s$date[s$judged])))
  candidates <- as.Date(sort(intersect(candidates, judged)))
  rank_value <- ranking$mean[match(candidates, ranking$date)]

  if (length(candidates) > 1 && min_segment_days > 0) {
    keep <- filter_stable_by_spacing(candidates, rank_value, min_segment_days)
    candidates <- candidates[keep]
    rank_value <- rank_value[keep]
  }
  if (!is.null(max_anchors) && length(candidates) > max_anchors) {
    keep <- sort(order(rank_value)[seq_len(max_anchors)])
    candidates <- candidates[keep]
  }
  if (length(candidates) == 0) {
    warning(no_zero_flow_message(per_source, min_n_points), call. = FALSE)
  }

  daily <- Reduce(function(a, b) dplyr::full_join(a, b, by = "date"),
                  lapply(names(per_source), function(source) {
                    s <- per_source[[source]]
                    names(s)[-1] <- paste(source, names(s)[-1], sep = "_")
                    s
                  }))
  daily <- daily[order(daily$date), , drop = FALSE]
  pass_cols <- paste0(sources, "_pass")
  judged_cols <- paste0(sources, "_judged")
  daily$pass_all <- Reduce(`&`, lapply(pass_cols, function(col) daily[[col]] %in% TRUE)) &
    Reduce(`|`, lapply(judged_cols, function(col) daily[[col]] %in% TRUE))
  daily$selected <- daily$date %in% candidates

  list(
    breaks = candidates,
    anchors = predawn_mean_anchors(reference$data, candidates, window, mode, x, "stable"),
    daily = daily,
    parameters = list(sources = sources, criteria = criteria, window = window,
                      mode = mode, min_n_points = min_n_points,
                      min_segment_days = min_segment_days, max_anchors = max_anchors)
  )
}

#' Typical minutes between readings
#'
#' @param datetime Reading times.
#' @return The median gap between distinct times, minutes, or `NA`.
#' @keywords internal
#' @noRd
reading_interval_minutes <- function(datetime) {
  t <- sort(unique(as.numeric(datetime[!is.na(datetime)])))
  if (length(t) < 2L) return(NA_real_)
  stats::median(diff(t)) / 60
}

#' Why no night passed the stable-night tests
#'
#' Names any source whose nights had too few readings in the predawn window,
#' since those nights are not judged at all, and says what to change.
#'
#' @param per_source Named list of per-night tables from `zero_flow_stable()`.
#' @param min_n_points Fewest readings for a night to be judged.
#' @return Warning text.
#' @keywords internal
#' @noRd
no_zero_flow_message <- function(per_source, min_n_points) {
  labels <- c(velocity = "Sap flow", vpd = "VPD", dendro = "Dendrometer",
              soil = "Soil moisture", wind = "Wind", temperature = "Air temperature")
  short <- vapply(names(per_source), function(source) {
    s <- per_source[[source]]
    # Nights left out by clean_dendro() pass unjudged; the rest with too few
    # readings fail.
    too_few <- !s$enough_points & !s$pass
    if (!any(too_few)) return(NA_character_)
    label <- if (source %in% names(labels)) labels[[source]] else source
    interval <- attr(s, "interval_min")
    sprintf("%s: %d of %d nights had fewer than %d readings in the predawn window (at most %d%s)",
            label, sum(too_few), nrow(s), as.integer(min_n_points),
            as.integer(max(s$n_points, 0L)),
            if (is.finite(interval)) sprintf("; readings every %s min", format(round(interval))) else "")
  }, character(1))
  short <- short[!is.na(short)]
  if (length(short) == 0L) {
    return("No days passed every zero-flow criterion. Relax the criteria or choose fewer sources.")
  }
  paste0("No days passed every zero-flow criterion. ", paste(short, collapse = ". "),
         ". Nights with too few readings are not judged: widen the predawn window ",
         "or lower min_n_points.")
}

#' Anchors at the mean predawn reference velocity on given dates
#'
#' The offset is the mean of the reference velocity over the predawn window
#' and the anchor time is the middle of the readings averaged.
#'
#' @return Tibble of anchors.
#' @keywords internal
#' @noRd
predawn_mean_anchors <- function(data, dates, window, mode, x, approach) {
  if (length(dates) == 0) return(empty_anchors())
  predawn <- predawn_rows(data, window, mode, x)
  predawn <- predawn[predawn$date %in% dates & !is.na(predawn$value), , drop = FALSE]
  if (nrow(predawn) == 0) return(empty_anchors())
  groups <- split(seq_len(nrow(predawn)), predawn$date)
  secs <- as.numeric(predawn$datetime)
  mid <- vapply(groups, function(i) (min(secs[i]) + max(secs[i])) / 2, numeric(1))
  tibble::tibble(
    approach = approach,
    date = predawn$date[vapply(groups, `[`, integer(1), 1L)],
    timestamp = as.POSIXct(unname(mid), origin = "1970-01-01", tz = x$tree$site$tz),
    vh_value = unname(vapply(groups, function(i) mean(predawn$value[i]), numeric(1)))
  )
}

#' Zero-flow breaks from changepoints in the daily minimum velocity
#'
#' @return List with `breaks`, `anchors` (none), `daily` and `parameters`.
#' @keywords internal
#' @noRd
zero_flow_changepoint <- function(x, reference, penalty, min_segment_days) {
  legacy <- data.frame(datetime = reference$data$datetime,
                       sensor_position = reference$sensor_position,
                       method = reference$method,
                       Vh_cm_hr = reference$data$value)
  result <- detect_changepoints(vh_data = legacy,
                                sensor_position = reference$sensor_position,
                                hpv_method = reference$method, penalty = penalty,
                                min_segment_days = min_segment_days)
  list(breaks = as.Date(result$changepoints), anchors = empty_anchors(),
       daily = tibble::as_tibble(result$daily_min),
       segments = tibble::as_tibble(result$segments),
       parameters = list(penalty = penalty, min_segment_days = min_segment_days))
}

#' Zero-flow breaks and anchors on dates chosen by the user
#'
#' @return List with `breaks`, `anchors` and `parameters`.
#' @keywords internal
#' @noRd
zero_flow_manual <- function(x, reference, dates, window, mode) {
  if (length(dates) == 0) {
    stop("Give the zero-flow `dates` for approach = \"manual\".", call. = FALSE)
  }
  tz <- x$tree$site$tz
  if (inherits(dates, "POSIXct")) {
    data <- reference$data[!is.na(reference$data$value), , drop = FALSE]
    nearest <- vapply(as.numeric(dates), function(t) {
      which.min(abs(as.numeric(data$datetime) - t))
    }, integer(1))
    anchors <- tibble::tibble(approach = "manual",
                              date = as.Date(data$datetime[nearest], tz = tz),
                              timestamp = data$datetime[nearest],
                              vh_value = data$value[nearest])
    breaks <- as.Date(dates, tz = tz)
  } else {
    breaks <- as.Date(dates)
    if (anyNA(breaks)) stop("Some `dates` could not be read as dates.", call. = FALSE)
    anchors <- predawn_mean_anchors(reference$data, breaks, window, mode, x, "manual")
  }
  list(breaks = sort(unique(breaks)), anchors = anchors,
       parameters = list(dates = dates))
}

#' Zero-flow anchor from a cut stem at the end of the deployment
#'
#' @return List with `breaks` (none), `anchors`, `daily` and `parameters`.
#' @keywords internal
#' @noRd
zero_flow_cut_stem <- function(x, reference, cut_time, settle_hours) {
  tz <- x$tree$site$tz
  if (is.null(cut_time)) {
    stop("Give `cut_time`, when the stem was cut, for approach = \"cut_stem\".",
         call. = FALSE)
  }
  if (is.character(cut_time)) cut_time <- as.POSIXct(cut_time, tz = tz)
  if (!inherits(cut_time, "POSIXct") || length(cut_time) != 1 || is.na(cut_time)) {
    stop("`cut_time` must be a single date-time.", call. = FALSE)
  }

  data <- reference$data
  after <- data$datetime >= cut_time + settle_hours * 3600 & !is.na(data$value)
  if (sum(after) < 2) {
    stop("Fewer than two readings after the cut and settling period: check ",
         "`cut_time` and `settle_hours`.", call. = FALSE)
  }
  start <- min(data$datetime[after])
  anchor <- tibble::tibble(approach = "cut_stem", date = as.Date(start, tz = tz),
                           timestamp = start, vh_value = mean(data$value[after]))
  list(breaks = as.Date(character()), anchors = anchor,
       daily = tibble::tibble(n_points = sum(after), mean = mean(data$value[after]),
                              sd = stats::sd(data$value[after]),
                              from = start, to = max(data$datetime[after])),
       parameters = list(cut_time = cut_time, settle_hours = settle_hours))
}

#' Filter by Minimum Spacing
#'
#' Ensures minimum spacing between selected dates, keeping those with lowest values.
#'
#' @param dates Vector of candidate dates
#' @param values Values corresponding to dates (lower is better)
#' @param min_spacing_days Minimum days between selected dates
#'
#' @return Integer vector of indices to keep
#' @keywords internal
#' @noRd
filter_stable_by_spacing <- function(dates, values, min_spacing_days) {
  if (length(dates) <= 1) {
    return(seq_along(dates))
  }

  selected_indices <- integer(0)
  candidates_remaining <- seq_along(dates)

  while (length(candidates_remaining) > 0) {
    # Select candidate with lowest value
    values_remaining <- values[candidates_remaining]
    best_local_idx <- which.min(values_remaining)[1]

    # which.min() returns integer(0) when every value is NA, so best_local_idx
    # becomes NA and nothing below can remove anything. Left unhandled this
    # spins forever, pinning a core and growing selected_indices without bound:
    # a hang with no error, which is far harder to diagnose than a failure.
    if (is.na(best_local_idx)) {
      break
    }

    best_idx <- candidates_remaining[best_local_idx]

    # Add to selected
    selected_indices <- c(selected_indices, best_idx)

    # Remove candidates within min_spacing_days
    best_date <- dates[best_idx]
    date_diffs <- abs(as.numeric(difftime(dates[candidates_remaining], best_date, units = "days")))

    # Always drop the candidate just selected. Testing the distance alone keeps
    # it whenever min_spacing_days <= 0 (its own distance is 0), and keeps any
    # NA distance as NA, either of which stops the loop from terminating.
    keep <- !is.na(date_diffs) & date_diffs >= min_spacing_days
    keep[best_local_idx] <- FALSE
    candidates_remaining <- candidates_remaining[keep]
  }

  # Sort by date order
  selected_indices <- sort(selected_indices)

  return(selected_indices)
}

# Print Methods -----------------------------------------------------------

