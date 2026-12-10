# Journal-style figures: mean diel courses, fingerprint heatmaps, seasonal
# panels, night/day ratios, hysteresis loops, the HRM window check of a single
# pulse, and sap flow beside the dendrometer record. Each has a data function
# reached through plot_data(), and plot_figure() draws it on
# ggplot2::theme_classic().
#
# Design: knowledge_docs/function_reasoning/20261207_journal_figures_reasoning.md

utils::globalVariables(c(
  "day_total",
  "depth_from_mm",
  "depth_mm",
  "depth_to_mm",
  "driver_value",
  "flow",
  "group",
  "jv",
  "jv_mean",
  "level",
  "line",
  "mean_ratio",
  "mean_value",
  "mid_mm",
  "night_total",
  "panel",
  "period",
  "ratio",
  "ring",
  "se",
  "series",
  "share_label",
  "time_of_day"
))

# ---------------------------------------------------------------------------
# Shared helpers
# ---------------------------------------------------------------------------

#' Sap flow readings for a figure
#'
#' @param source `"auto"` (whole-tree flow if integrated, else flux density,
#'   else heat velocity), `"tree"`, `"density"` or `"velocity"`.
#' @return Tibble of `datetime`, `method`, `sensor_position` (`"tree"` for
#'   whole-tree flow) and `value`, with attributes `source`, `unit` and
#'   `label`.
#' @keywords internal
#' @noRd
figure_sap_flow <- function(x, source = c("auto", "tree", "density", "velocity"),
                            methods = NULL, sensors = NULL) {
  source <- match.arg(source)
  has <- function(tab) is.data.frame(tab) && nrow(tab) > 0L
  if (source == "auto") {
    source <- if (has(x$flux$tree)) "tree" else if (has(x$flux$density)) "density" else "velocity"
  }
  tab <- switch(source, tree = x$flux$tree, density = x$flux$density,
                velocity = x$velocity)
  if (!has(tab)) {
    stop(switch(source,
                tree = "No whole-tree sap flow: run integrate_flux() first.",
                density = "No sap flux density: run calc_flux_density() first.",
                velocity = "No heat velocity: run calc_velocity() first."),
         call. = FALSE)
  }
  column <- c(tree = "q_total_l_hr", density = "jv_cm3_cm2_hr",
              velocity = "vh_cm_hr")[[source]]
  sensor <- if (source != "tree" && "sensor_position" %in% names(tab)) {
    tab$sensor_position
  } else {
    rep("tree", nrow(tab))
  }
  out <- tibble::tibble(datetime = tab$datetime, method = tab$method,
                        sensor_position = sensor, value = tab[[column]])
  if (!is.null(methods)) out <- out[out$method %in% methods, , drop = FALSE]
  if (!is.null(sensors) && source != "tree") {
    out <- out[out$sensor_position %in% sensors, , drop = FALSE]
  }
  if (nrow(out) == 0L) {
    stop("No sap flow readings for the chosen methods and sensors.", call. = FALSE)
  }
  attr(out, "source") <- source
  attr(out, "unit") <- c(tree = "L/hr", density = "cm3/cm2/hr",
                         velocity = "cm/hr")[[source]]
  attr(out, "label") <- c(
    tree = "Sap flow (L hr\u207b\u00b9)",
    density = "Sap flux density (cm\u00b3 cm\u207b\u00b2 hr\u207b\u00b9)",
    velocity = "Heat velocity (cm hr\u207b\u00b9)"
  )[[source]]
  out
}

#' Site time zone for figures
#' @keywords internal
#' @noRd
figure_tz <- function(x, times = NULL) {
  tz <- x$tree$site$tz %||% attr(times, "tzone") %||% "UTC"
  if (!nzchar(tz)) "UTC" else tz
}

#' Hours since local midnight
#' @keywords internal
#' @noRd
clock_hours <- function(times, tz) {
  lt <- as.POSIXlt(times, tz = tz)
  lt$hour + lt$min / 60 + lt$sec / 3600
}

#' Typical logging interval, in seconds
#' @keywords internal
#' @noRd
figure_interval <- function(times) {
  steps <- diff(sort(unique(as.numeric(times))))
  steps <- steps[steps > 0]
  if (length(steps) == 0L) 3600 else stats::median(steps)
}

#' Time-of-day bin width in minutes: the logging interval, between 10 and 60
#' @keywords internal
#' @noRd
figure_bin_minutes <- function(times) {
  min(60, max(10, round(figure_interval(times) / 60)))
}

#' Mean, standard error and count of `value` by `key`, vectorised
#' @return Data frame of `first` (row index of each key's first reading),
#'   `mean_value`, `se` and `n`.
#' @keywords internal
#' @noRd
group_stats <- function(value, key) {
  ok <- !is.na(value)
  value <- value[ok]
  rows <- which(ok)
  key <- key[ok]
  f <- factor(key, levels = unique(key))
  n <- tabulate(f, nlevels(f))
  total <- as.vector(rowsum(value, f, reorder = FALSE))
  mu <- total / n
  sq <- as.vector(rowsum((value - mu[as.integer(f)])^2, f, reorder = FALSE))
  se <- ifelse(n > 1L, sqrt(sq / (n - 1L)) / sqrt(n), NA_real_)
  data.frame(first = rows[match(levels(f), key)], mean_value = mu, se = se, n = n)
}

#' Sunrise, sunset and solar noon for each date
#'
#' From the site's latitude and longitude with suncalc, or the configured
#' fixed day hours (`figures.day_hours`) when the site has no location or the
#' sun does not rise or set.
#' @return Data frame of `date`, `sunrise`, `sunset` and `solar_noon` (POSIXct
#'   in the site time zone) and `source` (`"suncalc"` or `"fixed"`).
#' @keywords internal
#' @noRd
figure_sun_times <- function(x, dates, tz) {
  dates <- sort(unique(as.Date(dates)))
  day <- config_value(x, "figures.day_hours", default = c(6, 18))
  midnight <- as.POSIXct(format(dates), tz = tz)
  out <- data.frame(date = dates, sunrise = midnight + day[[1]] * 3600,
                    sunset = midnight + day[[2]] * 3600,
                    solar_noon = midnight + mean(day) * 3600, source = "fixed")
  lat <- x$tree$site$latitude
  lon <- x$tree$site$longitude
  located <- length(lat) == 1L && length(lon) == 1L && !is.na(lat) && !is.na(lon)
  if (located && length(dates) > 0L) {
    s <- suncalc::getSunlightTimes(date = dates, lat = lat, lon = lon,
                                   keep = c("sunrise", "sunset", "solarNoon"),
                                   tz = tz)
    ok <- !is.na(s$sunrise) & !is.na(s$sunset)
    out$sunrise[ok] <- s$sunrise[ok]
    out$sunset[ok] <- s$sunset[ok]
    out$solar_noon[ok] <- s$solarNoon[ok]
    out$source[ok] <- "suncalc"
  }
  out
}

#' Month or season of each reading
#' @keywords internal
#' @noRd
figure_groups <- function(times, tz, group, latitude = NA_real_) {
  month <- as.POSIXlt(times, tz = tz)$mon + 1L
  switch(
    group,
    none = factor(rep("All days", length(times))),
    month = factor(month.abb[month], levels = month.abb),
    season = {
      # Meteorological seasons, southern hemisphere unless the site is north
      # of the equator.
      south <- c("Summer", "Summer", "Autumn", "Autumn", "Autumn", "Winter",
                 "Winter", "Winter", "Spring", "Spring", "Spring", "Summer")
      north <- c("Winter", "Winter", "Spring", "Spring", "Spring", "Summer",
                 "Summer", "Summer", "Autumn", "Autumn", "Autumn", "Winter")
      names_by_month <- if (isTRUE(latitude > 0)) north else south
      order <- if (isTRUE(latitude > 0)) {
        c("Winter", "Spring", "Summer", "Autumn")
      } else {
        c("Summer", "Autumn", "Winter", "Spring")
      }
      factor(names_by_month[month], levels = order)
    }
  )
}

#' Daily means of a series, keeping days that are complete enough
#' @keywords internal
#' @noRd
daily_series <- function(times, value, tz, stats = c("mean", "max", "min"),
                         min_completeness = 0.8) {
  ok <- !is.na(value) & !is.na(times)
  times <- times[ok]
  value <- value[ok]
  if (length(value) == 0L) return(NULL)
  expected <- 86400 / figure_interval(times)
  date <- as.Date(times, tz = tz)
  n <- tapply(value, date, length)
  keep <- names(n)[n >= min_completeness * expected]
  if (length(keep) == 0L) return(NULL)
  out <- lapply(stats, function(s) {
    fun <- switch(s, mean = mean, max = max, min = min)
    v <- tapply(value, date, fun)[keep]
    data.frame(date = as.Date(keep), stat = s, value = as.numeric(v))
  })
  do.call(rbind, out)
}

# ---------------------------------------------------------------------------
# Figure data
# ---------------------------------------------------------------------------

#' Mean diel course
#' @keywords internal
#' @noRd
diel_figure_data <- function(x, source = "auto", methods = NULL, sensors = NULL,
                             group = c("month", "season", "none"),
                             bin_minutes = NULL) {
  group <- match.arg(group)
  d <- figure_sap_flow(x, source, methods, sensors)
  tz <- figure_tz(x, d$datetime)
  bin <- bin_minutes %||% figure_bin_minutes(d$datetime)
  tod <- floor(clock_hours(d$datetime, tz) * 60 / bin + 1e-9) * bin / 60
  grp <- figure_groups(d$datetime, tz, group, x$tree$site$latitude %||% NA_real_)
  s <- group_stats(d$value, paste(d$method, d$sensor_position, grp, tod, sep = "\r"))
  out <- tibble::tibble(
    method = d$method[s$first],
    sensor_position = d$sensor_position[s$first],
    group = grp[s$first],
    time_of_day = tod[s$first] + bin / 120,
    mean_value = s$mean_value,
    se = s$se,
    n = s$n
  )
  out <- out[order(out$method, out$sensor_position, out$group, out$time_of_day), ,
             drop = FALSE]
  sun <- figure_sun_times(x, as.Date(d$datetime, tz = tz), tz)
  attr(out, "night") <- c(
    sunrise = mean(clock_hours(sun$sunrise, tz)),
    sunset = mean(clock_hours(sun$sunset, tz))
  )
  attr(out, "label") <- attr(d, "label")
  attr(out, "bin_minutes") <- bin
  out
}

#' Fingerprint heatmap: time of day by date
#' @keywords internal
#' @noRd
fingerprint_figure_data <- function(x, source = "auto", methods = NULL,
                                    sensors = NULL, bin_minutes = NULL) {
  d <- figure_sap_flow(x, source, methods, sensors)
  tz <- figure_tz(x, d$datetime)
  bin <- bin_minutes %||% figure_bin_minutes(d$datetime)
  tod <- floor(clock_hours(d$datetime, tz) * 60 / bin + 1e-9) * bin / 60
  date <- as.Date(d$datetime, tz = tz)
  s <- group_stats(d$value, paste(d$method, d$sensor_position, date, tod, sep = "\r"))
  out <- tibble::tibble(
    date = date[s$first],
    time_of_day = tod[s$first] + bin / 120,
    method = d$method[s$first],
    sensor_position = d$sensor_position[s$first],
    value = s$mean_value
  )
  attr(out, "label") <- attr(d, "label")
  attr(out, "bin_minutes") <- bin
  out[order(out$method, out$sensor_position, out$date, out$time_of_day), , drop = FALSE]
}

#' Seasonal course: daily sap flow under daily weather and soil panels
#' @keywords internal
#' @noRd
seasonal_figure_data <- function(x, source = "auto", methods = NULL,
                                 sensors = NULL, panels = NULL,
                                 min_completeness = NULL) {
  min_completeness <- min_completeness %||%
    config_value(x, "figures.min_daily_completeness", default = 0.8)
  tz <- figure_tz(x, x$velocity$datetime)
  parts <- list()
  add <- function(name, label, d, series) {
    if (is.null(d) || nrow(d) == 0L) return(invisible())
    parts[[name]] <<- tibble::tibble(date = d$date, panel = label,
                                     series = series, value = d$value)
  }
  stat_names <- c(mean = "Daily mean", max = "Daily maximum", min = "Daily minimum")

  w <- x$weather
  if (is.data.frame(w) && "vpd_kpa" %in% names(w)) {
    d <- daily_series(w$datetime, w$vpd_kpa, tz, c("mean", "max"), min_completeness)
    if (!is.null(d)) add("vpd", "VPD (kPa)", d, unname(stat_names[d$stat]))
  }
  if (is.data.frame(w) && "air_temp_c" %in% names(w)) {
    d <- daily_series(w$datetime, w$air_temp_c, tz, c("mean", "max", "min"),
                      min_completeness)
    if (!is.null(d)) add("air_temp", "Air temperature (\u00b0C)", d, unname(stat_names[d$stat]))
  }
  s <- x$series
  if (is.data.frame(s)) {
    soil <- s[s$variable == "soil_moisture", , drop = FALSE]
    for (id in unique(soil$series)) {
      r <- soil[soil$series == id, , drop = FALSE]
      d <- daily_series(r$datetime, r$value, tz, "mean", min_completeness)
      unit <- r$unit[[1]]
      add(paste0("soil_", id), unit_label("Soil moisture", unit), d, id)
    }
    dendro <- s[s$variable == "dendrometer", , drop = FALSE]
    if ("twd" %in% names(dendro)) {
      for (id in unique(dendro$series)) {
        r <- dendro[dendro$series == id, , drop = FALSE]
        d <- daily_series(r$datetime, r$twd, tz, "max", min_completeness)
        add(paste0("twd_", id), unit_label("TWD", dendro_unit(r$unit[[1]])), d, id)
      }
    }
  }

  daily <- x$flux$daily
  use_daily <- identical(source, "auto") && is.data.frame(daily) && nrow(daily) > 0L
  if (use_daily) {
    if (!is.null(methods)) daily <- daily[daily$method %in% methods, , drop = FALSE]
    flow <- tibble::tibble(date = daily$date, panel = "Sap flow (L day\u207b\u00b9)",
                           series = daily$method, value = daily$q_total_l)
  } else {
    f <- figure_sap_flow(x, source, methods, sensors)
    pieces <- lapply(split(f, list(f$method, f$sensor_position), drop = TRUE), function(r) {
      d <- daily_series(r$datetime, r$value, tz, "mean", min_completeness)
      if (is.null(d)) return(NULL)
      name <- if (r$sensor_position[[1]] == "tree") r$method[[1]] else
        paste(r$method[[1]], r$sensor_position[[1]])
      tibble::tibble(date = d$date, panel = paste("Daily mean", tolower_first(attr(f, "label"))),
                     series = name, value = d$value)
    })
    flow <- do.call(rbind, pieces)
  }
  if (is.null(flow) || nrow(flow) == 0L) {
    stop("No complete days of sap flow to show.", call. = FALSE)
  }
  out <- do.call(rbind, c(unname(parts), list(flow)))
  out$panel_id <- c(rep(names(parts), vapply(parts, nrow, integer(1))),
                    rep("sap_flow", nrow(flow)))
  if (!is.null(panels)) {
    keep <- out$panel_id %in% panels | sub("_.*$", "", out$panel_id) %in% panels
    out <- out[keep, , drop = FALSE]
  }
  out$panel <- factor(out$panel, levels = unique(out$panel))
  out[order(out$panel, out$series, out$date), , drop = FALSE]
}

#' Lower-case the first letter of a label
#' @keywords internal
#' @noRd
tolower_first <- function(s) paste0(tolower(substr(s, 1, 1)), substring(s, 2))

#' Display unit of a dendrometer series
#' @keywords internal
#' @noRd
dendro_unit <- function(unit) if (identical(unit, "um")) "\u00b5m" else unit

#' Superscript characters used in labels
#' @keywords internal
#' @noRd
superscript_pattern <- "[\u207b\u00b9\u00b2\u00b3\u2070\u2074-\u2079]+"

#' A label as plotmath source text
#'
#' Labels are written with Unicode superscripts (cm hr^-1 as "cm hr\u207b\u00b9"),
#' but the superscript minus is not in the Latin-1 set that the `pdf()` and
#' `postscript()` devices use, so drawing it there fails. Plotmath draws the
#' same superscripts in every device.
#'
#' @param s A single string.
#' @return Plotmath source: a quoted string when `s` has no superscripts,
#'   otherwise text segments joined with `*` and superscripts as `^{-1}`.
#' @keywords internal
#' @noRd
plotmath_text <- function(s) {
  if (!grepl(superscript_pattern, s)) return(deparse(s))
  m <- gregexpr(superscript_pattern, s)
  sups <- regmatches(s, m)[[1]]
  texts <- regmatches(s, m, invert = TRUE)[[1]]
  plain <- chartr("\u207b\u00b9\u00b2\u00b3\u2070\u2074\u2075\u2076\u2077\u2078\u2079",
                  "-1230456789", sups)
  sup_expr <- ifelse(grepl("^-?[0-9]+$", plain), plain, vapply(plain, deparse, ""))
  out <- deparse(texts[1])
  for (i in seq_along(sups)) {
    out <- paste0(out, "^{", sup_expr[i], "}")
    if (nzchar(texts[i + 1])) out <- paste0(out, "*", deparse(texts[i + 1]))
  }
  out
}

#' A label ready to draw
#'
#' @param s A label, usually a single string.
#' @return `s` unchanged when it has no superscripts, otherwise an expression.
#' @keywords internal
#' @noRd
plotmath_label <- function(s) {
  if (!is.character(s) || length(s) != 1L || is.na(s) ||
      !grepl(superscript_pattern, s)) {
    return(s)
  }
  parse(text = plotmath_text(s), keep.source = FALSE)
}

#' Facet labeller that wraps labels and draws their superscripts
#'
#' Like [ggplot2::label_wrap_gen()]. A label that wraps, or has superscripts,
#' becomes plotmath, one line per wrapped line, each kept at full size.
#' Plotmath centres stacked lines, so every wrapped label is drawn this way
#' and the strips stay alike.
#'
#' @param width Line width in characters.
#' @return A labeller function.
#' @keywords internal
#' @noRd
label_wrap_plotmath <- function(width = 25) {
  function(labels) {
    lapply(labels, function(values) {
      lapply(as.character(values), function(s) {
        lines <- strwrap(s, width)
        if (length(lines) < 2L && !grepl(superscript_pattern, s)) return(s)
        lines <- sprintf("displaystyle(%s)", vapply(lines, plotmath_text, ""))
        txt <- Reduce(function(a, b) sprintf("atop(%s, %s)", a, b), lines, right = TRUE)
        parse(text = txt, keep.source = FALSE)
      })
    })
  }
}

#' A panel label with its unit in brackets, or without when there is none
#' @keywords internal
#' @noRd
unit_label <- function(name, unit) {
  if (length(unit) == 0L || is.na(unit[[1]]) || !nzchar(unit[[1]])) name else
    sprintf("%s (%s)", name, unit[[1]])
}

#' Night-time and daytime sap flow per day
#'
#' Day is sunrise to sunset; the night is sunset to the next sunrise and goes
#' with the day it follows.
#' @keywords internal
#' @noRd
night_day_figure_data <- function(x, source = "auto", methods = NULL,
                                  sensors = NULL, min_completeness = NULL) {
  min_completeness <- min_completeness %||%
    config_value(x, "figures.min_daily_completeness", default = 0.8)
  d <- figure_sap_flow(x, source, methods, sensors)
  d <- d[!is.na(d$value), , drop = FALSE]
  tz <- figure_tz(x, d$datetime)
  interval <- figure_interval(d$datetime)
  date <- as.Date(d$datetime, tz = tz)
  sun <- figure_sun_times(x, c(date - 1L, date, date + 1L), tz)
  i <- match(date, sun$date)
  is_day <- d$datetime >= sun$sunrise[i] & d$datetime < sun$sunset[i]
  owner <- date - as.integer(!is_day & d$datetime < sun$sunrise[i])
  period <- ifelse(is_day, "day", "night")

  s <- group_stats(d$value, paste(d$method, d$sensor_position, owner, period, sep = "\r"))
  tab <- data.frame(method = d$method[s$first],
                    sensor_position = d$sensor_position[s$first],
                    date = owner[s$first], period = period[s$first],
                    total = s$mean_value * s$n * interval / 3600, n = s$n)
  j <- match(tab$date, sun$date)
  next_sunrise <- sun$sunrise[match(tab$date + 1L, sun$date)]
  length_s <- ifelse(tab$period == "day",
                     as.numeric(sun$sunset[j]) - as.numeric(sun$sunrise[j]),
                     as.numeric(next_sunrise) - as.numeric(sun$sunset[j]))
  tab$completeness <- pmin(1, tab$n / (length_s / interval))

  day <- tab[tab$period == "day", , drop = FALSE]
  night <- tab[tab$period == "night", , drop = FALSE]
  k <- match(paste(day$method, day$sensor_position, day$date),
             paste(night$method, night$sensor_position, night$date))
  out <- tibble::tibble(
    date = day$date,
    method = day$method,
    sensor_position = day$sensor_position,
    day_total = day$total,
    night_total = night$total[k],
    day_completeness = day$completeness,
    night_completeness = night$completeness[k]
  )
  complete <- !is.na(out$night_completeness) &
    out$day_completeness >= min_completeness &
    out$night_completeness >= min_completeness
  out <- out[complete, , drop = FALSE]
  if (nrow(out) == 0L) {
    stop("No day has both its daytime and the night after it recorded.", call. = FALSE)
  }
  out$ratio <- ifelse(out$day_total > 0, out$night_total / out$day_total, NA_real_)
  both <- out$day_total + out$night_total
  out$night_fraction <- ifelse(both > 0, out$night_total / both, NA_real_)
  attr(out, "unit") <- sub("/hr$", "", attr(d, "unit"))
  attr(out, "sun_source") <- unique(sun$source)
  out[order(out$method, out$sensor_position, out$date), , drop = FALSE]
}

#' Sap flow against a weather driver over chosen days
#' @keywords internal
#' @noRd
hysteresis_figure_data <- function(x, dates = NULL,
                                   driver = c("vpd_kpa", "air_temp_c"),
                                   source = "auto", methods = NULL,
                                   sensors = NULL, n_days = NULL,
                                   bin_minutes = NULL) {
  driver <- match.arg(driver)
  w <- x$weather
  if (!is.data.frame(w) || !driver %in% names(w) || all(is.na(w[[driver]]))) {
    stop(sprintf("No %s in the weather data.",
                 if (driver == "vpd_kpa") "VPD" else "air temperature"),
         call. = FALSE)
  }
  d <- figure_sap_flow(x, source, methods, sensors)
  tz <- figure_tz(x, d$datetime)
  bin_s <- 60 * (bin_minutes %||% config_value(x, "figures.hysteresis_bin_minutes",
                                               default = 60))
  n_days <- n_days %||% config_value(x, "figures.hysteresis_days", default = 3)

  bin_of <- function(t) floor(as.numeric(t) / bin_s) * bin_s
  flow <- group_stats(d$value, paste(d$method, d$sensor_position, bin_of(d$datetime),
                                     sep = "\r"))
  wb <- bin_of(w$datetime)
  drv <- group_stats(w[[driver]], wb)
  start <- bin_of(d$datetime)[flow$first]
  out <- tibble::tibble(
    datetime = as.POSIXct(start + bin_s / 2, origin = "1970-01-01", tz = tz),
    method = d$method[flow$first],
    sensor_position = d$sensor_position[flow$first],
    flow = flow$mean_value,
    driver_value = drv$mean_value[match(start, wb[drv$first])]
  )
  out <- out[!is.na(out$flow) & !is.na(out$driver_value), , drop = FALSE]
  out$date <- as.Date(out$datetime, tz = tz)

  per_day <- 86400 / bin_s
  if (is.null(dates)) {
    # The days with the highest mean of the driver among complete days: on
    # days of high demand the loops are widest.
    counts <- tapply(out$datetime, out$date, function(t) length(unique(t)))
    full <- as.Date(names(counts)[counts >= 0.8 * per_day])
    if (length(full) == 0L) stop("No day has a full record of sap flow and weather.",
                                 call. = FALSE)
    means <- tapply(out$driver_value, out$date, mean)[as.character(full)]
    dates <- sort(full[order(-means)][seq_len(min(n_days, length(full)))])
  } else {
    dates <- as.Date(dates)
  }
  out <- out[out$date %in% dates, , drop = FALSE]
  if (nrow(out) == 0L) {
    stop("No sap flow and weather readings on the chosen days.", call. = FALSE)
  }
  sun <- figure_sun_times(x, out$date, tz)
  noon <- sun$solar_noon[match(out$date, sun$date)]
  out$period <- factor(ifelse(out$datetime < noon, "Morning", "Afternoon"),
                       levels = c("Morning", "Afternoon"))
  out$time_of_day <- clock_hours(out$datetime, tz)
  attr(out, "driver") <- driver
  attr(out, "driver_label") <- if (driver == "vpd_kpa") "VPD (kPa)" else
    "Air temperature (\u00b0C)"
  attr(out, "label") <- attr(d, "label")
  out[order(out$method, out$sensor_position, out$datetime), , drop = FALSE]
}

#' Downstream / upstream rise ratio through and around the HRM window
#'
#' For the HRM the ratio should be steady inside the window (Burgess et al.
#' 2001); its relative standard deviation and slope there are checked against
#' `figures.pulse_window` settings.
#' @keywords internal
#' @noRd
pulse_window_figure_data <- function(x, pulse_id = NULL) {
  p <- pulse_plot_data(x, pulse_id = pulse_id)
  windows <- attr(p, "windows")
  hrm <- windows[windows$window == "HRM", , drop = FALSE]
  rsd_max <- config_value(x, "figures.pulse_window.rsd_max_pct", default = 5)
  slope_max <- config_value(x, "figures.pulse_window.slope_max_per_s", default = 0.003)

  pieces <- list()
  summary <- list()
  for (s in unique(p$sensor_position)) {
    down <- p[p$sensor_position == s & p$direction == "downstream", , drop = FALSE]
    up <- p[p$sensor_position == s & p$direction == "upstream", , drop = FALSE]
    if (nrow(down) == 0L || nrow(up) == 0L) next
    u <- up$rise_c[match(down$time_s, up$time_s)]
    ratio <- ifelse(down$time_s > 0 & !is.na(u) & u > 0 & down$rise_c > 0,
                    down$rise_c / u, NA_real_)
    w <- hrm[hrm$sensor_position == s, , drop = FALSE]
    start <- if (nrow(w) > 0L) w$start_s[[1]] else
      config_value(x, "hrm.start_seconds", default = 60) + hrm_window_offset(x)
    end <- if (nrow(w) > 0L) w$end_s[[1]] else
      config_value(x, "hrm.end_seconds", default = 100) + hrm_window_offset(x)
    inside <- down$time_s >= start & down$time_s <= end
    pieces[[s]] <- tibble::tibble(time_s = down$time_s, sensor_position = s,
                                  ratio = ratio, in_window = inside)
    r <- ratio[inside]
    t <- down$time_s[inside]
    ok <- !is.na(r)
    mean_r <- if (any(ok)) mean(r[ok]) else NA_real_
    rsd <- if (sum(ok) > 1L) 100 * stats::sd(r[ok]) / mean_r else NA_real_
    slope <- if (sum(ok) > 1L) unname(stats::coef(stats::lm(r[ok] ~ t[ok]))[[2]]) else NA_real_
    pass <- isTRUE(abs(rsd) <= rsd_max) && isTRUE(abs(slope) <= slope_max)
    summary[[s]] <- tibble::tibble(
      sensor_position = s, start_s = start, end_s = end, n = sum(ok),
      mean_ratio = mean_r, rsd_pct = rsd, slope_per_s = slope,
      quality_flag = if (pass) "OK" else "WARNING",
      flag_reason = if (pass) NA_character_ else paste(c(
        if (!isTRUE(abs(rsd) <= rsd_max)) sprintf("ratio RSD above %g%%", rsd_max),
        if (!isTRUE(abs(slope) <= slope_max)) sprintf("ratio slope above %g per s", slope_max)
      ), collapse = "; ")
    )
  }
  if (length(pieces) == 0L) {
    stop("This pulse has no matching downstream and upstream traces.", call. = FALSE)
  }
  out <- do.call(rbind, unname(pieces))
  out <- out[out$time_s > 0, , drop = FALSE]
  attr(out, "summary") <- do.call(rbind, unname(summary))
  attr(out, "pulse_id") <- attr(p, "pulse_id")
  attr(out, "datetime") <- attr(p, "datetime")
  attr(out, "thresholds") <- c(rsd_max_pct = rsd_max, slope_max_per_s = slope_max)
  out
}

#' Sap flow with stem radius change and tree water deficit
#' @keywords internal
#' @noRd
dendro_flux_figure_data <- function(x, source = "auto", methods = NULL,
                                    sensors = NULL, dendrometers = NULL) {
  s <- x$series
  dendro <- if (is.data.frame(s)) s[s$variable == "dendrometer", , drop = FALSE] else NULL
  if (!is.null(dendrometers) && !is.null(dendro)) {
    dendro <- dendro[dendro$series %in% dendrometers, , drop = FALSE]
  }
  if (is.null(dendro) || nrow(dendro) == 0L) {
    stop("No dendrometer series: import one on the Data input page.", call. = FALSE)
  }
  f <- figure_sap_flow(x, source, methods, sensors)
  from <- max(min(f$datetime), min(dendro$datetime))
  to <- min(max(f$datetime), max(dendro$datetime))
  if (from >= to) {
    stop("The sap flow and dendrometer records do not overlap.", call. = FALSE)
  }
  f <- f[f$datetime >= from & f$datetime <= to, , drop = FALSE]
  dendro <- dendro[dendro$datetime >= from & dendro$datetime <= to, , drop = FALSE]
  dendro <- dendro[order(dendro$series, dendro$datetime), , drop = FALSE]
  unit <- dendro_unit(dendro$unit[[1]])

  value <- if ("value_clean" %in% names(dendro)) dendro$value_clean else dendro$value
  first <- stats::ave(value, dendro$series, FUN = function(v) v[!is.na(v)][1])
  flow_name <- ifelse(f$sensor_position == "tree", f$method,
                      paste(f$method, f$sensor_position))
  panels <- c(attr(f, "label"), unit_label("Stem radius change", unit),
              unit_label("TWD", unit))
  out <- rbind(
    tibble::tibble(datetime = f$datetime, panel = panels[[1]], series = flow_name,
                   value = f$value),
    tibble::tibble(datetime = dendro$datetime, panel = panels[[2]],
                   series = dendro$series, value = value - first)
  )
  if ("twd" %in% names(dendro)) {
    out <- rbind(out, tibble::tibble(datetime = dendro$datetime, panel = panels[[3]],
                                     series = dendro$series, value = dendro$twd))
  }
  out$panel <- factor(out$panel, levels = intersect(panels, unique(out$panel)))
  out
}

#' Radial integration method recorded in the object's history
#'
#' @param x A `sapflow` object.
#' @return Character scalar: `"linear_decay"` or `"constant_velocity"`.
#' @keywords internal
#' @noRd
integration_method_used <- function(x) {
  hist <- x$history
  if (is.list(hist) && length(hist) > 0L) {
    for (i in rev(seq_along(hist))) {
      entry <- hist[[i]]
      if (is.list(entry) && identical(entry$step, "integrate_flux")) {
        m <- entry$args$method
        if (is.character(m) && length(m) == 1L && !is.na(m) && nzchar(m)) {
          return(m)
        }
        return("linear_decay")
      }
    }
  }
  "linear_decay"
}

#' A simulated radial profile matching the ring levels
#'
#' A smooth curve of sap flux density against depth that is zero at the
#' cambium, rises to a peak and falls back to zero at the sapwood-heartwood
#' boundary: `jv = a (u^p) (1 - u)^q`, with `u` the depth over the sapwood
#' depth. The height `a` makes the area under the curve over the sapwood
#' equal the area under the rings' horizontal levels as integrated; the shape
#' (`p` between 0.3 and 3, `q` between 0.5 and 6, so the rise is quick but
#' not vertical) is fitted so the curve's mean over each ring is as close as
#' it can be to the ring's level. With fewer rings than shape parameters, a
#' weak pull towards a typical shape (`p = 0.6`, `q = 1.5`: an early peak)
#' keeps the fit defined. The curve is for display; the totals use the
#' rings.
#'
#' @param from_mm,to_mm Ring depths from the cambium (mm).
#' @param level Each ring's level (mean sap flux density as integrated).
#' @param sapwood_mm Sapwood depth (mm).
#' @param method Method name for the output.
#' @param n Number of points along the curve.
#' @return Tibble of `method`, `depth_mm` and `jv`, empty when no ring has a
#'   positive level.
#' @keywords internal
#' @noRd
simulated_radial_profile <- function(from_mm, to_mm, level, sapwood_mm, method,
                                     n = 200L) {
  empty <- tibble::tibble(method = character(0), depth_mm = numeric(0),
                          jv = numeric(0))
  ok <- is.finite(from_mm) & is.finite(to_mm) & is.finite(level) & to_mm > from_mm
  if (!any(ok) || !is.finite(sapwood_mm) || sapwood_mm <= 0 ||
      !any(level[ok] > 0)) {
    return(empty)
  }
  u1 <- pmax(from_mm[ok], 0) / sapwood_mm
  u2 <- pmin(to_mm[ok], sapwood_mm) / sapwood_mm
  target <- pmax(level[ok], 0)
  width <- u2 - u1
  # Mean of u^p (1 - u)^q over each ring, from the regularised incomplete beta.
  ring_mean <- function(p, q) {
    beta(p + 1, q + 1) *
      (stats::pbeta(u2, p + 1, q + 1) - stats::pbeta(u1, p + 1, q + 1)) / width
  }
  # Height a makes the total area under the curve equal the total under the
  # ring levels; the shape then matches each ring as closely as it can.
  fit_a <- function(m) sum(width * target) / sum(width * m)
  scale <- max(target)^2
  cost <- function(par) {
    p <- exp(par[[1]])
    q <- exp(par[[2]])
    m <- ring_mean(p, q)
    a <- fit_a(m)
    sum(width * (a * m - target)^2) / scale +
      1e-3 * ((par[[1]] - log(0.6))^2 + (par[[2]] - log(1.5))^2)
  }
  best <- stats::optim(c(log(0.6), log(1.5)), cost, method = "L-BFGS-B",
                       lower = log(c(0.3, 0.5)), upper = log(c(3, 6)))
  p <- exp(best$par[[1]])
  q <- exp(best$par[[2]])
  a <- fit_a(ring_mean(p, q))
  u <- seq(0, 1, length.out = n)
  tibble::tibble(method = method, depth_mm = u * sapwood_mm,
                 jv = a * u^p * (1 - u)^q)
}

#' Radial sap flux profile data for each sapwood ring
#'
#' @param x A `sapflow` object with integrated whole-tree sap flow.
#' @param methods Velocity methods to include; `NULL` keeps all integrated
#'   methods.
#' @param dates Optional `Date` vector; keeps density rows whose local date
#'   lies within `range(dates)`, inclusive.
#' @return Tibble of ring depths, areas, mean sap flux density and flow share
#'   by method, with attributes `profile`, `sensors`, `integration`,
#'   `sapwood_depth_mm`, `dates` and `label`.
#' @keywords internal
#' @noRd
radial_profile_figure_data <- function(x, methods = NULL, dates = NULL) {
  tree <- x$flux$tree
  areas <- x$flux$areas
  if (!is.data.frame(tree) || nrow(tree) == 0L ||
      !is.list(areas) || !is.data.frame(areas$rings) ||
      nrow(areas$rings) == 0L) {
    stop("Whole-tree sap flow is needed: run integrate_flux() first.",
         call. = FALSE)
  }

  available <- unique(tree$method)
  if (is.null(methods)) {
    methods <- available
  } else {
    methods <- available[available %in% methods]
  }
  if (length(methods) == 0L) {
    stop("No whole-tree sap flow for the chosen methods.", call. = FALSE)
  }
  methods <- sort(methods)

  dens <- x$flux$density
  if (!is.data.frame(dens) || nrow(dens) == 0L) {
    stop("No sap flux density on the chosen dates.", call. = FALSE)
  }
  dens <- dens[dens$method %in% methods, , drop = FALSE]
  tz <- figure_tz(x, dens$datetime)
  local_date <- as.Date(dens$datetime, tz = tz)
  if (!is.null(dates)) {
    dates <- as.Date(dates)
    if (length(dates) == 0L || all(is.na(dates))) {
      stop("No sap flux density on the chosen dates.", call. = FALSE)
    }
    date_lim <- range(dates, na.rm = TRUE)
    keep <- !is.na(local_date) &
      local_date >= date_lim[[1L]] &
      local_date <= date_lim[[2L]]
    dens <- dens[keep, , drop = FALSE]
    local_date <- local_date[keep]
  }
  if (nrow(dens) == 0L) {
    stop("No sap flux density on the chosen dates.", call. = FALSE)
  }

  integration <- integration_method_used(x)
  unmeasured_factor <- if (identical(integration, "constant_velocity")) 1 else 0.5
  cambium_cm <- areas$tree_dimensions$cambium_radius_cm

  rings <- areas$rings
  depth_from_mm <- (cambium_cm - rings$outer_radius_cm) * 10
  depth_to_mm <- (cambium_cm - rings$inner_radius_cm) * 10
  ord_rings <- order(depth_from_mm)
  rings <- rings[ord_rings, , drop = FALSE]
  depth_from_mm <- depth_from_mm[ord_rings]
  depth_to_mm <- depth_to_mm[ord_rings]

  measured <- as.logical(rings$measured)
  ring_levels <- c("Outer sensor", "Inner sensor", "Unmeasured")
  ring_label <- ifelse(
    !measured, "Unmeasured",
    ifelse(rings$sensor_source == "outer", "Outer sensor", "Inner sensor")
  )
  ring_factor <- droplevels(factor(ring_label, levels = ring_levels))

  feeding <- unique(rings$sensor_source[rings$area_cm2 > 0])
  landmark_depth_mm <- function(pos) {
    val <- areas$probe_landmarks[[paste0(pos, "_sensor_depth_cm")]]
    if (is.numeric(val) && length(val) == 1L) val * 10 else NA_real_
  }
  feeding_depths_mm <- vapply(feeding, landmark_depth_mm, numeric(1L))
  ord_feed <- order(feeding_depths_mm)
  feeding <- feeding[ord_feed]
  feeding_depths_mm <- unname(feeding_depths_mm[ord_feed])

  ring_parts <- vector("list", length(methods))
  profile_parts <- vector("list", length(methods))
  sensor_parts <- vector("list", length(methods))
  simulated_parts <- vector("list", length(methods))
  n_rings <- nrow(rings)

  for (i in seq_along(methods)) {
    m <- methods[[i]]
    dm <- dens[dens$method == m, , drop = FALSE]

    jv_mean <- numeric(n_rings)
    flow <- numeric(n_rings)

    for (k in seq_len(n_rings)) {
      src <- rings$sensor_source[[k]]
      jv <- dm$jv_cm3_cm2_hr[dm$sensor_position == src]
      ok <- !is.na(jv)
      mu <- if (any(ok)) mean(jv[ok]) else NA_real_
      jv_sum <- sum(jv[ok])
      fac <- if (isTRUE(measured[[k]])) 1 else unmeasured_factor

      jv_mean[[k]] <- mu
      flow[[k]] <- rings$area_cm2[[k]] * fac * jv_sum
    }

    total_flow <- sum(flow)
    share <- if (is.finite(total_flow) && total_flow != 0) {
      flow / total_flow
    } else {
      rep(NA_real_, n_rings)
    }

    ring_parts[[i]] <- tibble::tibble(
      method = rep(m, n_rings),
      ring = ring_factor,
      ring_name = rings$ring_name,
      measured = measured,
      sensor_source = rings$sensor_source,
      depth_from_mm = depth_from_mm,
      depth_to_mm = depth_to_mm,
      area_cm2 = rings$area_cm2,
      jv_mean = jv_mean,
      share = share
    )

    # Each ring's level as integrated: its sensor's mean, times the factor
    # for unmeasured sapwood (half under linear decay to the heartwood).
    level <- jv_mean * ifelse(measured, 1, unmeasured_factor)
    profile_parts[[i]] <- tibble::tibble(
      method = rep(m, n_rings),
      depth_from_mm = depth_from_mm,
      depth_to_mm = depth_to_mm,
      level = level
    )

    s_mean <- vapply(feeding, function(pos) {
      jv <- dm$jv_cm3_cm2_hr[dm$sensor_position == pos]
      ok <- !is.na(jv)
      if (any(ok)) mean(jv[ok]) else NA_real_
    }, numeric(1L))

    sensor_parts[[i]] <- tibble::tibble(
      method = rep(m, length(feeding)),
      sensor_position = feeding,
      depth_mm = feeding_depths_mm,
      jv_mean = unname(s_mean)
    )
    simulated_parts[[i]] <- simulated_radial_profile(
      depth_from_mm, depth_to_mm, level,
      areas$tree_dimensions$actual_sapwood_cm * 10, m
    )
  }

  out <- do.call(rbind, ring_parts)
  out <- out[order(out$method, out$depth_from_mm), , drop = FALSE]
  attr(out, "profile") <- do.call(rbind, profile_parts)
  attr(out, "sensors") <- do.call(rbind, sensor_parts)
  attr(out, "simulated") <- do.call(rbind, simulated_parts)
  attr(out, "integration") <- integration
  attr(out, "sapwood_depth_mm") <- areas$tree_dimensions$actual_sapwood_cm * 10
  attr(out, "dates") <- if (any(!is.na(local_date))) {
    range(local_date, na.rm = TRUE)
  } else {
    as.Date(c(NA_character_, NA_character_))
  }
  attr(out, "label") <- "Sap flux density (cm\u00b3 cm\u207b\u00b2 hr\u207b\u00b9)"
  out
}

# ---------------------------------------------------------------------------
# Plot
# ---------------------------------------------------------------------------

#' Plot a journal-style figure
#'
#' Draws one of the figures common in sap flow papers, on
#' [ggplot2::theme_classic()]. The data behind each comes from
#' [plot_data()] with the same name.
#'
#' Sap flow is whole-tree flow (L/hr) once [integrate_flux()] has run, else
#' sap flux density once [calc_flux_density()] has run, else heat velocity;
#' choose with `source`. Times of day are in the site's standard time. Day and
#' night come from sunrise and sunset at the site's latitude and longitude,
#' or the configured fixed hours (`figures.day_hours`, 06:00 to 18:00) when the
#' site has no location.
#'
#' @param x A `sapflow` object.
#' @param figure One of:
#'   - `"diel"`: the mean diel course, mean and standard error at each time
#'     of day, one line per month (or season); night is shaded.
#'   - `"fingerprint"`: a heatmap of sap flow by date and time of day.
#'   - `"seasonal"`: daily sap flow (litres per day once [aggregate_flux()]
#'     has run) under panels of daily VPD, air temperature, soil moisture and
#'     tree water deficit, as available.
#'   - `"night_day"`: night-time over daytime sap flow for each day. The
#'     night is sunset to the next sunrise.
#'   - `"hysteresis"`: hourly sap flow against VPD (or air temperature) over
#'     a few days, morning and afternoon coloured apart.
#'   - `"pulse_window"`: the downstream / upstream temperature rise ratio of
#'     one heat pulse, with the HRM window shaded and its steadiness (relative
#'     standard deviation and slope) checked.
#'   - `"dendro_flux"`: sap flow above stem radius change and tree water
#'     deficit, over the time both were recorded.
#'   - `"radial_profile"`: mean sap flux density by depth from the cambium,
#'     as [integrate_flux()] used it: each sensor's ring at that sensor's
#'     value and the unmeasured sapwood falling to zero at the heartwood
#'     (`"linear_decay"`) or held level (`"constant_velocity"`). Each ring is
#'     labelled with its share of tree water use. A simulated profile, zero
#'     at the cambium and at the heartwood, is fitted so that its mean over
#'     each ring matches the ring's level: it shows the shape the rings stand
#'     in for.
#' @param ... Options for the figure, passed to [plot_data()]: `source`
#'   (`"auto"`, `"tree"`, `"density"` or `"velocity"`), `methods` and
#'   `sensors` for the time-series figures; `group` (`"month"`, `"season"`
#'   or `"none"`) and `bin_minutes` for `"diel"`; `bin_minutes` for
#'   `"fingerprint"`; `panels` and `min_completeness` for `"seasonal"`;
#'   `min_completeness` for `"night_day"`; `dates`, `driver` (`"vpd_kpa"` or
#'   `"air_temp_c"`), `n_days` and `bin_minutes` for `"hysteresis"`;
#'   `pulse_id` for `"pulse_window"`; `dendrometers` for `"dendro_flux"`;
#'   `methods` and `dates` (the first and last day to average) for
#'   `"radial_profile"`.
#'
#' @return A ggplot object.
#' @seealso [plot_data()], [plot_flux()].
#' @export
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-01 00:00", tz = "Australia/Perth") +
#'     rep(0:479, 2) * 1800,
#'   pulse_id = rep(1:480, 2),
#'   method = "HRM",
#'   sensor_position = rep(c("outer", "inner"), each = 480),
#'   vh_raw_cm_hr = rep(0.4 + 8 * pmax(0, sin(((0:479) %% 48 - 12) / 48 * 2 * pi)), 2)
#' )
#' x <- sapflow(velocity = vh, site = list(latitude = -31.95, longitude = 115.86,
#'                                         tz = "Australia/Perth"))
#' plot_figure(x, "diel", group = "none")
#' plot_figure(x, "fingerprint")
#' plot_figure(x, "night_day")
plot_figure <- function(x,
                        figure = c("diel", "fingerprint", "seasonal", "night_day",
                                   "hysteresis", "pulse_window", "dendro_flux",
                                   "radial_profile"),
                        ...) {
  check_sapflow(x)
  figure <- match.arg(figure)
  d <- plot_data(x, figure, ...)
  switch(
    figure,
    diel = plot_diel_figure(d),
    fingerprint = plot_fingerprint_figure(d),
    seasonal = plot_seasonal_figure(d),
    night_day = plot_night_day_figure(d),
    hysteresis = plot_hysteresis_figure(d),
    pulse_window = plot_pulse_window_figure(d),
    dendro_flux = plot_dendro_flux_figure(d),
    radial_profile = plot_radial_profile_figure(d)
  )
}

#' Facets for method and sensor, when there is more than one
#' @keywords internal
#' @noRd
method_sensor_facets <- function(d, scales = "fixed", ncol = NULL) {
  many <- length(unique(paste(d$method, d$sensor_position))) > 1L
  if (!many) return(NULL)
  if (all(d$sensor_position == "tree")) {
    ggplot2::facet_wrap(~ method, scales = scales, ncol = ncol)
  } else {
    ggplot2::facet_wrap(~ method + sensor_position, scales = scales, ncol = ncol)
  }
}

plot_diel_figure <- function(d) {
  night <- attr(d, "night")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = time_of_day, y = mean_value,
                                       colour = group, fill = group)) +
    ggplot2::annotate("rect", xmin = 0, xmax = night[["sunrise"]], ymin = -Inf,
                      ymax = Inf, fill = "grey90") +
    ggplot2::annotate("rect", xmin = night[["sunset"]], xmax = 24, ymin = -Inf,
                      ymax = Inf, fill = "grey90") +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = mean_value - se, ymax = mean_value + se),
                         alpha = 0.2, colour = NA, na.rm = TRUE) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::scale_x_continuous(breaks = seq(0, 24, 6), limits = c(0, 24),
                                expand = c(0, 0)) +
    method_sensor_facets(d) +
    ggplot2::labs(title = "Mean diel course",
                  subtitle = "Mean \u00b1 standard error at each time of day; night shaded",
                  x = "Time of day (h)", y = plotmath_label(attr(d, "label")),
                  colour = NULL, fill = NULL) +
    ggplot2::theme_classic()
  if (length(unique(d$group)) == 1L) p <- p + ggplot2::theme(legend.position = "none")
  p
}

plot_fingerprint_figure <- function(d) {
  bin <- attr(d, "bin_minutes") %||% 60
  ggplot2::ggplot(d, ggplot2::aes(x = date, y = time_of_day, fill = value)) +
    ggplot2::geom_tile(width = 1, height = bin / 60) +
    ggplot2::scale_fill_viridis_c(option = "viridis", na.value = "white") +
    ggplot2::scale_y_continuous(breaks = seq(0, 24, 6), limits = c(0, 24),
                                expand = c(0, 0)) +
    method_sensor_facets(d, ncol = 1) +
    ggplot2::labs(title = "Sap flow fingerprint",
                  subtitle = "Mean sap flow by date and time of day",
                  x = NULL, y = "Time of day (h)", fill = plotmath_label(attr(d, "label"))) +
    ggplot2::theme_classic() +
    ggplot2::theme(legend.position = "bottom")
}

plot_seasonal_figure <- function(d) {
  ggplot2::ggplot(d, ggplot2::aes(x = date, y = value, colour = series)) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::facet_grid(panel ~ ., scales = "free_y",
                        labeller = label_wrap_plotmath(width = 14)) +
    ggplot2::labs(title = "Seasonal course",
                  subtitle = "Daily sap flow with daily weather and soil conditions",
                  x = NULL, y = NULL, colour = NULL) +
    ggplot2::theme_classic() +
    ggplot2::theme(strip.background = ggplot2::element_blank(),
                   strip.text.y = ggplot2::element_text(angle = 0, hjust = 0))
}

plot_night_day_figure <- function(d) {
  facets <- if (!all(d$sensor_position == "tree")) ggplot2::facet_wrap(~ sensor_position)
  ggplot2::ggplot(d, ggplot2::aes(x = date, y = ratio, colour = method)) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::geom_point(size = 1, na.rm = TRUE) +
    ggplot2::scale_colour_brewer(palette = "Dark2") +
    facets +
    ggplot2::labs(title = "Night-time sap flow",
                  subtitle = "Sap flow from sunset to the next sunrise over sap flow from sunrise to sunset",
                  x = NULL, y = "Night / day sap flow", colour = "Method") +
    ggplot2::theme_classic()
}

plot_hysteresis_figure <- function(d) {
  rows <- if (all(d$sensor_position == "tree")) ggplot2::vars(method) else
    ggplot2::vars(method, sensor_position)
  ggplot2::ggplot(d, ggplot2::aes(x = driver_value, y = flow)) +
    ggplot2::geom_path(colour = "grey60") +
    ggplot2::geom_point(ggplot2::aes(colour = period), size = 1.5) +
    ggplot2::scale_colour_manual(values = c(Morning = "#D95F02", Afternoon = "#1B9E77")) +
    ggplot2::facet_grid(rows = rows, cols = ggplot2::vars(date), scales = "free_y") +
    ggplot2::labs(title = "Sap flow hysteresis",
                  subtitle = "Hourly sap flow against the driver through each day",
                  x = plotmath_label(attr(d, "driver_label")),
                  y = plotmath_label(attr(d, "label")), colour = NULL) +
    ggplot2::theme_classic()
}

plot_pulse_window_figure <- function(d) {
  s <- attr(d, "summary")
  # Drawn with parse = TRUE, so the superscript works in every device.
  s$label <- vapply(sprintf("RSD %.1f%%, slope %.4f s\u207b\u00b9 (%s)", s$rsd_pct,
                            s$slope_per_s, s$quality_flag), plotmath_text, "")
  when <- attr(d, "datetime")
  ggplot2::ggplot(d, ggplot2::aes(x = time_s, y = ratio)) +
    ggplot2::geom_rect(data = s, ggplot2::aes(xmin = start_s, xmax = end_s,
                                              ymin = -Inf, ymax = Inf),
                       inherit.aes = FALSE, fill = "grey90") +
    ggplot2::geom_hline(data = s, ggplot2::aes(yintercept = mean_ratio),
                        linetype = "dashed", colour = "grey40", na.rm = TRUE) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::geom_text(data = s, ggplot2::aes(x = Inf, y = Inf, label = label),
                       inherit.aes = FALSE, hjust = 1.05, vjust = 1.5, size = 3,
                       parse = TRUE) +
    ggplot2::facet_wrap(~ sensor_position, scales = "free_y") +
    ggplot2::labs(title = "HRM window check",
                  subtitle = paste0("Downstream / upstream rise ratio; HRM window shaded",
                                    if (!is.null(when)) paste0(" (pulse at ", format(when), ")")),
                  x = "Time since heat pulse (s)", y = "Rise ratio") +
    ggplot2::theme_classic()
}

plot_dendro_flux_figure <- function(d) {
  ggplot2::ggplot(d, ggplot2::aes(x = datetime, y = value, colour = series)) +
    ggplot2::geom_line(na.rm = TRUE) +
    ggplot2::facet_grid(panel ~ ., scales = "free_y",
                        labeller = label_wrap_plotmath(width = 14)) +
    ggplot2::labs(title = "Sap flow and stem water",
                  subtitle = "Sap flow, stem radius change and tree water deficit",
                  x = NULL, y = NULL, colour = NULL) +
    ggplot2::theme_classic() +
    ggplot2::theme(strip.background = ggplot2::element_blank(),
                   strip.text.y = ggplot2::element_text(angle = 0, hjust = 0))
}

#' Plot the radial sap flux profile across sapwood rings
#'
#' @param d Output from `radial_profile_figure_data()`.
#' @return A `ggplot` object.
#' @keywords internal
#' @noRd
plot_radial_profile_figure <- function(d) {
  ring_fills <- c(
    "Outer sensor" = "#9ECAE1",
    "Inner sensor" = "#C7E9C0",
    "Unmeasured" = "grey85"
  )
  profile <- attr(d, "profile")
  sensors <- attr(d, "sensors")
  simulated <- attr(d, "simulated")
  integration <- attr(d, "integration")

  d$mid_mm <- (d$depth_from_mm + d$depth_to_mm) / 2
  d$share_label <- ifelse(is.na(d$share), "", sprintf("%.0f%%", 100 * d$share))

  # The legend says how the unmeasured ring was estimated.
  unmeasured_desc <- if (identical(integration, "constant_velocity")) {
    "Unmeasured (sensor value)"
  } else {
    "Unmeasured (half the sensor value)"
  }
  fill_labels <- c("Outer sensor" = "Outer sensor", "Inner sensor" = "Inner sensor",
                   "Unmeasured" = unmeasured_desc)
  shown <- intersect(names(ring_fills), unique(as.character(d$ring)))
  line_names <- c("Ring level, as integrated", "Simulated profile")
  profile$line <- line_names[[1]]
  if (is.data.frame(simulated) && nrow(simulated) > 0L) {
    simulated$line <- line_names[[2]]
  } else {
    simulated <- NULL
  }
  facets <- if (length(unique(d$method)) > 1L) ggplot2::facet_wrap(~ method)
  simulated_layer <- if (!is.null(simulated)) {
    ggplot2::geom_line(
      data = simulated,
      ggplot2::aes(x = depth_mm, y = jv, colour = line, linetype = line),
      inherit.aes = FALSE, linewidth = 0.8, na.rm = TRUE
    )
  }

  ggplot2::ggplot(d) +
    ggplot2::geom_rect(
      ggplot2::aes(xmin = depth_from_mm, xmax = depth_to_mm,
                   ymin = -Inf, ymax = Inf, fill = ring),
      alpha = 0.35
    ) +
    # Each ring's level only: no vertical joins between rings.
    ggplot2::geom_segment(
      data = profile,
      ggplot2::aes(x = depth_from_mm, xend = depth_to_mm, y = level, yend = level,
                   colour = line, linetype = line),
      inherit.aes = FALSE, linewidth = 0.8, na.rm = TRUE
    ) +
    simulated_layer +
    ggplot2::geom_point(
      data = sensors,
      ggplot2::aes(x = depth_mm, y = jv_mean),
      size = 2.5,
      inherit.aes = FALSE,
      na.rm = TRUE
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = mid_mm, y = Inf, label = share_label),
      vjust = 1.5,
      size = 3.5
    ) +
    ggplot2::scale_fill_manual(
      values = ring_fills,
      breaks = shown,
      labels = unname(fill_labels[shown])
    ) +
    ggplot2::scale_colour_manual(
      values = stats::setNames(c("black", "#4A6FA5"), line_names)
    ) +
    ggplot2::scale_linetype_manual(
      values = stats::setNames(c("solid", "dashed"), line_names)
    ) +
    # Headroom above the profile for the share labels.
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.02, 0.15))) +
    ggplot2::expand_limits(y = 0) +
    facets +
    ggplot2::labs(
      title = "Radial sap flux profile",
      subtitle = "Mean sap flux density by depth; labels give each ring's share of water use",
      x = "Depth from cambium (mm)",
      y = plotmath_label(attr(d, "label")),
      fill = NULL, colour = NULL, linetype = NULL
    ) +
    ggplot2::guides(fill = ggplot2::guide_legend(order = 1),
                    colour = ggplot2::guide_legend(order = 2),
                    linetype = ggplot2::guide_legend(order = 2)) +
    ggplot2::theme_classic() +
    ggplot2::theme(legend.position = "bottom", legend.box = "vertical")
}
