# Journal-style figures on a synthetic record with known answers.

figure_hours <- function(t) {
  lt <- as.POSIXlt(t, tz = "Australia/Perth")
  lt$hour + lt$min / 60
}

# Night flow of 1 cm/hr; a daytime hump to 11 cm/hr between 06:00 and 18:00.
figure_flow <- function(hour) {
  ifelse(hour >= 6 & hour < 18, 10 * sin((hour - 6) / 12 * pi), 0) + 1
}

figure_sapflow <- function(days = 10, located = FALSE) {
  tz <- "Australia/Perth"
  start <- as.POSIXct("2024-10-01 00:00", tz = tz)
  t <- start + (seq_len(days * 48) - 1) * 1800
  flow <- figure_flow(figure_hours(t))
  vh <- data.frame(datetime = rep(t, 2), pulse_id = rep(seq_along(t), 2),
                   method = "HRM", sensor_position = rep(c("outer", "inner"), each = length(t)),
                   vh_raw_cm_hr = c(flow, flow / 2))

  wt <- start + (seq_len(days * 144) - 1) * 600
  wh <- figure_hours(wt)
  day <- as.numeric(as.Date(wt, tz = tz) - as.Date("2024-10-01"))
  weather <- data.frame(
    datetime = wt,
    air_temp_c = 15 + 8 * sin((wh - 9) / 24 * 2 * pi),
    relative_humidity = 60,
    vpd_kpa = 0.3 + (1 + day / 5) * pmax(0, sin((wh - 8) / 12 * pi))
  )

  st <- start + (seq_len(days * 96) - 1) * 900
  sh <- figure_hours(st)
  dendro <- data.frame(datetime = st, series = "tree_01", variable = "dendrometer",
                       value = round(1000 - 20 * pmax(0, sin((sh - 7) / 12 * pi)) / 0.27) * 0.27,
                       unit = "um")
  dendro <- clean_dendro(dendro, resolution = 0.27)
  soil <- data.frame(datetime = st, series = "soil_10cm", variable = "soil_moisture",
                     value = 20 - as.numeric(st - start) / 86400 * 0.5, unit = "%")
  soil[setdiff(names(dendro), names(soil))] <- NA
  series <- rbind(as.data.frame(dendro), soil[names(dendro)])

  site <- if (located) {
    list(latitude = -31.95, longitude = 115.86, tz = tz)
  } else {
    list(tz = tz)
  }
  suppressWarnings(sapflow(velocity = vh, weather = weather, series = series, site = site))
}

test_that("the mean diel course averages each time of day", {
  x <- figure_sapflow()
  d <- plot_data(x, "diel", group = "none")
  outer <- d[d$sensor_position == "outer", ]
  expect_equal(nrow(outer), 48)
  expect_equal(outer$time_of_day, seq(0.25, 23.75, by = 0.5))
  expect_equal(outer$mean_value, figure_flow(outer$time_of_day - 0.25))
  expect_equal(outer$n, rep(10L, 48))
  expect_equal(outer$se, rep(0, 48))
  expect_equal(unname(attr(d, "night")), c(6, 18))

  # Months and seasons: October is spring in the south.
  expect_identical(levels(droplevels(plot_data(x, "diel", group = "month")$group)), "Oct")
  expect_identical(as.character(unique(plot_data(x, "diel", group = "season")$group)),
                   "Spring")
  expect_s3_class(ggplot2::ggplot_build(plot_figure(x, "diel")), "ggplot_built")
})

test_that("the fingerprint holds one cell per date and time of day", {
  x <- figure_sapflow(days = 4)
  d <- plot_data(x, "fingerprint", sensors = "outer")
  expect_equal(nrow(d), 4 * 48)
  expect_equal(d$value, figure_flow(d$time_of_day - 0.25))
  expect_setequal(d$date, as.Date("2024-10-01") + 0:3)
  expect_s3_class(ggplot2::ggplot_build(plot_figure(x, "fingerprint")), "ggplot_built")
})

test_that("the seasonal panels stack daily weather, soil and stem water over sap flow", {
  x <- figure_sapflow()
  d <- plot_data(x, "seasonal", sensors = "outer")
  expect_identical(levels(d$panel), c(
    "VPD (kPa)", "Air temperature (\u00b0C)", "Soil moisture (%)",
    "TWD (\u00b5m)", "Daily mean heat velocity (cm hr\u207b\u00b9)"
  ))
  flow <- d[d$panel_id == "sap_flow", ]
  expect_equal(nrow(flow), 10)
  expect_equal(flow$value, rep(mean(figure_flow(seq(0, 23.5, 0.5))), 10))
  vpd_max <- d[d$panel_id == "vpd" & d$series == "Daily maximum", ]
  expect_true(all(diff(vpd_max$value) > 0))

  # A series with no unit is labelled without one.
  no_unit <- x
  no_unit$series$unit[no_unit$series$variable == "soil_moisture"] <- NA
  expect_true("Soil moisture" %in% levels(plot_data(no_unit, "seasonal")$panel))

  only <- plot_data(x, "seasonal", sensors = "outer", panels = c("vpd", "sap_flow"))
  expect_setequal(unique(only$panel_id), c("vpd", "sap_flow"))
  expect_s3_class(ggplot2::ggplot_build(plot_figure(x, "seasonal")), "ggplot_built")
})

test_that("night/day ratios pair each day with the night after it", {
  x <- figure_sapflow()
  d <- plot_data(x, "night_day", sensors = "outer")
  # The last night runs past the record, so its day is left out.
  expect_equal(d$date, as.Date("2024-10-01") + 0:8)
  day_hours <- seq(6, 17.5, by = 0.5)
  day_total <- sum(figure_flow(day_hours)) * 0.5
  expect_equal(d$day_total, rep(day_total, 9))
  expect_equal(d$night_total, rep(12, 9))
  expect_equal(d$ratio, rep(12 / day_total, 9))
  expect_equal(d$night_fraction, rep(12 / (12 + day_total), 9))
  expect_identical(attr(d, "sun_source"), "fixed")

  # With a location, sunrise and sunset come from suncalc.
  y <- figure_sapflow(located = TRUE)
  expect_identical(attr(plot_data(y, "night_day"), "sun_source"), "suncalc")
  expect_s3_class(ggplot2::ggplot_build(plot_figure(y, "night_day")), "ggplot_built")
})

test_that("hysteresis pairs hourly sap flow with the driver on the most demanding days", {
  x <- figure_sapflow()
  d <- plot_data(x, "hysteresis", sensors = "outer")
  expect_equal(sort(unique(d$date)), as.Date("2024-10-01") + 7:9)
  expect_setequal(as.character(d$period), c("Morning", "Afternoon"))
  expect_true(all(d$time_of_day[d$period == "Morning"] < 12))
  # Each hour holds two sap flow readings and six weather readings.
  one <- d[d$date == as.Date("2024-10-09") & d$time_of_day == 10.5, ]
  expect_equal(one$flow, mean(figure_flow(c(10, 10.5))))
  wt <- as.POSIXct("2024-10-09 10:00", tz = "Australia/Perth") + (0:5) * 600
  day <- 8
  expect_equal(one$driver_value,
               mean(0.3 + (1 + day / 5) * pmax(0, sin((figure_hours(wt) - 8) / 12 * pi))))

  chosen <- plot_data(x, "hysteresis", dates = "2024-10-02", driver = "air_temp_c")
  expect_identical(unique(chosen$date), as.Date("2024-10-02"))
  expect_identical(attr(chosen, "driver"), "air_temp_c")
  expect_s3_class(ggplot2::ggplot_build(plot_figure(x, "hysteresis")), "ggplot_built")

  no_weather <- x
  no_weather$weather <- NULL
  expect_error(plot_data(no_weather, "hysteresis"), "No VPD")
})

test_that("the pulse-window check finds a steady ratio on symmetric needles", {
  v <- 10
  x <- sapflow(pulses = synthetic_pulses(rep(v, 3)), probe = "symmetrical",
               site = list(tz = "UTC"))
  x <- calc_velocity(x, methods = "HRM", k = 0.0025)
  d <- plot_data(x, "pulse_window", pulse_id = 2L)
  s <- attr(d, "summary")
  expect_setequal(s$sensor_position, c("outer", "inner"))
  # 60 s after the end of the symmetrical probe's 2 s pulse.
  expect_equal(s$start_s, c(62, 62))
  expect_equal(s$mean_ratio, rep(exp(v * 0.5 / (0.0025 * 3600)), 2), tolerance = 0.01)
  expect_true(all(s$rsd_pct < 1))
  expect_identical(s$quality_flag, c("OK", "OK"))
  # The window the HRM used, as calc_velocity() recorded it.
  expect_equal(unique(s$end_s), unique(velocity(x)$hrm_window_end_sec))
  expect_true(all(d$in_window == (d$time_s >= s$start_s[[1]] & d$time_s <= s$end_s[[1]])))
  expect_s3_class(ggplot2::ggplot_build(plot_figure(x, "pulse_window", pulse_id = 2L)),
                  "ggplot_built")

  # Needles at unequal distances: the ratio drifts through the window.
  y <- sapflow(pulses = synthetic_pulses(rep(v, 3), x_down = 0.6, x_up = 0.4),
               probe = "symmetrical", site = list(tz = "UTC"))
  y <- calc_velocity(y, methods = "HRM", k = 0.0025)
  s <- attr(plot_data(y, "pulse_window", pulse_id = 2L), "summary")
  expect_identical(unique(s$quality_flag), "WARNING")
  expect_match(s$flag_reason, "ratio")
})

test_that("sap flow lines up with stem radius change and tree water deficit", {
  x <- figure_sapflow(days = 4)
  d <- plot_data(x, "dendro_flux", sensors = "outer")
  expect_identical(levels(d$panel), c("Heat velocity (cm hr\u207b\u00b9)",
                                      "Stem radius change (\u00b5m)", "TWD (\u00b5m)"))
  radius <- d[d$panel == "Stem radius change (\u00b5m)", ]
  expect_equal(radius$value[[1]], 0)
  expect_true(all(d$value[d$panel == "TWD (\u00b5m)"] >= 0, na.rm = TRUE))
  expect_s3_class(ggplot2::ggplot_build(plot_figure(x, "dendro_flux")), "ggplot_built")

  y <- figure_sapflow(days = 2)
  y$series <- NULL
  expect_error(plot_data(y, "dendro_flux"), "No dendrometer")
})

test_that("figures use whole-tree flow once it is integrated", {
  x <- figure_sapflow(days = 3)
  wood <- system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
  x <- suppressWarnings(sapflow(velocity = velocity(x)[c("datetime", "pulse_id", "method",
                                                         "sensor_position", "vh_raw_cm_hr")],
                                probe = "symmetrical", wood = wood,
                                weather = x$weather, series = x$series,
                                site = list(tz = "Australia/Perth")))
  x <- suppressWarnings(aggregate_flux(integrate_flux(calc_flux_density(x))))
  d <- plot_data(x, "diel", group = "none")
  expect_identical(unique(d$sensor_position), "tree")
  expect_match(attr(d, "label"), "Sap flow")
  s <- plot_data(x, "seasonal")
  flow <- s[s$panel_id == "sap_flow", ]
  daily <- flux(x, "daily")
  expect_equal(flow$value, daily$q_total_l[match(paste(flow$date, flow$series),
                                                  paste(daily$date, daily$method))])
  expect_error(plot_data(x, "diel", source = "nothing"))
})

radial_sapflow <- function(days = 3, ...) {
  x <- figure_sapflow(days = days)
  wood <- system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
  x <- suppressWarnings(sapflow(velocity = velocity(x)[c("datetime", "pulse_id", "method",
                                                         "sensor_position", "vh_raw_cm_hr")],
                                probe = "symmetrical", wood = wood,
                                site = list(tz = "Australia/Perth")))
  suppressWarnings(aggregate_flux(integrate_flux(calc_flux_density(x), ...)))
}

test_that("the radial profile splits water use between the rings as integrated", {
  expect_error(plot_data(figure_sapflow(days = 2), "radial_profile"), "integrate_flux")

  # 40 mm of sapwood: both sensors in sapwood, unmeasured beyond the inner one.
  x <- radial_sapflow(geometry = list(sapwood_thickness = 4))
  d <- plot_data(x, "radial_profile")
  expect_identical(as.character(d$ring), c("Outer sensor", "Inner sensor", "Unmeasured"))
  expect_equal(d$depth_from_mm[1], 0)
  expect_equal(d$depth_to_mm[-3], d$depth_from_mm[-1])
  expect_equal(d$depth_to_mm[3], attr(d, "sapwood_depth_mm"))
  expect_equal(sum(d$share), 1)
  tree <- flux(x, "tree")
  expect_equal(d$share, c(sum(tree$q_outer_cm3_hr), sum(tree$q_inner_cm3_hr),
                          sum(tree$q_unmeasured_cm3_hr)) / sum(tree$q_total_cm3_hr))
  # Linear decay: the unmeasured ring's level is half its sensor's value.
  prof <- attr(d, "profile")
  expect_equal(prof$level, d$jv_mean * c(1, 1, 0.5))
  expect_identical(attr(d, "integration"), "linear_decay")
  # The simulated profile is zero at both ends, holds the same area as the
  # ring levels, and its mean over each ring is near the ring's level.
  sim <- attr(d, "simulated")
  expect_equal(sim$jv[c(1, nrow(sim))], c(0, 0))
  expect_true(all(sim$jv >= 0))
  f <- stats::splinefun(sim$depth_mm, sim$jv)
  width <- prof$depth_to_mm - prof$depth_from_mm
  area <- mapply(function(a, b) stats::integrate(f, a, b)$value,
                 prof$depth_from_mm, prof$depth_to_mm)
  expect_equal(sum(area), sum(width * prof$level), tolerance = 0.01)
  expect_equal(area / width, prof$level, tolerance = 0.25)
  p <- plot_figure(x, "radial_profile")
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot_built")

  # One day only changes the averages, not the rings.
  one <- plot_data(x, "radial_profile", dates = as.Date("2024-10-02"))
  expect_equal(attr(one, "dates"), rep(as.Date("2024-10-02"), 2))
  expect_equal(one$area_cm2, d$area_cm2)

  flat <- radial_sapflow(geometry = list(sapwood_thickness = 4), method = "constant_velocity")
  flat_d <- plot_data(flat, "radial_profile")
  expect_equal(attr(flat_d, "profile")$level, flat_d$jv_mean)

  # The sample tree's 20 mm of sapwood puts the inner sensor in heartwood.
  shallow <- plot_data(radial_sapflow(), "radial_profile")
  expect_identical(as.character(shallow$ring), c("Outer sensor", "Unmeasured"))
  expect_identical(attr(shallow, "sensors")$sensor_position, "outer")
  expect_s3_class(ggplot2::ggplot_build(plot_figure(radial_sapflow(), "radial_profile")),
                  "ggplot_built")
})

test_that("labels with superscripts become plotmath", {
  expect_identical(plotmath_text("VPD (kPa)"), "\"VPD (kPa)\"")
  expect_identical(plotmath_text("Heat velocity (cm hr\u207b\u00b9)"),
                   "\"Heat velocity (cm hr\"^{-1}*\")\"")
  expect_identical(plotmath_text("cm\u00b3 cm\u207b\u00b2"), "\"cm\"^{3}*\" cm\"^{-2}")
  expect_identical(plotmath_label("VPD (kPa)"), "VPD (kPa)")
  expect_type(plotmath_label("Sap flow (L hr\u207b\u00b9)"), "expression")
  lab <- label_wrap_plotmath(14)(list(panel = c("VPD (kPa)", "Sap flow (L day\u207b\u00b9)",
                                                 "Air temperature (\u00b0C)")))
  expect_identical(lab$panel[[1]], "VPD (kPa)")
  expect_type(lab$panel[[2]], "expression")
  # A label that wraps is stacked the same way, superscripts or not.
  expect_type(lab$panel[[3]], "expression")
})

test_that("figures with superscript units draw on the pdf() device", {
  # The superscript minus is outside pdf()'s Latin-1 encoding, so drawing it
  # as text fails there; plotmath does not.
  x <- figure_sapflow()
  f <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(f)
  on.exit(grDevices::dev.off(), add = TRUE)
  for (type in c("diel", "fingerprint", "seasonal", "hysteresis", "dendro_flux")) {
    expect_no_error(print(plot_figure(x, type)))
  }
  y <- sapflow(pulses = synthetic_pulses(rep(10, 3)), probe = "symmetrical",
               site = list(tz = "UTC"))
  y <- calc_velocity(y, methods = "HRM", k = 0.0025)
  expect_no_error(print(plot_figure(y, "pulse_window", pulse_id = 2L)))
})
