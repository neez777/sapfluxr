hrm_rows <- function(v) v[v$method == "HRM" & v$pulse_id > 0, , drop = FALSE]

test_that("multi-stable with velocity and VPD reproduces legacy dual-stable", {
  legacy <- golden_stage("dual_stable")
  # Legacy VPD test (mean and SD); a vector replaces the Wang et al. default.
  x <- find_zero_flow(golden_flagged(), approach = "stable",
                      sources = c("velocity", "vpd"), min_segment_days = 3,
                      criteria = list(vpd = c(mean_max = 0.5, sd_max = 0.1)))
  zf <- x$zero_flow

  # Same nights as legacy. Legacy took the lowest predawn reading as the
  # offset; the anchor is now the predawn mean, so it sits at or above it.
  expect_identical(length(zf$anchors$vh_value), nrow(legacy$changepoints))
  expect_true(all(zf$anchors$vh_value >= legacy$changepoints$vh_value - 1e-10))

  # Legacy labelled each night with its UTC date (as.Date() on a Perth time),
  # one day early for a 02:00-06:00 window; dates are now site standard time.
  expect_identical(zf$breaks, legacy$dual_stable_dates + 1)
  expect_identical(zf$anchors$date,
                   as.Date(zf$anchors$timestamp, tz = "Australia/Perth"))

  daily <- zf$runs[[1]]$daily
  expect_true(all(c("velocity_mean", "vpd_sd", "pass_all", "selected") %in% names(daily)))
  expect_identical(sort(daily$date[daily$selected]), zf$breaks)

  # The offset is the mean over the same predawn window the night was judged on.
  expect_equal(zf$anchors$vh_value,
               daily$velocity_mean[match(zf$anchors$date, daily$date)],
               tolerance = 1e-10)
})

test_that("anchors are the predawn mean, timed at the middle of the window", {
  tz <- "Australia/Perth"
  days <- golden_stage("dual_stable")$dual_stable_dates[1:2] + 1
  x <- find_zero_flow(golden_flagged(), approach = "manual", dates = days)
  a <- x$zero_flow$anchors
  expect_identical(a$date, days)
  ref <- x$velocity
  ref <- ref[ref$method == "HRM" & ref$sensor_position == "outer" &
               !is.na(ref$vh_cm_hr), ]
  hour <- as.integer(format(ref$datetime, "%H", tz = tz))
  for (k in seq_len(nrow(a))) {
    w <- ref[as.Date(ref$datetime, tz = tz) == a$date[k] & hour >= 2 & hour < 6, ]
    expect_equal(a$vh_value[k], mean(w$vh_cm_hr), tolerance = 1e-10)
    mid <- (min(as.numeric(w$datetime)) + max(as.numeric(w$datetime))) / 2
    expect_equal(as.numeric(a$timestamp[k]), mid)
  }
})

test_that("changepoint detection reproduces legacy PELT dates", {
  legacy <- golden_stage("changepoints_pelt")
  x <- suppressMessages(find_zero_flow(golden_flagged(), approach = "changepoint",
                                       penalty = "BIC", min_segment_days = 3))
  expect_identical(x$zero_flow$breaks, as.Date(legacy$changepoints))
  expect_identical(nrow(x$zero_flow$anchors), 0L)
})

test_that("the AIC penalty finds at least as many changepoints as BIC", {
  bic <- suppressMessages(find_zero_flow(golden_flagged(), approach = "changepoint",
                                         penalty = "BIC", min_segment_days = 3))
  aic <- suppressMessages(find_zero_flow(golden_flagged(), approach = "changepoint",
                                         penalty = "AIC", min_segment_days = 3))
  expect_gte(length(aic$zero_flow$breaks), length(bic$zero_flow$breaks))
})

test_that("segment spacing correction reproduces legacy", {
  legacy <- golden_stage("spacing_segment")
  base <- golden_flagged()
  first_day <- as.Date(min(base$velocity$datetime), tz = "Australia/Perth")
  x <- find_zero_flow(base, approach = "manual", dates = first_day)
  x <- correct_spacing(x, model = "segment", math = "burgess")

  m <- match_legacy_rows(hrm_rows(velocity(x)), hrm_rows(legacy))
  expect_equal(m$new$vh_spacing_cm_hr, m$legacy$Vh_cm_hr_sc, tolerance = 1e-10)
  expect_equal(m$new$spacing_a, m$legacy$spacing_correction_a, tolerance = 1e-10)
  expect_equal(m$new$spacing_b, m$legacy$spacing_correction_b, tolerance = 1e-10)
  expect_equal(m$new$zero_offset_cm_hr, m$legacy$baseline_offset_cm_hr, tolerance = 1e-10)

  v <- velocity(x)
  expect_true(all(is.na(v$vh_spacing_cm_hr[v$method != "HRM"])))
  expect_equal(v$vh_cm_hr[v$method == "HRM" & !is.na(v$vh_spacing_cm_hr)],
               v$vh_spacing_cm_hr[v$method == "HRM" & !is.na(v$vh_spacing_cm_hr)])
})

test_that("gradient spacing correction reproduces legacy (reference offsets on both sensors)", {
  legacy <- golden_stage("spacing_gradient")
  x <- find_zero_flow(golden_flagged(), approach = "stable",
                      sources = c("velocity", "vpd"), min_segment_days = 3,
                      criteria = list(vpd = c(mean_max = 0.5, sd_max = 0.1)))
  # Legacy offsets were the lowest predawn reading; anchors are now the
  # predawn mean. Give the legacy anchors to check the gradient maths.
  old <- golden_stage("dual_stable")$changepoints
  x$zero_flow$anchors$timestamp <- old$timestamp
  x$zero_flow$anchors$vh_value <- old$vh_value
  x <- correct_spacing(x, model = "gradient", math = "burgess")

  m <- match_legacy_rows(hrm_rows(velocity(x)), hrm_rows(legacy))
  expect_equal(m$new$vh_spacing_cm_hr, m$legacy$Vh_cm_hr_sc, tolerance = 1e-10)
  expect_equal(m$new$zero_offset_cm_hr, m$legacy$baseline_offset_cm_hr, tolerance = 1e-10)
  expect_equal(m$new$spacing_a, m$legacy$spacing_correction_a, tolerance = 1e-10)
})

# A synthetic HRM series: diurnal flow on a constant offset.
synthetic_vh <- function(days = 6, offset = -0.4, sensors = "outer", start = "2024-10-01") {
  n <- days * 48
  t <- as.POSIXct(paste(start, "00:00"), tz = "UTC") + (seq_len(n) - 1) * 1800
  flow <- 6 * pmax(0, sin(((seq_len(n) - 1) %% 48 - 12) / 48 * 2 * pi))
  grid <- expand.grid(i = seq_len(n), sensor_position = sensors, stringsAsFactors = FALSE)
  data.frame(datetime = t[grid$i], pulse_id = grid$i, method = "HRM",
             sensor_position = grid$sensor_position,
             vh_raw_cm_hr = flow[grid$i] + offset)
}

test_that("a cut-stem offset corrects the whole record", {
  vh <- synthetic_vh(days = 4)
  cut <- as.POSIXct("2024-10-03 12:00", tz = "UTC")
  after <- vh$datetime >= cut
  vh$vh_raw_cm_hr[after] <- -0.4 + stats::rnorm(sum(after), sd = 0.01)
  x <- sapflow(velocity = vh, probe = "symmetrical", site = list(tz = "UTC"))
  x <- find_zero_flow(x, approach = "cut_stem", cut_time = "2024-10-03 12:00")
  expect_identical(nrow(x$zero_flow$anchors), 1L)
  expect_equal(x$zero_flow$anchors$vh_value, -0.4, tolerance = 0.01)
  expect_equal(as.numeric(x$zero_flow$anchors$timestamp), as.numeric(cut + 2 * 3600))

  y <- correct_spacing(x, model = "gradient", math = "linear")
  v <- velocity(y)
  expect_equal(mean(v$vh_cm_hr[v$datetime >= cut]), 0, tolerance = 0.01)
  expect_equal(unique(round(v$zero_offset_cm_hr, 6)), round(x$zero_flow$anchors$vh_value, 6))

  expect_error(find_zero_flow(x, approach = "cut_stem"), "cut_time")
})

test_that("stable anchors and a cut-stem anchor combine with add = TRUE", {
  vh <- synthetic_vh(days = 10, offset = -0.3)
  x <- sapflow(velocity = vh, probe = "symmetrical", site = list(tz = "UTC"))
  x <- find_zero_flow(x, sources = "velocity", min_segment_days = 2)
  n_stable <- nrow(x$zero_flow$anchors)
  expect_gt(n_stable, 1)

  y <- find_zero_flow(x, approach = "cut_stem", cut_time = "2024-10-10 00:00", add = TRUE)
  expect_identical(nrow(y$zero_flow$anchors), n_stable + 1L)
  expect_identical(sort(unique(y$zero_flow$anchors$approach)), c("cut_stem", "stable"))
  expect_identical(steps(y)$step, c("sapflow", "find_zero_flow", "find_zero_flow"))
  expect_true(any(grepl("add = TRUE", write_script(y))))

  # Without add, a new search replaces the old one.
  # nothing came after it, so replacing it needs no warning
  expect_no_warning(z <- find_zero_flow(y, sources = "velocity", min_segment_days = 2))
  expect_identical(unique(z$zero_flow$anchors$approach), "stable")
})

test_that("multi-stable can use soil, wind and dendrometer sources", {
  vh <- synthetic_vh(days = 6, offset = -0.2)
  times <- unique(vh$datetime)
  wet_day <- as.Date(times, tz = "UTC") == as.Date("2024-10-04")
  hour <- as.integer(format(times, "%H", tz = "UTC"))
  weather <- data.frame(datetime = times, air_temp_c = 15, relative_humidity = 90,
                        wind_speed_m_s = ifelse(wet_day, 0.2, 3))
  dendro_value <- 100 + ifelse(hour < 7, 0, sin(hour / 24 * 2 * pi) * 5) +
    ifelse(wet_day, 0, (hour < 7) * hour * 2)
  series <- rbind(
    data.frame(datetime = times, series = "probe_1", variable = "soil_moisture",
               value = ifelse(wet_day, 0.35, 0.15), unit = "m3/m3"),
    data.frame(datetime = times, series = "e2", variable = "dendrometer",
               value = dendro_value, unit = NA)
  )
  x <- sapflow(velocity = vh, weather = weather, series = series,
               probe = "symmetrical", site = list(tz = "UTC"))

  y <- find_zero_flow(x, sources = c("velocity", "soil", "wind"), min_segment_days = 1)
  expect_identical(y$zero_flow$breaks, as.Date("2024-10-04"))
  daily <- y$zero_flow$runs[[1]]$daily
  expect_true(all(c("soil_mean", "wind_mean", "soil_pass") %in% names(daily)))

  z <- find_zero_flow(x, sources = c("velocity", "dendro"), min_segment_days = 1,
                      series = list(dendro = "e2"))
  expect_true(as.Date("2024-10-04") %in% z$zero_flow$breaks)

  expect_error(find_zero_flow(x, sources = "rain"), "Unknown source")
  expect_error(find_zero_flow(x, sources = "dendro", series = list(dendro = "nope")),
               "No dendrometer series")
  expect_error(find_zero_flow(x, sources = "velocity",
                              criteria = list(velocity = c(median_max = 1))),
               "Unknown criterion")
  no_weather <- sapflow(velocity = vh, site = list(tz = "UTC"))
  expect_error(find_zero_flow(no_weather, sources = "vpd"), "weather")
})

test_that("the default VPD test is low and steady, and criteria combine", {
  vh <- synthetic_vh(days = 6, offset = -0.2)
  times <- unique(vh$datetime)
  day <- as.Date(times, tz = "UTC")
  hour <- as.integer(format(times, "%H", tz = "UTC"))
  # 2024-10-02: calm. 2024-10-03: calm but one reading of 0.08 kPa.
  # 2024-10-04: low mean (0.15 kPa) but unsteady. Other nights: 0.5 kPa.
  vpd <- ifelse(day %in% as.Date(c("2024-10-02", "2024-10-03")), 0.02, 0.5)
  vpd[day == as.Date("2024-10-03") & hour == 3][1] <- 0.08
  gusty <- day == as.Date("2024-10-04")
  vpd[gusty] <- ifelse(hour[gusty] %% 2 == 0, 0, 0.3)
  weather <- data.frame(datetime = times, air_temp_c = 15, relative_humidity = 90,
                        vpd_kpa = vpd)
  x <- sapflow(velocity = vh, weather = weather, probe = "symmetrical",
               site = list(tz = "UTC"))
  expect_identical(config_value(x, "zero_flow.criteria")$vpd,
                   list(mean_max = 0.2, sd_max = 0.1))

  nights <- function(...) {
    find_zero_flow(x, sources = "vpd", min_segment_days = 1, ...)$zero_flow$breaks
  }
  calm <- as.Date(c("2024-10-02", "2024-10-03"))
  expect_identical(nights(), calm)
  daily <- find_zero_flow(x, sources = "vpd", min_segment_days = 1)$zero_flow$runs[[1]]$daily
  expect_equal(daily$vpd_max[daily$date == as.Date("2024-10-03")], 0.08)

  # A list adds to the defaults; NULL drops one; a vector replaces them all.
  expect_identical(nights(criteria = list(vpd = list(max_max = 0.05))), calm[1])
  three <- c(calm, as.Date("2024-10-04"))
  expect_identical(nights(criteria = list(vpd = list(sd_max = NULL))), three)
  expect_identical(nights(criteria = list(vpd = c(mean_max = 0.3))), three)
})

test_that("hourly rates of change are smoothed, scale-free and seasonal", {
  times <- as.POSIXct("2024-10-01", tz = "UTC") + seq(0, 14 * 86400 - 600, by = 600)
  hour <- as.numeric(format(times, "%H", tz = "UTC")) +
    as.numeric(format(times, "%M", tz = "UTC")) / 60
  day <- as.Date(times, tz = "UTC")
  # A daily swing (amplitude 10 in week one, 40 in week two) on a large
  # offset, plus a steady rise of 6 units per hour.
  amplitude <- ifelse(day < as.Date("2024-10-08"), 10, 40)
  base <- 5000 + amplitude * sin(hour / 24 * 2 * pi)
  rates <- function(value) {
    sapfluxr:::add_hourly_rates(data.frame(datetime = times, value = value), "UTC",
                                smooth_minutes = 60, swing_days = 7)
  }

  ramp <- rates(6 * as.numeric(times - times[1], units = "hours"))
  expect_equal(stats::median(ramp$rate, na.rm = TRUE), 6, tolerance = 1e-8)
  expect_true(is.na(ramp$rate[1]))

  # A point dendrometer reads half the change of a band, on another offset:
  # the relative rate is the same.
  band <- rates(base)
  point <- rates(base / 2 + 1234)
  expect_equal(point$rate_rel, band$rate_rel, tolerance = 1e-10)
  expect_equal(point$rate, band$rate / 2, tolerance = 1e-10)

  # The swing follows the season: the same shape of change is the same
  # share of the swing in a small-swing week and a large-swing week.
  at <- function(d) which(times == as.POSIXct(paste(d, "03:00"), tz = "UTC"))
  expect_equal(band$rate[at("2024-10-11")] / band$rate[at("2024-10-04")], 4, tolerance = 1e-6)
  expect_equal(band$rate_rel[at("2024-10-11")], band$rate_rel[at("2024-10-04")],
               tolerance = 1e-6)
})

test_that("the dendrometer test uses the fastest hour, not a straight line", {
  vh <- synthetic_vh(days = 6, offset = -0.2)
  times <- as.POSIXct("2024-10-01", tz = "UTC") + seq(0, 6 * 86400 - 600, by = 600)
  hour <- as.numeric(format(times, "%H", tz = "UTC")) +
    as.numeric(format(times, "%M", tz = "UTC")) / 60
  day <- as.Date(times, tz = "UTC")
  # A daily swing of 25 units with a flat overnight plateau (about 00:40 to
  # 07:20). On 2024-10-03 the stem is still swelling fast (4 units an hour)
  # until 03:00 and flat after; on the other nights it is flat all window.
  value <- 100 + pmin(10, 15 * cos((hour - 4) / 24 * 2 * pi))
  late <- day == as.Date("2024-10-03")
  value[late] <- value[late] + ifelse(hour[late] < 3, -4 * (3 - hour[late]), 0)
  # Read in whole sensor steps of 0.25, as a real dendrometer reports.
  value <- round(value * 4) / 4
  series <- data.frame(datetime = times, series = "d1", variable = "dendrometer",
                       value = value, unit = "um")
  x <- sapflow(velocity = vh, series = series, probe = "symmetrical",
               site = list(tz = "UTC"))
  expect_equal(config_value(x, "zero_flow.criteria")$dendro, list(rate_steps_max = 1))

  run <- find_zero_flow(x, sources = "dendro", min_segment_days = 1)$zero_flow$runs[[1]]
  d <- run$daily
  late_row <- d$date == as.Date("2024-10-03")
  expect_gt(d$dendro_rate_steps[late_row], 1)
  expect_gt(d$dendro_rate_rel[late_row], 0.05)
  expect_true(d$dendro_pass[d$date == as.Date("2024-10-04")])
  expect_false(d$dendro_pass[late_row])
  # The straight line through the window averages the early swelling away.
  expect_lt(abs(d$dendro_slope_rel[late_row]), d$dendro_rate_rel[late_row])

  # A dawn-based window keeps the rates.
  y <- sapflow(velocity = vh, series = series, probe = "symmetrical",
               site = list(tz = "UTC", latitude = -32, longitude = 116))
  rows <- sapfluxr:::predawn_rows(
    sapfluxr:::add_hourly_rates(data.frame(datetime = times, value = value), "UTC", 60, 7),
    c(4, 1), "dynamic", y
  )
  expect_true(all(c("rate", "rate_rel", "date") %in% names(rows)))
})

test_that("large offsets are flagged as beyond correction", {
  vh <- synthetic_vh(days = 4, offset = -6)
  x <- sapflow(velocity = vh, probe = "symmetrical", site = list(tz = "UTC"))
  x <- find_zero_flow(x, approach = "manual", dates = as.Date("2024-10-02"))
  expect_warning(y <- correct_spacing(x, model = "segment", math = "linear"),
                 "reinstalling")
  expect_true(all(grepl("offset_beyond_correction", velocity(y)$flag_reason)))
  expect_true(all(velocity(y)$quality_flag == "WARNING"))
})

test_that("correct_spacing() needs zero flow, and the gradient model needs anchors", {
  vh <- synthetic_vh(days = 4)
  x <- sapflow(velocity = vh, probe = "symmetrical", site = list(tz = "UTC"))
  expect_error(correct_spacing(x), "find_zero_flow")
  y <- suppressMessages(find_zero_flow(x, approach = "manual", dates = as.Date("2024-10-02")))
  y$zero_flow$anchors <- y$zero_flow$anchors[0, ]
  expect_error(correct_spacing(y, model = "gradient"), "needs zero-flow anchors")
})

test_that("stable detection works with a dawn-relative predawn window", {
  x <- find_zero_flow(golden_flagged(), approach = "stable", sources = c("velocity", "vpd"),
                      predawn_mode = "dynamic", predawn_window = c(3, 0),
                      criteria = list(vpd = c(mean_max = 0.5, sd_max = 0.1)))
  run <- x$zero_flow$runs[[1]]
  expect_identical(run$parameters$mode, "dynamic")
  expect_s3_class(x$zero_flow$anchors, "tbl_df")
  expect_match(paste(write_script(x), collapse = "\n"), "predawn_mode = \"dynamic\"")
})

test_that("predawn windows run before dawn and are never empty", {
  # Both numbers count hours before dawn; the end hour is left out.
  expect_identical(resolve_predawn_hours(c(4, 1), "dynamic", dawn_hour = 6.5), 2:4)
  expect_identical(resolve_predawn_hours(c(22, 4), "static"), c(22:23, 0:3))
  # Equal ends used to wrap round to the whole day.
  expect_error(resolve_predawn_hours(c(2, 2), "static"), "empty")
  expect_error(resolve_predawn_hours(c(1, 1), "dynamic", dawn_hour = 6.5), "empty")
})

test_that("a steady stem passes whatever its water deficit", {
  vh <- synthetic_vh(days = 6, offset = -0.2)
  times <- as.POSIXct("2024-10-01", tz = "UTC") + seq(0, 6 * 86400 - 600, by = 600)
  hour <- as.numeric(format(times, "%H", tz = "UTC")) +
    as.numeric(format(times, "%M", tz = "UTC")) / 60
  day <- as.numeric(as.Date(times, tz = "UTC") - as.Date("2024-10-01"))
  # Drying soil: each day the stem shrinks by 40 steps and refills only 30,
  # then holds steady from midnight to 07:00, 10 steps lower each night.
  # Whole sensor steps (resolution 1).
  shrink <- ifelse(hour >= 7, pmin(40, (hour - 7) * 8), 0)
  refill <- ifelse(hour >= 15, pmin(30, (hour - 15) * 5), 0)
  value <- round(1000 - 10 * day - shrink + refill)
  series <- data.frame(datetime = times, series = "d1", variable = "dendrometer",
                       value = value, unit = "um")
  x <- sapflow(velocity = vh, series = series, probe = "symmetrical",
               site = list(tz = "UTC"))
  d <- find_zero_flow(x, sources = "dendro", min_segment_days = 1)$zero_flow$runs[[1]]$daily
  inside <- d$date > as.Date("2024-10-01")
  expect_true(all(d$dendro_pass[inside]))
  expect_true(all(d$dendro_rate_steps[inside] == 0))
  # The stem never returns to the previous night's level.
  night <- tapply(value[hour >= 2 & hour < 6], day[hour >= 2 & hour < 6], mean)
  expect_true(all(diff(night) < 0))
})

test_that("air temperature can be required to hold steady", {
  vh <- synthetic_vh(days = 6, offset = -0.2)
  times <- unique(vh$datetime)
  day <- as.Date(times, tz = "UTC")
  hour <- as.integer(format(times, "%H", tz = "UTC"))
  # 2024-10-04: air cools by 1 degree an hour through the night.
  temp <- ifelse(day == as.Date("2024-10-04"), 15 - hour, 12)
  weather <- data.frame(datetime = times, air_temp_c = temp, relative_humidity = 90)
  x <- sapflow(velocity = vh, weather = weather, probe = "symmetrical",
               site = list(tz = "UTC"))
  expect_equal(config_value(x, "zero_flow.criteria")$temperature, list(range_max = 2))
  run <- find_zero_flow(x, sources = "temperature", min_segment_days = 1)$zero_flow$runs[[1]]
  d <- run$daily
  expect_false(d$temperature_pass[d$date == as.Date("2024-10-04")])
  expect_true(all(d$temperature_pass[d$date != as.Date("2024-10-04")]))
  expect_gt(d$temperature_range[d$date == as.Date("2024-10-04")], 2)

  no_temp <- sapflow(velocity = vh, weather = weather[c("datetime", "relative_humidity")],
                     probe = "symmetrical", site = list(tz = "UTC"))
  expect_error(find_zero_flow(no_temp, sources = "temperature"), "air temperature")
})
