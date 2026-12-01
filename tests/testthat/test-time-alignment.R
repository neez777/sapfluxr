# Clock alignment helpers and VPD-aware weather import.

# ---- site_standard_tz / format_utc_offset -------------------------------------

test_that("site_standard_tz returns fixed zones unchanged", {
  expect_identical(site_standard_tz("Australia/Perth"), "Australia/Perth")
  expect_identical(site_standard_tz("Asia/Kolkata"), "Asia/Kolkata")
})

test_that("site_standard_tz turns daylight-saving zones into standard time", {
  expect_identical(site_standard_tz("Australia/Sydney"), "Etc/GMT-10")
  expect_identical(site_standard_tz("America/New_York"), "Etc/GMT+5")
  expect_identical(site_standard_tz("Europe/London"), "Etc/GMT")
})

test_that("half-hour daylight-saving zones warn and keep the civil zone", {
  expect_warning(z <- site_standard_tz("Australia/Adelaide"), "not a whole hour")
  expect_identical(z, "Australia/Adelaide")
})

test_that("site_standard_tz rejects unknown zones", {
  expect_error(site_standard_tz("Mars/Olympus"), "valid IANA")
})

test_that("format_utc_offset formats whole, half and quarter hours", {
  expect_identical(format_utc_offset(c(8, -3.5, 0, 5.75)),
                   c("UTC+08:00", "UTC-03:30", "UTC+00:00", "UTC+05:45"))
})

# ---- apply_clock_offset ------------------------------------------------------

test_that("a local-time logger labelled UTC is relabelled without moving its face", {
  d <- data.frame(datetime = as.POSIXct("2024-11-01 08:00:00", tz = "UTC"), v = 1)
  y <- apply_clock_offset(d, utc_offset = 8, tz = "Australia/Perth")

  expect_identical(attr(y$datetime, "tzone"), "Australia/Perth")
  expect_identical(format(y$datetime, "%H:%M"), "08:00")
  expect_equal(as.numeric(y$datetime),
               as.numeric(as.POSIXct("2024-11-01 00:00:00", tz = "UTC")))
  expect_equal(attr(y, "clock_offset"), 8)
})

test_that("a UTC logger is converted to site standard time", {
  d <- data.frame(datetime = as.POSIXct("2024-11-01 08:00:00", tz = "UTC"))
  y <- apply_clock_offset(d, utc_offset = 0, tz = "Etc/GMT-10")
  expect_identical(format(y$datetime, "%H:%M"), "18:00")
})

test_that("negative and fractional offsets work", {
  d <- data.frame(datetime = as.POSIXct("2024-11-01 12:00:00", tz = "UTC"))
  expect_equal(as.numeric(apply_clock_offset(d, -5, "UTC")$datetime),
               as.numeric(as.POSIXct("2024-11-01 17:00:00", tz = "UTC")))
  expect_equal(as.numeric(apply_clock_offset(d, 5.5, "UTC")$datetime),
               as.numeric(as.POSIXct("2024-11-01 06:30:00", tz = "UTC")))
})

test_that("an offset cannot be applied twice", {
  d <- data.frame(datetime = as.POSIXct("2024-11-01 08:00:00", tz = "UTC"))
  y <- apply_clock_offset(d, 8, "Australia/Perth")
  expect_error(apply_clock_offset(y, 8, "Australia/Perth"), "already been applied")
})

test_that("apply_clock_offset validates its inputs", {
  d <- data.frame(datetime = as.POSIXct("2024-11-01 08:00:00", tz = "UTC"))
  expect_error(apply_clock_offset(d, "8", "UTC"), "utc_offset")
  expect_error(apply_clock_offset(d, 8, "Nowhere/Land"), "IANA")
  expect_error(apply_clock_offset(d, 8, "UTC", datetime_col = "when"), "not found")
  expect_error(apply_clock_offset(list(), 8, "UTC"), "heat_pulse_data")
  expect_error(apply_clock_offset(data.frame(datetime = 1), 8, "UTC"), "POSIXct")
})

test_that("apply_clock_offset shifts raw heat pulse data and records the offset", {
  x <- sapfluxr::example_heat_pulse
  y <- apply_clock_offset(x, utc_offset = 8, tz = "Australia/Perth")

  expect_s3_class(y, "heat_pulse_data")
  expect_equal(y$metadata$clock_offset, 8)
  expect_identical(y$metadata$timezone, "Australia/Perth")
  expect_identical(format(y$diagnostics$datetime, "%Y-%m-%d %H:%M"),
                   format(x$diagnostics$datetime, "%Y-%m-%d %H:%M"))
  expect_equal(as.numeric(x$measurements$datetime) - as.numeric(y$measurements$datetime),
               rep(8 * 3600, nrow(x$measurements)))
  expect_error(apply_clock_offset(y, 8, "Australia/Perth"), "already been applied")
})

test_that("apply_clock_offset shifts logger-summary results and their source records", {
  fx <- make_sfm1_fixture()
  x <- suppressMessages(read_vh_summary(fx$path))
  y <- apply_clock_offset(x, utc_offset = 8, tz = "Australia/Perth")

  expect_s3_class(y, "vh_results")
  expect_identical(attr(y, "data_source"), "logger_summary")
  expect_identical(format(y$datetime[1], "%H:%M:%S"), format(x$datetime[1], "%H:%M:%S"))
  rec <- attr(y, "source_records")
  expect_identical(attr(rec$datetime, "tzone"), "Australia/Perth")
  expect_equal(as.numeric(attr(x, "source_records")$datetime) - as.numeric(rec$datetime),
               rep(8 * 3600, nrow(rec)))
})

# ---- trim_to_days with from / to (replaced subset_heat_pulse_data) -----------

test_that("trim_to_days from/to keeps pulses and their traces together", {
  x <- sapfluxr::example_heat_pulse
  y <- trim_to_days(x, from = "2024-11-02", to = "2024-11-03", tz = "UTC")

  expect_s3_class(y, "heat_pulse_data")
  expect_gt(nrow(y$diagnostics), 90)
  expect_lt(nrow(y$diagnostics), 100)
  expect_true(all(y$diagnostics$datetime >= as.POSIXct("2024-11-02", tz = "UTC")))
  expect_true(all(y$diagnostics$datetime < as.POSIXct("2024-11-04", tz = "UTC")))
  expect_true(all(y$measurements$pulse_id %in% y$diagnostics$pulse_id))
  expect_equal(y$metadata$n_pulses, nrow(y$diagnostics))
  expect_equal(y$metadata$trimmed_days, as.Date(c("2024-11-02", "2024-11-03")))
})

test_that("trim_to_days combines dates with an open-ended range", {
  d <- data.frame(datetime = as.POSIXct("2024-11-01", tz = "UTC") + 3600 * (0:119))
  y <- trim_to_days(d, from = "2024-11-03", tz = "UTC")
  expect_equal(unique(as.Date(y$datetime)),
               as.Date(c("2024-11-03", "2024-11-04", "2024-11-05")))
  z <- trim_to_days(d, dates = as.Date(c("2024-11-01", "2024-11-04")), to = "2024-11-02",
                    tz = "UTC")
  expect_equal(unique(as.Date(z$datetime)), as.Date("2024-11-01"))
  expect_error(trim_to_days(d), "Give `dates`")
  expect_error(trim_to_days(d, from = "soon"), "single day")
})

# ---- estimate_clock_offset ---------------------------------------------------

# Ten days of 10-minute air temperature at Perth. The cycle peaks at 14:30 on
# the logger's face clock, as it would for a logger running on Perth time.
synthetic_temperature <- function(shift_hours = 0, days = 10) {
  face <- seq(as.POSIXct("2024-11-01 00:00:00", tz = "UTC"),
              by = "10 min", length.out = days * 144)
  hour <- as.numeric(format(face, "%H")) + as.numeric(format(face, "%M")) / 60
  value <- 20 + 8 * cos(2 * pi * (hour - 14.5) / 24)
  list(datetime = face + shift_hours * 3600, value = value)
}

test_that("estimate_clock_offset recognises a logger on local standard time", {
  skip_if_not_installed("suncalc")
  s <- synthetic_temperature()
  est <- estimate_clock_offset(s$datetime, s$value, latitude = -31.95,
                               longitude = 115.85, signal = "air_temperature")
  expect_false(est$inconclusive)
  expect_equal(est$utc_offset, 8, tolerance = 1)
  expect_gt(est$score, 0.9)
  expect_equal(est$n_days, 10)
})

test_that("estimate_clock_offset follows a shifted clock exactly", {
  skip_if_not_installed("suncalc")
  base <- synthetic_temperature()
  later <- synthetic_temperature(shift_hours = 3)
  earlier <- synthetic_temperature(shift_hours = -8)
  est <- function(s) estimate_clock_offset(s$datetime, s$value, -31.95, 115.85,
                                           "air_temperature")$utc_offset

  expect_equal(est(later) - est(base), 3, tolerance = 0.25)
  # The same cycle recorded on a UTC logger: face clock 8 h behind
  expect_lt(abs(est(earlier)), 1.5)
})

test_that("estimate_clock_offset handles a shrinking dendrometer", {
  skip_if_not_installed("suncalc")
  face <- seq(as.POSIXct("2024-11-01 00:00:00", tz = "UTC"), by = "15 min",
              length.out = 10 * 96)
  hour <- as.numeric(format(face, "%H")) + as.numeric(format(face, "%M")) / 60
  # Stem diameter is smallest mid-afternoon and drifts upwards as the tree grows
  value <- 1000 + as.numeric(difftime(face, face[1], units = "days")) * 5 +
    40 * cos(2 * pi * (hour - 3) / 24)
  est <- estimate_clock_offset(face, value, -31.95, 115.85, "dendrometer")
  expect_false(est$inconclusive)
  expect_equal(est$utc_offset, 8, tolerance = 1)
})

test_that("estimate_clock_offset is inconclusive without enough usable data", {
  skip_if_not_installed("suncalc")
  s <- synthetic_temperature(days = 1)
  short <- estimate_clock_offset(s$datetime, s$value, -31.95, 115.85, "air_temperature")
  expect_true(short$inconclusive)
  expect_true(is.na(short$utc_offset))

  flat <- synthetic_temperature()
  flat$value[] <- 20
  est <- estimate_clock_offset(flat$datetime, flat$value, -31.95, 115.85, "air_temperature")
  expect_true(est$inconclusive)
})

test_that("estimate_clock_offset validates its inputs", {
  skip_if_not_installed("suncalc")
  expect_error(estimate_clock_offset(1:3, 1:3, 0, 0), "POSIXct")
  expect_error(estimate_clock_offset(Sys.time(), 1:3, 0, 0), "same length")
})

# ---- weather import with a VPD column ----------------------------------------

write_weather_csv <- function(...) {
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(..., check.names = FALSE), f, row.names = FALSE)
  f
}
wx_time <- format(seq(as.POSIXct("2024-11-01 00:00:00", tz = "UTC"), by = "1 hour",
                      length.out = 48), "%Y-%m-%d %H:%M:%S")

test_that("a VPD column in the file is imported in kPa and not mistaken for another variable", {
  f <- write_weather_csv(Date_Time = wx_time,
                         `Air Temperature_C` = seq(15, 30, length.out = 48),
                         `Relative Humidity_%` = seq(80, 30, length.out = 48),
                         `VPD_kPa` = seq(0.4, 3.1, length.out = 48))
  w <- read_weather_data(f)
  expect_equal(w$vpd_kpa, seq(0.4, 3.1, length.out = 48))
  expect_equal(w$air_temp_c, seq(15, 30, length.out = 48))
  expect_identical(attr(w, "vpd_source"), "file")
  expect_identical(attr(w, "column_mapping")$vpd, "VPD_kPa")
})

test_that("a file with only datetime and VPD imports without temperature or humidity", {
  f <- write_weather_csv(Date_Time = wx_time, `VPD (hPa)` = seq(4, 31, length.out = 48))
  w <- read_weather_data(f)
  expect_false(any(c("air_temp_c", "relative_humidity") %in% names(w)))
  expect_equal(w$vpd_kpa, seq(0.4, 3.1, length.out = 48))
})

test_that("VPD units are read from the name, from the values, or given explicitly", {
  hpa <- write_weather_csv(Date_Time = wx_time, VPD = seq(4, 31, length.out = 48))
  expect_equal(max(read_weather_data(hpa)$vpd_kpa), 3.1)

  kpa <- write_weather_csv(Date_Time = wx_time, VPD = seq(0.4, 3.1, length.out = 48))
  expect_equal(max(read_weather_data(kpa)$vpd_kpa), 3.1)

  pa <- write_weather_csv(Date_Time = wx_time, VPD = seq(400, 3100, length.out = 48))
  expect_equal(max(read_weather_data(pa, vpd_units = "Pa")$vpd_kpa), 3.1)
})

test_that("a file without VPD behaves as before and calc_vpd adds it", {
  f <- write_weather_csv(Date_Time = wx_time,
                         `Air Temperature_C` = seq(15, 30, length.out = 48),
                         `Relative Humidity_%` = seq(80, 30, length.out = 48))
  w <- read_weather_data(f)
  expect_false("vpd_kpa" %in% names(w))
  expect_identical(attr(w, "vpd_source"), "none")
  expect_true("vpd_kpa" %in% names(calc_vpd(w)))
})

test_that("a file with neither VPD nor temperature and humidity still errors", {
  f <- write_weather_csv(Date_Time = wx_time, Rain = seq(0, 5, length.out = 48))
  expect_error(read_weather_data(f), "Could not auto-detect")
})

test_that("calc_vpd(overwrite = FALSE) keeps a VPD from the file", {
  d <- data.frame(air_temp_c = c(20, 25), relative_humidity = c(50, 50), vpd_kpa = c(9, 9))
  expect_equal(calc_vpd(d, overwrite = FALSE)$vpd_kpa, c(9, 9))
  expect_lt(max(calc_vpd(d)$vpd_kpa), 3)
})

# ---- estimate_clock_offset: coarse data and long records -----------------------

test_that("coarser data (30-minute and hourly) give the same answer", {
  skip_if_not_installed("suncalc")
  s <- synthetic_temperature()
  full <- estimate_clock_offset(s$datetime, s$value, -31.95, 115.85, "air_temperature")
  half <- estimate_clock_offset(s$datetime[seq(1, length(s$value), by = 3)],
                                s$value[seq(1, length(s$value), by = 3)],
                                -31.95, 115.85, "air_temperature")
  hourly <- estimate_clock_offset(s$datetime[seq(1, length(s$value), by = 6)],
                                  s$value[seq(1, length(s$value), by = 6)],
                                  -31.95, 115.85, "air_temperature")
  expect_false(half$inconclusive)
  expect_false(hourly$inconclusive)
  expect_equal(half$utc_offset, full$utc_offset, tolerance = 0.5)
  expect_equal(hourly$utc_offset, full$utc_offset, tolerance = 0.5)
})

test_that("a long record is estimated in windows and reports their agreement", {
  skip_if_not_installed("suncalc")
  s <- synthetic_temperature(days = 70)
  est <- estimate_clock_offset(s$datetime, s$value, -31.95, 115.85, "air_temperature")
  expect_equal(est$n_windows, 5)
  expect_lt(est$spread, 1)
  expect_false(est$inconclusive)
  expect_equal(est$utc_offset, 8, tolerance = 1)
})

test_that("a clock that changes partway through is flagged inconclusive", {
  skip_if_not_installed("suncalc")
  a <- synthetic_temperature(days = 28)
  b <- synthetic_temperature(shift_hours = 6, days = 28)
  b$datetime <- b$datetime + 28 * 86400
  est <- estimate_clock_offset(c(a$datetime, b$datetime), c(a$value, b$value),
                               -31.95, 115.85, "air_temperature")
  expect_equal(est$n_windows, 4)
  expect_gt(est$spread, 1.5)
  expect_true(est$inconclusive)
})

test_that("format_utc_offset passes missing offsets through as NA", {
  expect_identical(format_utc_offset(c(8, NA)), c("UTC+08:00", NA_character_))
})

test_that("standard_utc_offset ignores daylight saving", {
  expect_equal(standard_utc_offset("Australia/Perth"), 8)
  expect_equal(standard_utc_offset("Australia/Sydney"), 10)
  expect_equal(standard_utc_offset("America/New_York"), -5)
  expect_equal(standard_utc_offset("Asia/Kolkata"), 5.5)
  expect_equal(standard_utc_offset(site_standard_tz("Australia/Sydney")), 10)
})
