# Tests for the logger-summary importer (read_vh_summary and friends).
# Fixtures are synthetic (see helper-sfm1-fixture.R); no contributor data.

fx <- make_sfm1_fixture()

vh_ratio <- function(r, k = 0.0025, x = 0.5) round((k / x) * log(r) * 3600, 3)

t0 <- as.POSIXct("2023-07-17 13:00:01", tz = "UTC")

pick <- function(x, datetime, sensor) {
  if (is.character(datetime)) datetime <- as.POSIXct(datetime, tz = "UTC")
  x[x$datetime == datetime & x$sensor_position == sensor, ]
}

flag_counts <- function(x, dep, sensor) {
  d <- x[x$deployment_id == dep & x$sensor_position == sensor, ]
  as.list(table(factor(d$quality_flag,
    levels = c("OK", "CALC_FAILED", "CALC_EXTREME", "DATA_ILLOGICAL", "DATA_SUSPECT"))))
}

write_lines_latin1 <- function(lines) {
  f <- tempfile(fileext = ".CSV")
  writeBin(charToRaw(paste0(paste(lines, collapse = "\r\n"), "\r\n")), f)
  f
}

data_line <- function(lines) grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4},", lines)

# ---- format detection --------------------------------------------------------

test_that("detect_vh_summary_format identifies SFM1 summary exports", {
  expect_identical(detect_vh_summary_format(fx$path), "ict_sfm1_summary")
})

test_that("detect_vh_summary_format returns NA for other files", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("Date,Time,Pulse_ID,DO,DI,UO,UI", "01/01/2024,00:00:00,1,20,20,20,20"), f)
  expect_true(is.na(detect_vh_summary_format(f)))
})

test_that("read_heat_pulse_data redirects SFM1 summary exports to read_vh_summary", {
  expect_error(read_heat_pulse_data(fx$path), "read_vh_summary")
})

test_that("read_vh_summary errors clearly on an unrecognised file", {
  f <- tempfile(fileext = ".csv")
  writeLines(c("a,b", "1,2"), f)
  expect_error(read_vh_summary(f), "Unable to detect")
})

# ---- structure and contract --------------------------------------------------

test_that("read_vh_summary returns the vh_results contract", {
  x <- suppressMessages(read_vh_summary(fx$path))

  expect_s3_class(x, "vh_results")
  expect_s3_class(x, "data.frame")
  expect_identical(names(x), c(
    "datetime", "pulse_id", "method", "sensor_position",
    "Vh_cm_hr_raw", "Vh_cm_hr", "Vs_cm_hr", "temp_ratio", "prepulse_temp_c",
    "hrm_window_start_sec", "hrm_window_end_sec",
    "mhr_upstream_peak_sec", "mhr_downstream_peak_sec", "tmax_peak_time_sec",
    "quality_flag", "deployment_id"))

  expect_equal(nrow(x), 2 * sum(fx$n_pulses))
  expect_true(all(x$method == "HRM"))
  expect_setequal(unique(x$sensor_position), c("outer", "inner"))
  expect_s3_class(x$datetime, "POSIXct")
  expect_true(all(is.na(x$hrm_window_start_sec)))

  # outer and inner share a pulse_id and timestamp
  expect_equal(length(unique(x$pulse_id)), sum(fx$n_pulses))
  one <- x[x$pulse_id == x$pulse_id[1], ]
  expect_equal(nrow(one), 2)
  expect_equal(length(unique(one$datetime)), 1)

  expect_identical(attr(x, "data_source"), "logger_summary")
  expect_identical(attr(x, "source_format"), "ict_sfm1_summary")
  expect_identical(attr(x, "current_vh_column"), "Vh_cm_hr_raw")
  expect_identical(attr(x, "corrections_applied"), character(0))
  expect_identical(attr(x, "baseline_method"), "logger")
  expect_equal(attr(x, "diffusivity"), 0.0025)
  expect_equal(attr(x, "probe_spacing"), 0.5)
})

test_that("rows are ordered by time, then outer before inner", {
  x <- suppressMessages(read_vh_summary(fx$path))
  expect_false(is.unsorted(x$datetime))
  first <- x[x$pulse_id == x$pulse_id[1], ]
  expect_identical(first$sensor_position, c("outer", "inner"))
})

# ---- header metadata ---------------------------------------------------------

test_that("per-section header metadata is parsed", {
  x <- suppressMessages(read_vh_summary(fx$path))
  meta <- attr(x, "source_metadata")

  expect_length(meta, 2)
  expect_identical(meta[[1]]$serial_number, "SFM1TEST1")
  expect_identical(meta[[1]]$instrument_name, "SFM.99")
  expect_identical(meta[[1]]$comment, "TESTSP.190101")
  expect_identical(meta[[2]]$comment, "TESTSP.190102")
  expect_equal(meta[[1]]$thermal_diffusivity, 0.0025)
  expect_equal(meta[[1]]$wounding_coefficient, 1.7283)
  expect_equal(meta[[1]]$vs_factor, 0.64)
  expect_equal(meta[[1]]$pulse_energy_j, 20)
  expect_equal(meta[[1]]$sapwood_area_1_cm2, 10)
  expect_equal(meta[[1]]$asymmetry_multiplier, c(outer = 1, inner = 1))
  expect_equal(meta[[1]]$asymmetry_offset, c(outer = 0, inner = 0))
})

test_that("non-default baseline asymmetry settings raise a warning", {
  f <- make_sfm1_fixture(asym_mult = c(1.02, 1))$path
  expect_warning(read_vh_summary(f, verbose = FALSE), "asymmetry")
  x <- suppressWarnings(read_vh_summary(f, verbose = FALSE))
  expect_false(summarise_deployments(x)$asymmetry_default[1])
})

# ---- values: logger Uncorrected, never Corrected ------------------------------

test_that("Vh comes from the Uncorrected columns", {
  x <- suppressMessages(read_vh_summary(fx$path))
  o <- pick(x, t0, "outer")
  i <- pick(x, t0, "inner")

  expect_equal(o$Vh_cm_hr_raw, vh_ratio(1.10))
  expect_equal(i$Vh_cm_hr_raw, vh_ratio(1.05))
  expect_false(isTRUE(all.equal(o$Vh_cm_hr_raw, round(vh_ratio(1.10) * 1.1122, 3))))
  expect_equal(o$Vh_cm_hr, o$Vh_cm_hr_raw)
  expect_equal(o$Vs_cm_hr, o$Vh_cm_hr_raw)
  expect_equal(o$temp_ratio, 1.10)
})

test_that("pre-pulse temperature is the Max minus Rise baseline", {
  x <- suppressMessages(read_vh_summary(fx$path))
  expect_equal(pick(x, t0, "outer")$prepulse_temp_c, 25)
  expect_equal(pick(x, t0, "inner")$prepulse_temp_c, 25.5)
})

test_that("a failed thermistor is excluded from the pre-pulse temperature", {
  x <- suppressMessages(read_vh_summary(fx$path))
  # idx 9: inner downstream thermistor reads 100 C; only the upstream one is used
  i <- pick(x, t0 + 9 * 3600, "inner")
  expect_equal(i$prepulse_temp_c, 25.5)
})

# ---- invalid values: NA plus a flag -------------------------------------------

test_that("flags and NA-ing follow the documented precedence", {
  x <- suppressMessages(read_vh_summary(fx$path))
  dep_a <- unique(x$deployment_id)[1]

  oc <- flag_counts(x, dep_a, "outer")
  expect_equal(oc$CALC_FAILED, 2)      # low-power skip + negative ratio
  expect_equal(oc$CALC_EXTREME, 1)     # -22.220 clamp
  expect_equal(oc$DATA_ILLOGICAL, 1)   # clamp coinciding with a failed thermistor
  expect_equal(oc$DATA_SUSPECT, 1)     # off-schedule manual pulse
  expect_equal(oc$OK, 68)

  ic <- flag_counts(x, dep_a, "inner")
  expect_equal(ic$CALC_FAILED, 2)      # temp rise insufficient + low-power skip
  expect_equal(ic$DATA_ILLOGICAL, 1)   # inner thermistor at 100 C
  expect_equal(ic$CALC_EXTREME, 0)
  expect_equal(ic$DATA_SUSPECT, 1)
  expect_equal(ic$OK, 69)
})

test_that("invalid rows carry NA velocity and ratio so they cannot be reused", {
  x <- suppressMessages(read_vh_summary(fx$path))
  bad <- x$quality_flag %in% c("CALC_FAILED", "CALC_EXTREME", "DATA_ILLOGICAL")
  expect_true(any(bad))
  expect_true(all(is.na(x$Vh_cm_hr_raw[bad])))
  expect_true(all(is.na(x$Vh_cm_hr[bad])))
  expect_true(all(is.na(x$Vs_cm_hr[bad])))
  expect_true(all(is.na(x$temp_ratio[bad])))

  good <- x$quality_flag %in% c("OK", "DATA_SUSPECT")
  expect_false(any(is.na(x$Vh_cm_hr_raw[good])))
})

test_that("diagnostics apply to the sensor named in the message", {
  x <- suppressMessages(read_vh_summary(fx$path))
  # idx 14: temp rise insufficient on the inner sensor only, so outer stays valid
  expect_identical(pick(x, t0 + 14 * 3600, "outer")$quality_flag, "OK")
  expect_identical(pick(x, t0 + 14 * 3600, "inner")$quality_flag, "CALC_FAILED")
  # idx 19: low power skip, so both sensors fail
  expect_identical(pick(x, t0 + 19 * 3600, "outer")$quality_flag, "CALC_FAILED")
  expect_identical(pick(x, t0 + 19 * 3600, "inner")$quality_flag, "CALC_FAILED")
})

test_that("the USB placeholder in power fields does not break parsing", {
  expect_no_error(x <- suppressMessages(read_vh_summary(fx$path)))
  rec <- attr(x, "source_records")
  expect_true(any(is.na(rec$external_v)))
})

test_that("original logger values are kept in source_records", {
  x <- suppressMessages(read_vh_summary(fx$path))
  rec <- attr(x, "source_records")
  expect_equal(rec$uncorrected_out_cm_hr[rec$datetime == t0 + 29 * 3600], -22.22)
  expect_equal(nrow(rec), sum(fx$n_pulses))
  expect_true(all(c("datetime", "pulse_id", "deployment_id", "diagnostic_message",
                    "off_schedule") %in% names(rec)))
})

# ---- deployments -------------------------------------------------------------

test_that("deployments are split on gaps and labelled by serial and start date", {
  x <- suppressMessages(read_vh_summary(fx$path))
  ids <- unique(x$deployment_id)
  expect_identical(ids, c("SFM1TEST1_20230717", "SFM1TEST1_20231127", "SFM1TEST1_20240312"))
  counts <- table(x$deployment_id[x$sensor_position == "outer"])
  expect_equal(as.vector(counts[ids]), as.vector(fx$n_pulses))
})

test_that("the gap threshold and extra_breaks control the split", {
  one <- suppressMessages(read_vh_summary(fx$path, gap_hours = 24 * 365))
  expect_length(unique(one$deployment_id), 1)

  more <- suppressMessages(read_vh_summary(fx$path, extra_breaks = "2023-07-19"))
  expect_length(unique(more$deployment_id), 4)
})

test_that("the off-schedule manual pulse is detected", {
  x <- suppressMessages(read_vh_summary(fx$path))
  rec <- attr(x, "source_records")
  expect_equal(sum(rec$off_schedule), 1)
  expect_equal(format(rec$datetime[rec$off_schedule], "%H:%M:%S"), "09:43:47")
})

test_that("summarise_deployments reports counts and usable sensors", {
  x <- suppressMessages(read_vh_summary(fx$path))
  s <- summarise_deployments(x)

  expect_equal(nrow(s), 3)
  expect_identical(s$deployment_id, unique(x$deployment_id))
  expect_equal(s$n_pulses, as.vector(fx$n_pulses))
  expect_identical(s$serial_number, rep("SFM1TEST1", 3))
  expect_equal(s$logger_k, rep(0.0025, 3))
  expect_equal(s$n_off_schedule, c(1, 0, 0))
  expect_equal(s$n_clamped, c(1, 0, 0))
  expect_equal(s$n_sensor_fault, c(2, 0, 0))
  expect_equal(s$n_logger_failed, c(4, 72, 0))
  expect_identical(s$status, c("ok", "outer only", "ok"))
  expect_equal(s$pct_valid_outer[3], 100)
  expect_equal(s$pct_valid_inner[2], 0)
})

test_that("select_deployment keeps class and attributes", {
  x <- suppressMessages(read_vh_summary(fx$path))
  b <- select_deployment(x, "SFM1TEST1_20231127")

  expect_s3_class(b, "vh_results")
  expect_equal(nrow(b), 2 * 72)
  expect_true(all(b$deployment_id == "SFM1TEST1_20231127"))
  expect_identical(attr(b, "data_source"), "logger_summary")
  expect_identical(attr(b, "current_vh_column"), "Vh_cm_hr_raw")
  expect_equal(nrow(attr(b, "source_records")), 72)
  expect_identical(summarise_deployments(b)$deployment_id, "SFM1TEST1_20231127")
  expect_error(select_deployment(x, "nope"), "not found")
})

# ---- timestamps and time zone -------------------------------------------------

test_that("timezone relabels clock times without shifting them", {
  x <- suppressMessages(read_vh_summary(fx$path, timezone = "Australia/Perth"))
  expect_identical(attr(x$datetime, "tzone"), "Australia/Perth")
  expect_identical(format(x$datetime[1], "%Y-%m-%d %H:%M:%S"), "2023-07-17 13:00:01")

  y <- select_deployment(suppressMessages(read_vh_summary(fx$path)),
                         "SFM1TEST1_20231127", timezone = "Australia/Sydney")
  expect_identical(attr(y$datetime, "tzone"), "Australia/Sydney")
  expect_identical(format(y$datetime[1], "%H:%M:%S"), "17:00:00")
})

test_that("unpadded day and month values parse", {
  lines <- readLines(fx$path, warn = FALSE, encoding = "latin1")
  d <- data_line(lines)
  lines[d] <- sub("^0", "", sub("/0", "/", lines[d]))
  f <- write_lines_latin1(lines)

  a <- suppressMessages(read_vh_summary(fx$path))
  b <- suppressMessages(read_vh_summary(f))
  expect_equal(b$datetime, a$datetime)
})

test_that("month-first dates are detected and can be forced", {
  lines <- readLines(fx$path, warn = FALSE, encoding = "latin1")
  d <- data_line(lines)
  lines[d] <- vapply(strsplit(lines[d], "/", fixed = TRUE), function(p) {
    paste(c(p[2], p[1], p[-(1:2)]), collapse = "/")
  }, character(1))
  f <- write_lines_latin1(lines)

  a <- suppressMessages(read_vh_summary(fx$path))
  b <- suppressMessages(read_vh_summary(f))
  c2 <- suppressMessages(read_vh_summary(f, date_format = "mdy"))
  expect_equal(b$datetime, a$datetime)
  expect_equal(c2$datetime, a$datetime)
})

# ---- repeated downloads ------------------------------------------------------

test_that("an exact repeated download does not duplicate pulses", {
  lines <- readLines(fx$path, warn = FALSE, encoding = "latin1")
  f <- write_lines_latin1(c(lines, lines))

  expect_no_warning(x <- suppressMessages(read_vh_summary(f)))
  expect_equal(nrow(x), 2 * sum(fx$n_pulses))
})

# ---- diffusivity ------------------------------------------------------------

test_that("a user-supplied diffusivity recalculates Vh from the logger ratio", {
  x <- suppressMessages(read_vh_summary(fx$path, diffusivity = 0.0030))
  expect_equal(attr(x, "diffusivity"), 0.0030)

  o <- pick(x, t0, "outer")
  expect_equal(o$Vh_cm_hr_raw, (0.0030 / 0.5) * log(1.10) * 3600)
  expect_equal(o$Vs_cm_hr, o$Vh_cm_hr_raw)

  # rows made invalid by the logger stay NA (clamps are not resurrected)
  expect_true(all(is.na(x$Vh_cm_hr_raw[x$quality_flag == "CALC_EXTREME"])))
})

test_that("a non-standard probe spacing recalculates Vh", {
  x <- suppressMessages(read_vh_summary(fx$path, probe_spacing = 0.6))
  expect_equal(attr(x, "probe_spacing"), 0.6)
  o <- pick(x, t0, "outer")
  expect_equal(o$Vh_cm_hr_raw, (0.0025 / 0.6) * log(1.10) * 3600)
})

test_that("differing logger diffusivity between sections is tracked per deployment", {
  f <- make_sfm1_fixture(k2 = 0.0030)$path
  x <- suppressWarnings(suppressMessages(read_vh_summary(f)))
  s <- summarise_deployments(x)
  expect_equal(s$logger_k, c(0.0025, 0.0025, 0.0030))

  cc <- select_deployment(x, s$deployment_id[3])
  expect_equal(attr(cc, "diffusivity"), 0.0030)
  o <- cc[cc$sensor_position == "outer", ][1, ]
  expect_equal(o$Vh_cm_hr_raw, vh_ratio(1.10, k = 0.0030))
})

# ---- end to end --------------------------------------------------------------

test_that("an imported deployment runs through the downstream pipeline", {
  x <- suppressMessages(read_vh_summary(fx$path))
  d <- select_deployment(x, "SFM1TEST1_20240312")

  d <- suppressMessages(suppressWarnings(flag_vh_quality(d)))
  expect_s3_class(d, "vh_results")

  w <- suppressMessages(suppressWarnings(
    apply_wound_correction(d, wound_diameter = 0.17,
                           confirm_parameters = FALSE, verbose = FALSE)))
  ok <- !is.na(d$Vh_cm_hr_raw) & d$Vh_cm_hr_raw > 0
  expect_true(all(w$Vs_cm_hr[ok] > w$Vh_cm_hr_raw[ok]))
})

test_that("summarise_deployments copes with rows added by quality control", {
  x <- suppressMessages(read_vh_summary(fx$path))
  d <- select_deployment(x, "SFM1TEST1_20240312")
  # flag_vh_quality() inserts placeholder rows (NA deployment_id) for gaps
  d <- d[!(d$pulse_id %in% unique(d$pulse_id)[10:15]), ]
  q <- suppressMessages(suppressWarnings(flag_vh_quality(d, verbose = FALSE)))
  expect_true(any(is.na(q$deployment_id)))
  s <- summarise_deployments(q)
  expect_equal(nrow(s), 1)
  expect_equal(s$n_pulses, 48 - 6)
})
