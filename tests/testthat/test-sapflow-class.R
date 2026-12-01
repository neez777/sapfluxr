test_that("sapflow() builds a valid object from velocities", {
  x <- make_sapflow()

  expect_s3_class(x, "sapflow")
  expect_identical(names(x), sapfluxr:::sapflow_slots())
  expect_identical(x$capabilities$input_type, "velocity")
  expect_identical(x$capabilities$methods, "HRM")
  expect_equal(x$velocity$vh_cm_hr, x$velocity$vh_raw_cm_hr)
  expect_true(all(x$velocity$quality_flag == "OK"))
  expect_true(all(x$velocity$flag_reason == ""))
  expect_type(x$velocity$pulse_id, "integer")
  expect_false(is.null(x$integrity$vh_raw_signature))
  expect_identical(steps(x)$step, "sapflow")
})

test_that("sapflow() needs exactly one of pulses or velocity", {
  expect_error(sapflow(), "exactly one")
  expect_error(sapflow(pulses = data.frame(), velocity = make_velocity()),
               "exactly one")
})

test_that("sapflow() accepts raw temperature traces", {
  traces <- data.frame(
    datetime = as.POSIXct("2024-10-03", tz = "UTC") + 0:3,
    pulse_id = 1L, do = 11.4, di = 12.0, uo = 11.5, ui = 12.0
  )
  x <- sapflow(pulses = traces)
  expect_identical(x$capabilities$input_type, "raw")
  expect_null(x$velocity)
  expect_s3_class(x$pulses$measurements, "tbl_df")

  expect_error(sapflow(pulses = traces[c("datetime", "do")]), "missing column")
})

test_that("site time zone is applied without shifting the instants", {
  vh <- make_velocity(tz = "UTC")
  x <- sapflow(velocity = vh, site = list(latitude = -32, longitude = 116,
                                          tz = "Australia/Perth"))
  expect_identical(attr(x$velocity$datetime, "tzone"), "Australia/Perth")
  expect_equal(as.numeric(x$velocity$datetime), as.numeric(vh$datetime))

  expect_error(sapflow(velocity = vh, site = list(tz = "Not/AZone")),
               "Unknown time zone")
})

test_that("weather gains VPD when temperature and humidity are present", {
  wx <- data.frame(datetime = as.POSIXct("2024-10-03", tz = "UTC") + 0:1 * 600,
                   air_temp_c = c(15, 20), relative_humidity = c(60, 80))
  x <- sapflow(velocity = make_velocity(), weather = wx)
  expect_true("vpd_kpa" %in% names(x$weather))
})

test_that("vh_cm_hr follows the last non-missing correction", {
  v <- data.frame(vh_raw_cm_hr = c(1, 1, 1, NA),
                  vh_spacing_cm_hr = c(2, NA, 2, NA),
                  vh_cal_cm_hr = c(NA, NA, 3, NA))
  out <- sapfluxr:::refresh_vh_current(v)
  expect_equal(out$vh_cm_hr, c(2, 1, 3, NA))
})

test_that("the validator lists problems with the velocity table", {
  x <- make_sapflow()

  bad <- x
  bad$velocity$foo <- 1
  expect_error(sapfluxr:::validate_sapflow(bad), "unknown column")

  bad <- x
  bad$velocity$vh_cm_hr[1] <- 99
  expect_error(sapfluxr:::validate_sapflow(bad), "latest correction")

  bad <- x
  bad$velocity$vh_raw_cm_hr[1] <- 99
  bad$velocity$vh_cm_hr[1] <- 99
  expect_error(sapfluxr:::validate_sapflow(bad), "has been modified")

  bad <- x
  bad$velocity$quality_flag[1] <- "BAD"
  expect_error(sapfluxr:::validate_sapflow(bad), "quality_flag")

  vh <- make_velocity()
  expect_error(sapflow(velocity = rbind(vh, vh[1, ])), "duplicated")

  vh <- make_velocity(methods = "HRMXa")
  expect_error(sapflow(velocity = vh), "not supported")

  vh <- make_velocity()
  vh$sensor_position[1] <- "middle"
  expect_error(sapflow(velocity = vh), "outer' or 'inner")
})

test_that("flags keep the worst level and each reason once", {
  x <- make_sapflow()
  keys <- x$velocity[1:2, c("pulse_id", "method", "sensor_position")]

  x <- sapfluxr:::add_flags(x, keys, "WARNING", "interpolated", "fill_gaps")
  x <- sapfluxr:::add_flags(x, keys[1, ], "ERROR", "calc_failed", "calc_velocity")
  x <- sapfluxr:::add_flags(x, keys[1, ], "WARNING", "interpolated", "fill_gaps")

  expect_identical(x$velocity$quality_flag[1:3], c("ERROR", "WARNING", "OK"))
  expect_identical(x$velocity$flag_reason[1:3],
                   c("interpolated;calc_failed", "interpolated", ""))
  expect_error(sapfluxr:::add_flags(x, keys, "OK", "fine", "x"), "must be one of")
})

test_that("flags already in imported velocities are kept", {
  vh <- make_velocity()
  vh$quality_flag <- "OK"
  vh$flag_reason <- ""
  vh$quality_flag[2] <- "SUSPECT"
  vh$flag_reason[2] <- "device_clamped"
  x <- sapflow(velocity = vh)
  expect_identical(x$velocity$quality_flag[2], "SUSPECT")
  expect_identical(x$velocity$flag_reason[2], "device_clamped")
  expect_identical(unique(x$flags$step), "sapflow")
})

test_that("accessors explain what is missing", {
  x <- make_sapflow()
  expect_s3_class(velocity(x), "tbl_df")
  expect_error(flux(x), "integrate_flux")
  expect_error(flux(x, "daily"), "aggregate_flux")
  expect_error(velocity(list()), "sapflow object")

  traces <- data.frame(datetime = as.POSIXct("2024-10-03", tz = "UTC"),
                       pulse_id = 1L, do = 1, di = 1, uo = 1, ui = 1)
  expect_error(velocity(sapflow(pulses = traces)), "calc_velocity")
})

test_that("printing summarises the object", {
  x <- make_sapflow()
  expect_output(print(x), "<sapflow> tree test")
  expect_output(print(x), "Flags:   OK 8")
  expect_output(print(x), "pre-processed velocities")
  s <- summary(x)
  expect_s3_class(s, "summary_sapflow")
  expect_identical(s$n_pulses, 4L)
})
