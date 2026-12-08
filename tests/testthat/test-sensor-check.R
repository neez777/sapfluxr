# Sensor position check: depth from the probe and wood settings against the
# daily flow signal.

# Half-hourly HRM (and optionally MHR) for two sensors with a daytime cycle.
# The sample wood has 2 cm of sapwood; the symmetrical probe puts the outer
# sensor 0.75 cm and the inner sensor 2.25 cm from the cambium.
position_data <- function(days = 5, outer_amp = 12, inner_amp = 0.3,
                          sapwood = NULL, mhr = FALSE, wood = TRUE) {
  set.seed(11)
  times <- seq(as.POSIXct("2024-11-01 00:00", tz = "UTC"), by = "30 min",
               length.out = days * 48)
  hour <- as.numeric(format(times, "%H")) + as.numeric(format(times, "%M")) / 60
  shape <- pmax(0, sin(2 * pi * (hour - 6) / 24))
  n <- length(times)
  outer <- 1 + outer_amp * shape + stats::rnorm(n, sd = 0.2)
  inner <- 0.1 + inner_amp * shape + stats::rnorm(n, sd = 0.02)
  vh <- data.frame(
    datetime = rep(times, 2), pulse_id = rep(seq_len(n), 2), method = "HRM",
    sensor_position = rep(c("outer", "inner"), each = n),
    vh_raw_cm_hr = c(outer, inner)
  )
  if (mhr) {
    sec <- vh
    sec$method <- "MHR"
    sec$vh_raw_cm_hr <- c(outer / 0.9 + stats::rnorm(n, sd = 0.2),
                          0.5 + stats::rnorm(n, sd = 0.05))
    vh <- rbind(vh, sec)
  }
  x <- sapflow(
    velocity = vh, probe = "symmetrical",
    wood = if (wood) {
      system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
    },
    site = list(tz = "UTC")
  )
  if (!is.null(sapwood)) x$tree$wood$tree_measurements$sapwood_thickness <- sapwood
  x
}

row_for <- function(tab, sensor) tab[tab$sensor_position == sensor, ]

test_that("probe depths come from the probe and the bark at the probe", {
  d <- sapfluxr:::probe_sensor_depths(NULL, 0.5)
  expect_equal(unname(d[c("outer", "inner", "tip")]), c(0.75, 2.25, 3))
  d <- sapfluxr:::probe_sensor_depths(list(length = 35, outer_sensor = 22.5,
                                           inner_sensor = 7.5,
                                           spacer_thickness = 2.5), 0.5)
  expect_equal(unname(d[["inner"]]), 2)
  expect_equal(attr(d, "spacer_cm"), 0.25)
})

test_that("a heartwood sensor with a small conducted cycle is consistent", {
  x <- position_data()
  tab <- check_sensor_position(x)
  expect_s3_class(tab, "tbl_df")
  expect_identical(tab$sensor_position, c("outer", "inner"))
  expect_identical(tab$expected, c("sapwood", "heartwood"))
  expect_equal(tab$depth_cm, c(0.75, 2.25))
  inner <- row_for(tab, "inner")
  # The shape alone looks diurnal; the size does not.
  expect_gt(inner$shape_r2, 0.5)
  expect_lt(inner$relative_amplitude, 0.1)
  expect_false(inner$daily_flow)
  expect_identical(tab$quality_flag, c("OK", "OK"))
  expect_identical(tab$flag_reason, c("consistent", "consistent"))
  expect_no_warning(y <- flag_quality(x))
  expect_identical(y$checks$sensor_position$quality_flag, c("OK", "OK"))
})

test_that("clear flow beyond the sapwood is a warning", {
  x <- position_data(inner_amp = 8, sapwood = 1)
  inner <- row_for(check_sensor_position(x), "inner")
  expect_true(inner$daily_flow)
  expect_identical(inner$expected, "heartwood")
  expect_identical(inner$quality_flag, "WARNING")
  expect_identical(inner$flag_reason, "flow_beyond_sapwood")
  expect_match(inner$message, "beyond the 1.00 cm of sapwood", fixed = TRUE)
  expect_warning(flag_quality(x), "Sensor position check")
})

test_that("a mismatch close to the boundary says so", {
  x <- position_data(inner_amp = 8)
  inner <- row_for(check_sensor_position(x), "inner")
  expect_identical(inner$flag_reason, "near_sapwood_boundary")
  expect_match(inner$message, "slightly deeper than set", fixed = TRUE)

  x <- position_data(sapwood = 2.5)
  inner <- row_for(check_sensor_position(x), "inner")
  expect_identical(inner$flag_reason, "near_sapwood_boundary")
  expect_match(inner$message, "shallower than set", fixed = TRUE)
})

test_that("no flow inside the sapwood is a warning", {
  x <- position_data(sapwood = 4)
  inner <- row_for(check_sensor_position(x), "inner")
  expect_identical(inner$expected, "sapwood")
  expect_identical(inner$quality_flag, "WARNING")
  expect_identical(inner$flag_reason, "no_flow_in_sapwood")
  expect_match(inner$message, "whether the sensor has failed", fixed = TRUE)
  w <- tryCatch(flag_quality(x), warning = conditionMessage)
  expect_match(w, "inner sensor shows no clear daily cycle", fixed = TRUE)
  expect_match(w, "check_sensor_position()", fixed = TRUE)
})

test_that("short records and missing geometry are not judged", {
  tab <- check_sensor_position(position_data(days = 2))
  expect_true(all(is.na(tab$quality_flag)))
  expect_identical(unique(tab$flag_reason), "not_enough_days")
  expect_true(all(is.na(tab$daily_flow)))

  tab <- check_sensor_position(position_data(wood = FALSE))
  expect_true(all(is.na(tab$expected)))
  expect_identical(unique(tab$flag_reason), "no_geometry")
  expect_identical(tab$daily_flow, c(TRUE, FALSE))
  expect_no_warning(flag_quality(position_data(wood = FALSE)))
})

test_that("thresholds can be set by argument and are checked", {
  x <- position_data()
  tab <- check_sensor_position(x, amplitude_min = 50)
  expect_identical(row_for(tab, "outer")$flag_reason, "no_flow_in_sapwood")
  tab <- check_sensor_position(x, amplitude_rel_min = 0.01, amplitude_min = 0.1)
  expect_true(row_for(tab, "inner")$daily_flow)
  expect_error(check_sensor_position(x, min_days = -1), "min_days")
  expect_error(check_sensor_position(x, shape_r2_min = c(0.1, 0.2)), "shape_r2_min")
})

test_that("the shape statistic separates a daily cycle from noise", {
  times <- seq(as.POSIXct("2024-11-01", tz = "UTC"), by = "30 min",
               length.out = 4 * 48)
  hour <- as.numeric(format(times, "%H")) + as.numeric(format(times, "%M")) / 60
  set.seed(3)
  v <- data.frame(
    datetime = rep(times, 2), method = "HRM", quality_flag = "OK",
    sensor_position = rep(c("outer", "inner"), each = length(times)),
    vh_cm_hr = c(5 + 4 * cos(2 * pi * (hour - 13) / 24),
                 stats::rnorm(length(times), 5))
  )
  sig <- sapfluxr:::sensor_signal(v, "HRM", 3, 0.5, 1, 0.1, c(10, 16), c(2, 6))
  expect_gt(sig$shape_r2[1], 0.99)
  expect_lt(sig$shape_r2[2], 0.2)
  expect_identical(sig$daily_flow, c(TRUE, FALSE))
  expect_identical(sig$n_days, c(4L, 4L))
})

test_that("flag_quality keeps the table and can skip the check", {
  x <- flag_quality(position_data())
  expect_s3_class(x$checks$sensor_position, "tbl_df")
  x <- suppressWarnings(flag_quality(x, check_position = FALSE))
  expect_null(x$checks)
  expect_false(is.null(x))
})

test_that("calibration holds back a sensor with no daily flow", {
  x <- flag_quality(position_data(mhr = TRUE))
  expect_message(
    x <- calibrate_methods(x, threshold = 20, min_points = 20),
    "MHR (inner) was not calibrated", fixed = TRUE
  )
  fits <- x$calibration$fits
  expect_true(fits$calibrated[fits$sensor_position == "outer"])
  inner <- fits[fits$sensor_position == "inner", ]
  expect_false(inner$calibrated)
  expect_identical(inner$reason, "no_daily_flow")
  expect_true(is.na(fits$reason[fits$sensor_position == "outer"]))
  v <- velocity(x)
  inner_mhr <- v$method == "MHR" & v$sensor_position == "inner"
  expect_true(all(is.na(v$vh_cal_cm_hr[inner_mhr])))
  expect_true(all(v$flag_reason[inner_mhr] == "not_calibrated"))

  # A threshold low enough to switch every pulse: the inner sensor keeps HRM.
  x <- apply_sdma(x, threshold = 1e-6)
  v <- velocity(x)
  hrm <- v$method == "HRM"
  expect_true(all(v$sdma_source[hrm & v$sensor_position == "inner"] == "HRM"))
  expect_true(any(v$sdma_source[hrm & v$sensor_position == "outer"] == "MHR"))
})

test_that("no sensor is held back when none shows a daily cycle", {
  x <- position_data(mhr = TRUE)
  v <- x$velocity
  v$vh_cm_hr <- stats::rnorm(nrow(v), 5)
  v$quality_flag <- "OK"
  flow <- sapfluxr:::primary_daily_flow(x, v, "HRM")
  expect_true(all(is.na(unlist(flow))))
})

test_that("check_flow = FALSE calibrates every sensor", {
  x <- flag_quality(position_data(mhr = TRUE))
  # A window from zero flow, since the heartwood sensor never reaches Pe 0.3.
  y <- suppressWarnings(calibrate_methods(x, threshold = 20, min_points = 20,
                                          check_flow = FALSE,
                                          window = c(0, "threshold")))
  expect_true(all(y$calibration$fits$calibrated))
  expect_true(any(grepl("check_flow = FALSE", write_script(y), fixed = TRUE)))
  expect_error(calibrate_methods(x, check_flow = NA), "check_flow")
})
