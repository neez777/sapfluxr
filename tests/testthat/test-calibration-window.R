# The calibration window, set in Peclet numbers.

# Ten days of half-hourly pulses on one sensor. HRM follows a daily cycle; MHR
# reads the same velocity but cannot go below a floor at low flow. Real MHR has
# no floor: it rises slowly at low flow and more steeply after, which steepens a
# fit from zero flow in the same way.
window_example <- function(floor = 2) {
  n <- 480L
  times <- as.POSIXct("2024-11-01 00:00", tz = "UTC") + (seq_len(n) - 1L) * 1800
  hour <- as.numeric(format(times, "%H")) + as.numeric(format(times, "%M")) / 60
  hrm <- pmax(0, 14 * sin(pi * (hour - 6) / 12))
  # A little reading noise, so the fits are not exact.
  noise <- 0.02 * sin(seq_len(n) * 2.3)
  mhr <- pmax(floor, hrm) + noise
  vh <- data.frame(
    datetime = rep(times, 2L), pulse_id = rep(seq_len(n), 2L),
    method = rep(c("HRM", "MHR"), each = n), sensor_position = "outer",
    vh_raw_cm_hr = c(hrm, mhr)
  )
  x <- sapflow(velocity = vh, probe = "symmetrical", tree = "generic",
               site = list(tz = "UTC"))
  correct_wound(x, wound_diameter = 0.2)
}

hrm_rows <- function(x) {
  v <- velocity(x)
  v[v$method == "HRM", , drop = FALSE]
}

test_that("the MHR default fits only from Pe 0.3 up to the breakpoint", {
  x <- window_example()
  y <- calibrate_methods(x, breakpoint = 1000, min_points = 20)
  fit <- y$calibration$fits

  expect_identical(fit$window_lower_pe, 0.3)
  expect_true(is.na(fit$window_upper_pe))
  h <- hrm_rows(x)
  in_window <- h$peclet >= 0.3
  expect_identical(fit$n_points, sum(in_window))
  expect_equal(fit$window_lower_cm_hr, min(h$vh_cm_hr[in_window]))
  expect_equal(fit$window_upper_cm_hr, max(h$vh_cm_hr[in_window]))

  # Above the MHR floor the two methods agree, so the fit is the wound factor
  # alone and the calibrated MHR meets HRM where sDMA switches.
  b <- unique(h$wound_b[!is.na(h$wound_b)])
  expect_equal(fit$slope, b, tolerance = 0.01)
  expect_lt(abs(fit$intercept), 0.05)
})

test_that("starting the window at zero lets the MHR floor steepen the fit", {
  x <- window_example()
  from_zero <- calibrate_methods(x, breakpoint = 1000, min_points = 20,
                                 window = c(0, "breakpoint"))
  from_03 <- calibrate_methods(x, breakpoint = 1000, min_points = 20)
  expect_gt(from_zero$calibration$fits$slope, from_03$calibration$fits$slope)

  v0 <- velocity(from_zero)
  v3 <- velocity(from_03)
  peak <- which.max(v0$vh_raw_cm_hr * (v0$method == "MHR"))
  hrm_peak <- max(hrm_rows(x)$vh_cm_hr)
  expect_gt(v0$vh_cal_cm_hr[peak] - hrm_peak, 0.5)
  expect_lt(abs(v3$vh_cal_cm_hr[peak] - hrm_peak), 0.1)
})

test_that("an upper Peclet number replaces the breakpoint", {
  x <- window_example()
  y <- expect_silent(
    calibrate_methods(x, breakpoint = 0.5, window = c(0.2, 0.8), min_points = 20)
  )
  fit <- y$calibration$fits
  h <- hrm_rows(x)
  expect_identical(fit$n_points, sum(h$peclet >= 0.2 & h$peclet <= 0.8))
  expect_identical(fit$window_upper_pe, 0.8)
  expect_lte(fit$window_upper_cm_hr, max(h$vh_cm_hr[h$peclet <= 0.8]))
})

test_that("a window for the sensor beats one for the method", {
  x <- window_example()
  y <- calibrate_methods(
    x, breakpoint = 1000, min_points = 20,
    window = list(MHR = c(0.1, "breakpoint"), outer_MHR = c(0.5, "breakpoint"))
  )
  expect_identical(y$calibration$fits$window_lower_pe, 0.5)
  expect_true(any(grepl("window = list(", write_script(y), fixed = TRUE)))
})

test_that("too narrow a window leaves the method uncalibrated with a reason", {
  x <- window_example()
  expect_error(
    suppressWarnings(calibrate_methods(x, breakpoint = 1000, window = c(1.5, 2))),
    "too few readings in the calibration window"
  )
})

test_that("window arguments are checked", {
  x <- window_example()
  expect_error(calibrate_methods(x, window = c(0.5, 0.2)), "above its lower end")
  expect_error(calibrate_methods(x, window = c(-1, "breakpoint")), "0 or more")
  expect_error(calibrate_methods(x, window = c(0.1, 0.2, 0.3)), "two values")
  expect_error(calibrate_methods(x, window = list(MHR = 0.3)), "two values")
  expect_error(calibrate_methods(x, window = list(c(0.1, 1), MHR = c(0.1, 1))),
               "non-empty names")
})

test_that("each method takes its configured window, _SG variants their base's", {
  config <- list(default = list(0, "breakpoint"), MHR = list(0.3, "breakpoint"),
                 Tmax_Coh = list(0.7, 1))
  expect_identical(pair_window(NULL, config, "outer", "MHR"),
                   list(lower = 0.3, upper = NA_real_))
  expect_identical(pair_window(NULL, config, "inner", "Tmax_Coh_SG"),
                   list(lower = 0.7, upper = 1))
  expect_identical(pair_window(NULL, config, "outer", "Other"),
                   list(lower = 0, upper = NA_real_))
  expect_identical(pair_window(c(0.2, 0.9), config, "outer", "MHR"),
                   list(lower = 0.2, upper = 0.9))

  defaults <- config_value(config_defaults(), "calibration.window")
  expect_identical(pair_window(NULL, defaults, "outer", "Tmax_Klu"),
                   list(lower = 0.7, upper = 1))
  expect_identical(pair_window(NULL, defaults, "outer", "MHR"),
                   list(lower = 0.3, upper = NA_real_))
})

test_that("without wound correction the window uses Pe from the current HRM", {
  x <- window_example()
  x$velocity$peclet <- NULL
  y <- calibrate_methods(x, breakpoint = 1000, min_points = 20)
  expect_true(y$calibration$fits$calibrated)
  # Calibration works out Pe for itself and does not store it.
  expect_false("peclet" %in% names(velocity(y)))
})
