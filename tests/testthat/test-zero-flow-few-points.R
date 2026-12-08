# Stable nights with too few readings in the predawn window.

# Ten days of hourly readings: flat and near zero at night.
hourly_example <- function() {
  times <- as.POSIXct("2024-07-15 00:00", tz = "UTC") + (0:239) * 3600
  hour <- as.numeric(format(times, "%H", tz = "UTC"))
  vh <- data.frame(
    datetime = times, pulse_id = seq_along(times), method = "HRM",
    sensor_position = "outer",
    vh_raw_cm_hr = 0.5 + 8 * pmax(0, sin(pi * (hour - 7) / 11))
  )
  sapflow(velocity = vh, site = list(tz = "UTC"))
}

test_that("nights with too few readings are kept, not judged, and explained", {
  x <- hourly_example()
  # Clock hours 2 and 3: two hourly readings a night, fewer than the default 4.
  expect_warning(
    y <- find_zero_flow(x, approach = "stable", sources = "velocity",
                        predawn_mode = "static", predawn_window = c(2, 4),
                        min_n_points = 4),
    "fewer than 4 readings in the predawn window \\(at most 2; readings every 60 min\\)"
  )
  d <- y$zero_flow$runs[[1]]$daily
  expect_identical(nrow(d), 10L)
  expect_true(all(d$velocity_n_points == 2L))
  expect_false(any(d$velocity_enough_points))
  expect_false(any(d$velocity_judged))
  expect_false(any(d$velocity_pass))
  expect_false(any(d$pass_all))
  expect_length(y$zero_flow$breaks, 0L)
})

test_that("lowering min_n_points judges the same nights", {
  x <- hourly_example()
  y <- expect_silent(
    find_zero_flow(x, approach = "stable", sources = "velocity",
                   predawn_mode = "static", predawn_window = c(2, 4),
                   min_n_points = 2, min_segment_days = 1)
  )
  d <- y$zero_flow$runs[[1]]$daily
  expect_true(all(d$velocity_enough_points & d$velocity_judged & d$velocity_pass))
  expect_length(y$zero_flow$breaks, 10L)
})

test_that("a failure with enough readings keeps the plain message", {
  x <- hourly_example()
  expect_warning(
    find_zero_flow(x, approach = "stable", sources = "velocity",
                   predawn_mode = "static", predawn_window = c(0, 6),
                   criteria = list(velocity = list(mean_max = 0.1))),
    "^No days passed every zero-flow criterion\\. Relax the criteria"
  )
})
