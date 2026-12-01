builds_cleanly <- function(p) {
  expect_s3_class(p, "ggplot")
  expect_no_warning(ggplot2::ggplot_build(p))
  # House style: theme_classic() as the base, a concise title.
  expect_equal(p$theme$panel.grid.major, ggplot2::theme_classic()$panel.grid.major)
  expect_true(nchar(p$labels$title) <= 30)
  expect_false(is.null(p$labels$subtitle))
}

test_that("every pipeline plot builds on the example run", {
  x <- golden_full()
  builds_cleanly(plot_velocity(x))
  builds_cleanly(plot(x, methods = "HRM", sensors = "outer"))
  builds_cleanly(plot_velocity(x, column = "vh_raw_cm_hr", show_flags = FALSE))
  builds_cleanly(plot_pulse(x))
  builds_cleanly(plot_pulse(x, pulse_id = 50L))
  builds_cleanly(plot_zero_flow(x))
  builds_cleanly(plot_corrections(x))
  builds_cleanly(plot_calibration(x))
  for (level in c("daily", "hourly", "tree", "density")) {
    builds_cleanly(plot_flux(x, level = level))
  }
})

test_that("plot_data() returns the tidy data behind each plot", {
  x <- golden_full()

  v <- plot_data(x, "velocity", methods = "HRM")
  expect_identical(names(v), c("datetime", "pulse_id", "method", "sensor_position",
                               "value", "quality_flag"))
  expect_identical(unique(v$method), "HRM")

  p <- plot_data(x, "pulse", pulse_id = 50L)
  expect_identical(attr(p, "pulse_id"), 50L)
  expect_setequal(unique(p$needle), c("do", "uo", "di", "ui"))
  expect_equal(mean(p$rise_c[p$time_s < 0]), 0, tolerance = 1e-8)

  z <- plot_data(x, "zero_flow")
  expect_named(z, c("series", "anchors", "breaks"))

  corr <- plot_data(x, "corrections")
  expect_identical(levels(corr$stage),
                   c("Raw", "Spacing corrected", "Wound corrected", "sDMA"))

  cal <- plot_data(x, "calibration")
  expect_setequal(unique(cal$method), "MHR")
  expect_false(is.null(attr(cal, "fits")))

  expect_identical(plot_data(x, "flux", level = "daily"), flux(x, "daily"))
})

test_that("plots explain what is missing", {
  vh <- make_velocity()
  x <- sapflow(velocity = vh, site = list(tz = "UTC"))
  expect_error(plot_pulse(x), "imported velocities")
  expect_error(plot_zero_flow(x), "find_zero_flow")
  expect_error(plot_calibration(x), "calibrate_methods")
  expect_error(plot_flux(x), "aggregate_flux")
  expect_error(plot_velocity(x, column = "nope"), "not in the velocity table")
  builds_cleanly(plot_velocity(x))
})
