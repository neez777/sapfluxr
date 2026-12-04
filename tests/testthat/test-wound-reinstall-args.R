wound_test_object <- function() {
  vh <- data.frame(
    datetime = as.POSIXct("2024-10-01 00:00", tz = "UTC") + 0:95 * 3600,
    pulse_id = 1:96, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = 5
  )
  sapflow(velocity = vh, probe = "symmetrical", wood = "eucalyptus",
          site = list(tz = "UTC"))
}

test_that("reinstallations can be given to correct_wound()", {
  x <- wound_test_object()
  base <- correct_wound(x)
  # Eucalyptus: 2.0 mm drill bit plus 0.3 mm each side, no growth.
  expect_equal(unique(velocity(base)$wound_diameter_cm), 0.26)

  # The wound measured at removal sets the growth from the start of the
  # record; after the reinstallation it starts again at 2.6 mm.
  y <- correct_wound(x, reinstall_dates = "2024-10-03 12:00", reinstall_diameters = 3)
  v <- velocity(y)
  at <- function(v, t) v$wound_diameter_cm[v$datetime == as.POSIXct(t, tz = "UTC")]
  expect_equal(at(v, "2024-10-01 00:00"), 0.26)
  expect_equal(at(v, "2024-10-02 06:00"), 0.26 + 0.04 * 30 / 60)
  expect_equal(at(v, "2024-10-03 12:00"), 0.26)
  expect_equal(at(v, "2024-10-04 23:00"), 0.26)
  args <- y$history[[length(y$history)]]$args
  expect_identical(args$reinstall_dates, "2024-10-03 12:00")
  expect_identical(args$reinstall_diameters, 3)

  # Dates given out of order are sorted with their diameters.
  z <- velocity(correct_wound(x, reinstall_dates = c("2024-10-04 00:00", "2024-10-02 00:00"),
                              reinstall_diameters = c(3, 2.8)))
  expect_equal(at(z, "2024-10-01 12:00"), 0.27)
  expect_equal(at(z, "2024-10-03 00:00"), 0.28)
  expect_equal(at(z, "2024-10-04 06:00"), 0.26)
})

test_that("an empty reinstall list removes the wood's reinstallations", {
  x <- wound_test_object()
  x$tree$wood$wound_correction$reinstall_dates <- "2024-10-03 12:00"
  x$tree$wood$wound_correction$reinstall_measured_diameters <- 3
  kept <- velocity(correct_wound(x))
  expect_gt(max(kept$wound_diameter_cm), 0.29)
  removed <- velocity(correct_wound(x, reinstall_dates = character(0)))
  expect_equal(unique(removed$wound_diameter_cm), 0.26)
})

test_that("reinstall arguments are checked", {
  x <- wound_test_object()
  expect_error(correct_wound(x, wound_diameter = 0.2, reinstall_dates = "2024-10-02 00:00"),
               "fixed")
  expect_error(correct_wound(x, reinstall_diameters = 3), "reinstall_dates")
  expect_error(correct_wound(x, reinstall_dates = "2024-10-02 00:00",
                             reinstall_diameters = c(3, 4)), "one per reinstall date")
  expect_error(correct_wound(x, reinstall_dates = "2024-10-02 00:00",
                             reinstall_diameters = -1), "positive")
  expect_error(correct_wound(x, reinstall_dates = "not a date"), "could not be read")
})

test_that("plot_data() gives the wound diameter over time", {
  x <- wound_test_object()
  d <- plot_data(x, "wound")
  expect_named(d, c("datetime", "wound_diameter_cm"))
  expect_equal(nrow(d), 96)
  expect_length(attr(d, "reinstall_dates"), 0)

  d <- plot_data(x, "wound", reinstall_dates = "2024-10-03 12:00",
                 reinstall_diameters = 3)
  expect_equal(attr(d, "reinstall_dates"), as.POSIXct("2024-10-03 12:00", tz = "UTC"))
  expect_gt(max(d$wound_diameter_cm), 0.29)

  d <- plot_data(x, "wound", wound_diameter = 0.2)
  expect_equal(unique(d$wound_diameter_cm), 0.2)
  expect_length(attr(d, "reinstall_dates"), 0)
})
