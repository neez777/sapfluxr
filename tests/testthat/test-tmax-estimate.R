# estimate_from_tmax(): k or needle spacing from zero-flow peak times.

import_fixture <- function(name) test_path("fixtures", "import", name)
perth_site <- list(latitude = -31.95, longitude = 115.86, tz = "Etc/GMT-8")

# Synthetic Implexx probe a: spacing 0.8 cm, k 0.0025, 3 s pulse. The second
# night (from 20:00 on 11 January) has almost no flow.
synthetic_zero_flow <- function() {
  a <- read_velocity(import_fixture("edaphic_synthetic.dat"), select = "a", tz = "Etc/GMT-8")
  x <- sapflow(velocity = a, site = perth_site)
  find_zero_flow(x, approach = "manual",
                 dates = as.POSIXct("2026-01-12 02:00", tz = "Etc/GMT-8"))
}

test_that("k_from_tm inverts spacing_from_tm", {
  tm <- c(30, 37.5, 45)
  x <- spacing_from_tm(tm, k = 0.0025, t0 = 3)
  expect_equal(k_from_tm(tm, x, t0 = 3), rep(0.0025, 3))
  expect_true(is.na(k_from_tm(2, 0.6, 3)))
  expect_length(k_from_tm(numeric(0), 0.6, 3), 0)
})

test_that("zero-flow peak times recover the synthetic spacing and k", {
  x <- synthetic_zero_flow()

  s <- estimate_from_tmax(x, solve_for = "spacing", k = 0.0025)
  expect_s3_class(s, "tmax_estimate")
  expect_equal(s$estimate, 0.8, tolerance = 0.01)
  expect_equal(s$inputs$heat_pulse_duration, 3)
  expect_equal(s$assumed, 0.8)
  expect_setequal(s$summary$sensor_position, c("outer", "inner"))
  expect_equal(unique(s$summary$needle), "downstream")
  expect_true(all(abs(s$summary$difference_percent) < 2))
  # pulses within an hour either side of the anchor
  expect_true(all(abs(as.numeric(s$pulses$datetime) -
                        as.numeric(as.POSIXct("2026-01-12 02:00", tz = "Etc/GMT-8"))) <= 3600))

  k <- estimate_from_tmax(x, solve_for = "k")
  expect_equal(k$estimate, 0.0025, tolerance = 0.03)
  expect_equal(k$inputs$probe_spacing, 0.8)
  # no wood properties, so the comparison is the sensor's own k
  expect_equal(k$assumed, 0.0025)
})

test_that("the window comes from the settings and can be changed", {
  x <- synthetic_zero_flow()
  wide <- estimate_from_tmax(x, solve_for = "spacing", k = 0.0025, window_minutes = 120)
  narrow <- estimate_from_tmax(x, solve_for = "spacing", k = 0.0025, window_minutes = 30)
  expect_gt(nrow(wide$pulses), nrow(narrow$pulses))
  expect_equal(wide$inputs$window_minutes, 120)
})

test_that("raw 7 mm vine traces give both needles and a plausible k", {
  hp <- read_heat_pulse(import_fixture("sft_7mm_8pulses.csv"))
  x <- sapflow(pulses = hp, probe = "symmetrical", site = perth_site)
  x <- suppressWarnings(calc_velocity(x, methods = c("HRM", "Tmax_Klu"), k = 0.0045,
                                      probe_spacing = 0.7))
  x <- find_zero_flow(x, approach = "manual",
                      dates = velocity(x)$datetime[velocity(x)$pulse_id == 4][1])
  est <- estimate_from_tmax(x, solve_for = "k", probe_spacing = 0.7, window_minutes = 240)

  expect_setequal(est$summary$needle, c("downstream", "upstream"))
  expect_gt(est$estimate, 0.003)
  expect_lt(est$estimate, 0.006)
})

test_that("missing inputs are explained", {
  x <- sapflow(velocity = read_velocity(import_fixture("edaphic_synthetic.dat"), select = "a"),
               site = perth_site)
  expect_error(estimate_from_tmax(x), "find_zero_flow")

  v <- read_velocity(import_fixture("sfm1_device.csv"))
  y <- find_zero_flow(sapflow(velocity = v, site = perth_site), approach = "manual",
                      dates = v$datetime[10])
  expect_error(estimate_from_tmax(y), "no peak times")

  z <- synthetic_zero_flow()
  expect_error(estimate_from_tmax(z, solve_for = "spacing", k = -1), "positive")
})

test_that("the estimate prints and plots", {
  est <- estimate_from_tmax(synthetic_zero_flow(), solve_for = "spacing", k = 0.0025)
  expect_output(print(est), "Needle spacing from zero-flow peak times")
  p <- plot(est)
  expect_s3_class(p, "ggplot")
  expect_identical(p$labels$title, "Needle spacing at zero flow")
})
