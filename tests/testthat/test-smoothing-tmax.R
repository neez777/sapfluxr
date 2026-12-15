test_that("SG helpers behave as specified", {
  co <- sapfluxr:::sg_coefficients(7, 3)
  expect_equal(sum(co), 1)
  # A cubic is reproduced exactly by an order-3 filter.
  y <- (1:30)^3 / 1000
  expect_equal(sapfluxr:::sg_smooth(y, co), y)
  expect_identical(sapfluxr:::sg_window_points(11, 1, 3), 11L)
  expect_identical(sapfluxr:::sg_window_points(11, 1 / 3, 3), 33L)
  expect_identical(sapfluxr:::sg_window_points(1, 1, 3), 5L)
  expect_error(sapfluxr:::sg_coefficients(6, 3), "odd")
})

test_that("times to peak are found between samples", {
  # Rises that are parabolas peaking 40.3 s (downstream) and 52.6 s
  # (upstream) after the pulse, sampled each second.
  t <- seq(-30, 120)
  rise <- function(peak) ifelse(t >= 0, 20 - (t - peak)^2 / 500, 0)
  m <- data.frame(pulse_id = 1L,
                  datetime = as.POSIXct("2024-11-15 10:00:00", tz = "UTC") + t + 30,
                  do = 15 + rise(40.3), di = 15 + rise(40.3),
                  uo = 15 + rise(52.6), ui = 15 + rise(52.6))
  x <- sapflow(pulses = m, probe = "symmetrical", site = list(tz = "UTC"))
  v <- velocity(calc_velocity(x, methods = "Tmax_Coh", k = 0.0025, probe_spacing = 0.6))
  expect_equal(v$tm_down_sec, c(40.3, 40.3), tolerance = 1e-8)
  expect_equal(v$tm_up_sec, c(52.6, 52.6), tolerance = 1e-8)
  # The Tmax method itself uses the sample at the peak.
  expect_equal(v$tmax_peak_time_sec, c(40, 40))
})

test_that("Tmax formulas and the zero-flow distance invert each other", {
  k <- 0.0025
  t0 <- 2
  x <- 0.5
  # At zero flow the Kluitenberg velocity is zero at t'm, and Eq. 2 returns x.
  tm0 <- stats::uniroot(function(tm) {
    4 * (k / t0) * log(1 - t0 / tm) + x^2 / (tm * (tm - t0))
  }, c(t0 + 1e-6, 200))$root
  expect_equal(sapfluxr:::spacing_from_tm(tm0, k, t0), x, tolerance = 1e-6)
  # Just before t'm the velocity is small and positive; just after, undefined.
  near <- sapfluxr:::tmax_klu_velocity(tm0 * 0.999, k, x, t0)
  expect_true(near > 0 && near < 5)
  expect_true(is.na(sapfluxr:::tmax_klu_velocity(tm0 * 1.01, k, x, t0)))
  expect_true(is.na(sapfluxr:::tmax_coh_velocity(x^2 / (4 * k) + 1, k, x)))
})

test_that("Tmax-geometry spacing recovers the needle distances and the velocity", {
  v_true <- diurnal_velocity(days = 3, peak = 20)
  hp <- synthetic_pulses(v_true, x_down = 0.55, x_up = 0.48)
  x <- sapflow(pulses = hp, probe = "symmetrical", site = list(tz = "UTC"))
  x <- calc_velocity(x, methods = "HRM", k = 0.0025)
  x <- find_zero_flow(x, approach = "manual", dates = as.Date("2024-10-01") + 0:2)
  y <- correct_spacing(x, math = "tmax_geometry")

  d <- y$tree$spacing$distances
  expect_equal(d$x_down_cm, c(0.55, 0.55), tolerance = 0.005 / 0.55)
  expect_equal(d$x_up_cm, c(0.48, 0.48), tolerance = 0.005 / 0.48)

  v <- velocity(y)
  outer <- v[v$method == "HRM" & v$sensor_position == "outer", ]
  outer <- outer[order(outer$pulse_id), ]
  raw_error <- mean(abs(outer$vh_raw_cm_hr - v_true))
  error <- abs(outer$vh_cm_hr - v_true)
  expect_lt(max(error), 0.2)
  expect_lt(mean(error), raw_error / 5)
  expect_true(all(outer$spacing_a == outer$spacing_a[1]))
  expect_true(any(grepl('math = "tmax_geometry"', write_script(y))))
})

test_that("Tmax-geometry needs raw traces and zero-flow anchors", {
  vh <- make_velocity()
  x <- sapflow(velocity = vh, probe = "symmetrical", site = list(tz = "UTC"))
  x <- find_zero_flow(x, approach = "manual",
                      dates = as.POSIXct("2024-10-03 00:30", tz = "UTC"))
  x$tree$velocity_parameters <- list(k = 0.0025, probe_spacing = 0.5,
                                     heat_pulse_duration = 2)
  expect_error(correct_spacing(x, math = "tmax_geometry"), "raw temperature traces")
})

test_that("SG smoothing adds methods without changing the unsmoothed ones", {
  truth <- rep(c(15, 25, 35), 20)
  hp <- synthetic_pulses(truth, noise_sd = 0.01, seed = 2)
  x <- sapflow(pulses = hp, probe = "symmetrical", site = list(tz = "UTC"))
  methods <- c("HRM", "MHR", "Tmax_Klu")
  plain <- velocity(calc_velocity(x, methods = methods, k = 0.0025))
  sg <- calc_velocity(x, methods = methods, k = 0.0025, smoothing = "sg")
  v <- velocity(sg)

  expect_setequal(unique(v$method), c(methods, "MHR_SG", "Tmax_Klu_SG"))
  expect_true(all(v$smoothing[grepl("_SG$", v$method)] == "sg"))
  expect_setequal(sg$capabilities$methods, c(methods, "MHR_SG", "Tmax_Klu_SG"))

  same <- v[!grepl("_SG$", v$method), ]
  m <- match(paste(plain$pulse_id, plain$method, plain$sensor_position),
             paste(same$pulse_id, same$method, same$sensor_position))
  expect_equal(same$vh_raw_cm_hr[m], plain$vh_raw_cm_hr)

  mae <- function(method) {
    r <- v[v$method == method & v$sensor_position == "outer", ]
    r <- r[order(r$pulse_id), ]
    mean(abs(r$vh_raw_cm_hr - truth), na.rm = TRUE)
  }
  expect_lt(mae("Tmax_Klu_SG"), mae("Tmax_Klu"))
  expect_lt(mae("MHR_SG"), mae("MHR"))

  expect_error(calc_velocity(x, smoothing = "loess"), "\"none\" or \"sg\"")
  expect_true(any(grepl('smoothing = "sg"', write_script(sg))))
})

test_that("the per-needle peak times are recorded for raw traces", {
  x <- calc_velocity(golden_sapflow(), methods = "HRM")
  v <- velocity(x)
  expect_true(all(c("tm_down_sec", "tm_up_sec") %in% names(v)))
  real <- v$pulse_id > 0 & !v$flag_reason %in% "missing_pulse"
  expect_true(mean(is.finite(v$tm_down_sec[real])) > 0.99)
})
