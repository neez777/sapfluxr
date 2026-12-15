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
  calibrated <- unique(x$calibration$fits$method[x$calibration$fits$calibrated %in% TRUE])
  one <- plot_calibration(x, methods = calibrated[1])
  builds_cleanly(one)
  expect_identical(unique(as.character(one$data$method)), calibrated[1])
  expect_error(plot_calibration(x, methods = "Tmax_Klu_SG"), "None of `methods`")
  for (level in c("daily", "hourly", "tree", "density")) {
    builds_cleanly(plot_flux(x, level = level))
  }
})

test_that("plot_corrections() and plot_flux() keep the stages, methods and sensors asked for", {
  x <- golden_full()

  p <- plot_corrections(x, stages = c("Raw", "Spacing corrected"), sensors = "outer")
  builds_cleanly(p)
  expect_setequal(as.character(unique(p$data$stage)), c("Raw", "Spacing corrected"))
  expect_identical(unique(p$data$sensor_position), "outer")
  expect_error(plot_corrections(x, stages = "Nonsense"), "Stages available")
  expect_error(plot_corrections(x, stages = 1), "character vector")

  methods <- unique(x$flux$daily$method)
  p <- plot_flux(x, "daily", methods = methods[1])
  builds_cleanly(p)
  expect_identical(unique(p$data$method), methods[1])
  p <- plot_flux(x, "density", sensors = "inner")
  builds_cleanly(p)
  expect_identical(unique(p$data$sensor_position), "inner")
  # Whole-tree levels have no sensors, so the argument is ignored.
  expect_identical(nrow(plot_flux(x, "tree", sensors = "inner")$data),
                   nrow(plot_flux(x, "tree")$data))
  expect_error(plot_flux(x, "daily", methods = "Nonsense"), "No daily flux rows")
})

test_that("plot_data() returns the tidy data behind each plot", {
  x <- golden_full()

  v <- plot_data(x, "velocity", methods = "HRM")
  expect_identical(names(v), c("datetime", "pulse_id", "method", "sensor_position",
                               "value", "quality_flag", "flag_reason"))
  expect_identical(unique(v$method), "HRM")
  vel <- x$velocity[x$velocity$method == "HRM", ]
  expect_identical(v$flag_reason, as.character(vel$flag_reason))

  p <- plot_data(x, "pulse", pulse_id = 50L)
  expect_identical(attr(p, "pulse_id"), 50L)
  expect_setequal(unique(p$needle), c("do", "uo", "di", "ui"))
  # t = 0 is the first sample after the pre-pulse period, when the pulse starts.
  expect_equal(mean(p$rise_c[p$time_s < 0]), 0, tolerance = 1e-8)

  z <- plot_data(x, "zero_flow")
  expect_named(z, c("series", "anchors", "breaks"))

  corr <- plot_data(x, "corrections")
  expect_identical(levels(corr$stage),
                   c("Raw", "Spacing corrected", "Wound corrected", "sDMA"))

  # Gap filling stores only what it filled; its stage is the whole series.
  vh <- data.frame(datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:19 * 1800,
                   pulse_id = 1:20, method = "HRM", sensor_position = "outer",
                   vh_raw_cm_hr = c(rep(2, 10), 40, rep(2, 9)))
  g <- fill_gaps(flag_quality(sapflow(velocity = vh, site = list(tz = "UTC"))))
  expect_equal(sum(!is.na(velocity(g)$vh_filled_cm_hr)), 1)
  corr <- plot_data(g, "corrections")
  expect_identical(levels(corr$stage), c("Raw", "Gap-filled"))
  expect_equal(corr$value[corr$stage == "Gap-filled"], rep(2, 20))
  expect_equal(corr$value[corr$stage == "Raw"], vh$vh_raw_cm_hr)
  filled <- plot_data(g, "velocity", column = "vh_filled_cm_hr")
  expect_equal(filled$value, rep(2, 20))
  expect_identical(filled$flag_reason[11], "outlier;interpolated")

  cal <- plot_data(x, "calibration")
  expect_setequal(unique(cal$method), "MHR")
  expect_false(is.null(attr(cal, "fits")))

  expect_identical(plot_data(x, "flux", level = "daily"), flux(x, "daily"))
})

test_that("the pulse trace shows the windows and peaks the calculation used", {
  hp <- example_heat_pulse
  x <- sapflow(pulses = hp, probe = "symmetrical", wood = "eucalyptus",
               site = list(tz = "UTC"))
  pid <- hp$diagnostics$pulse_id[!hp$diagnostics$is_missing_pulse][40]

  # Before calc_velocity(): the pre-pulse baseline and the heat pulse, which
  # lasts the symmetrical probe's 2 s.
  p0 <- plot_data(x, "pulse", pulse_id = pid)
  expect_identical(unique(attr(p0, "windows")$window), c("Pre-pulse baseline", "Heat pulse"))
  pulse <- attr(p0, "windows")[attr(p0, "windows")$window == "Heat pulse", ]
  expect_equal(unique(pulse$start_s), 0)
  expect_equal(unique(pulse$end_s), 2)
  expect_equal(nrow(attr(p0, "markers")), 0)

  x <- calc_velocity(x, methods = c("HRM", "MHR", "Tmax_Coh"))
  p <- plot_data(x, "pulse", pulse_id = pid)
  v <- velocity(x)
  v <- v[v$pulse_id == pid, ]

  w <- attr(p, "windows")
  hrm <- w[w$window == "HRM" & w$sensor_position == "outer", ]
  expect_equal(hrm$start_s, v$hrm_window_start_sec[v$method == "HRM" & v$sensor_position == "outer"])
  expect_equal(hrm$end_s, v$hrm_window_end_sec[v$method == "HRM" & v$sensor_position == "outer"])
  base <- w[w$window == "Pre-pulse baseline", ]
  expect_equal(unique(base$start_s), -30)

  # One marker per sensor and direction: MHR and Tmax share the downstream
  # peak, and MHR also uses the upstream peak.
  m <- attr(p, "markers")
  expect_equal(nrow(m), 4)
  expect_setequal(m$label, c("Downstream peak", "Upstream peak"))
  mhr_down <- m[m$direction == "downstream" & m$sensor_position == "outer", ]
  expect_identical(mhr_down$methods, "MHR, Tmax_Coh")
  expect_identical(m$methods[m$direction == "upstream"], c("MHR", "MHR"))
  # The kernels' peak times and this axis both count from the pulse start.
  expect_equal(mhr_down$time_s,
               v$mhr_downstream_peak_sec[v$method == "MHR" & v$sensor_position == "outer"])
  mhr_up <- m[m$direction == "upstream" & m$sensor_position == "outer", ]
  expect_equal(mhr_up$time_s,
               v$mhr_upstream_peak_sec[v$method == "MHR" & v$sensor_position == "outer"])

  # The MHR downstream peak is where the downstream outer rise is largest.
  tr <- p[p$needle == "do" & p$time_s > 0, ]
  expect_equal(tr$time_s[which.max(tr$rise_c)], mhr_down$time_s)
  expect_equal(mhr_down$rise_c, max(tr$rise_c))
  # Tmax uses the same peak (on the kernels' zero-based times), and the
  # refined time to peak lies within half a sample of it.
  outer_tmax <- v$method == "Tmax_Coh" & v$sensor_position == "outer"
  expect_equal(v$tmax_peak_time_sec[outer_tmax], mhr_down$time_s)
  expect_lte(abs(v$tm_down_sec[outer_tmax] - mhr_down$time_s), 0.5)

  # The 3 s baseline: the last 3 s before the pulse average to zero rise.
  x3 <- calc_velocity(x, methods = "HRM", baseline = "mean_3s")
  p3 <- plot_data(x3, "pulse", pulse_id = pid)
  expect_identical(attr(p3, "baseline_method"), "mean_3s")
  expect_equal(unique(attr(p3, "windows")$start_s[attr(p3, "windows")$window == "Pre-pulse baseline"]), -3)
  last3 <- p3[p3$needle == "do" & p3$time_s >= -3 & p3$time_s < 0, ]
  expect_equal(mean(last3$rise_c), 0, tolerance = 1e-8)
  builds_cleanly(plot_pulse(x, pulse_id = pid))
})

test_that("with smoothing, the pulse trace also marks the smoothed peaks", {
  hp <- example_heat_pulse
  x <- sapflow(pulses = hp, probe = "symmetrical", wood = "eucalyptus",
               site = list(tz = "UTC"))
  pid <- hp$diagnostics$pulse_id[!hp$diagnostics$is_missing_pulse][40]
  x <- calc_velocity(x, methods = c("HRM", "MHR", "Tmax_Coh"), smoothing = "sg")
  p <- plot_data(x, "pulse", pulse_id = pid)
  m <- attr(p, "markers")
  v <- velocity(x)
  v <- v[v$pulse_id == pid, ]

  # The raw peaks are as without smoothing; the SG peaks are added, one per
  # sensor and direction.
  expect_equal(sum(m$smoothing == "none"), 4)
  sg <- m[m$smoothing == "sg", ]
  expect_equal(nrow(sg), 4)
  expect_setequal(sg$label, c("Downstream peak (SG)", "Upstream peak (SG)"))
  down <- sg[sg$direction == "downstream" & sg$sensor_position == "outer", ]
  up <- sg[sg$direction == "upstream" & sg$sensor_position == "outer", ]
  expect_identical(down$methods, "MHR_SG, Tmax_Coh_SG")
  expect_identical(up$methods, "MHR_SG")

  # Their times are the between-sample peaks the _SG methods used, on the
  # plot's axis (one sample later than the kernels' zero-based times).
  coh_sg <- v$method == "Tmax_Coh_SG" & v$sensor_position == "outer"
  expect_equal(down$time_s, v$tm_down_sec[coh_sg])
  expect_equal(up$time_s, v$tm_up_sec[v$method == "MHR_SG" & v$sensor_position == "outer"])

  # The rise at the peak is the top of the smoothed trace: no lower than its
  # highest sample and only a little above it.
  sgp <- x$tree$velocity_parameters$sg
  coefs <- sg_coefficients(sg_window_points(sgp$window_s, 1, sgp$order), sgp$order)
  sm <- smooth_after_pulse(p$rise_c[p$needle == "do"], 30L, coefs)
  expect_gte(down$rise_c, max(sm) - 1e-12)
  expect_lt(down$rise_c - max(sm), 0.01)

  builds_cleanly(plot_pulse(x, pulse_id = pid))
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

test_that("pulse_temperatures() averages each pulse's readings per thermistor", {
  d <- pulse_temperatures(example_heat_pulse)
  m <- example_heat_pulse$measurements
  ids <- sort(unique(m$pulse_id))
  expect_identical(nrow(d), 4L * length(ids))
  expect_identical(levels(d$thermistor),
                   c("Downstream outer", "Downstream inner", "Upstream outer", "Upstream inner"))
  one <- m[m$pulse_id == ids[3], ]
  got <- d[d$pulse_id == ids[3], ]
  expect_equal(got$temperature_c, unname(colMeans(one[, c("do", "di", "uo", "ui")], na.rm = TRUE)))
  expect_equal(got$datetime[1], one$datetime[1])

  x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical")
  expect_equal(pulse_temperatures(x), d)
  p <- plot_pulse_temperatures(example_heat_pulse)
  expect_s3_class(p, "ggplot")
  expect_identical(p$labels$title, "Thermistor temperatures")
  expect_error(pulse_temperatures(data.frame(x = 1)), "raw heat pulse data")
})
