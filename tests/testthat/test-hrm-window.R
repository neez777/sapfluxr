# HRM window timing (from the start or end of the heat pulse) and averaging
# (ratio of the mean rises, or mean of the per-sample ratios).

hrm_pulse <- function(interval = 1, pre = 30, post = 140) {
  n_pre <- round(pre / interval)
  n <- n_pre + round(post / interval)
  tp <- (seq_len(n) - 1L - n_pre) * interval
  after <- tp >= 0
  # Rises whose ratio drifts through the window, so the two averages differ.
  rise_do <- ifelse(after, 1.0 + 0.010 * tp, 0)
  rise_uo <- ifelse(after, 0.8 + 0.002 * tp + 0.05 * sin(tp / 3), 0)
  rise_di <- ifelse(after, 0.9 + 0.006 * tp, 0)
  rise_ui <- ifelse(after, 0.7 + 0.004 * tp + 0.04 * cos(tp / 4), 0)
  list(
    tp = tp,
    data = data.frame(
      pulse_id = 1L,
      datetime = as.POSIXct("2024-11-15 10:00:00", tz = "UTC") + (seq_len(n) - 1L) * interval,
      do = 20 + rise_do, uo = 20 + rise_uo, di = 21 + rise_di, ui = 21 + rise_ui
    ),
    rise = list(do = rise_do, uo = rise_uo, di = rise_di, ui = rise_ui)
  )
}

# HRM for one pulse through calc_velocity(), with heat pulse duration
# `duration` (s) and the HRM options in `...`.
hrm_velocity <- function(p, duration = 3, ...) {
  probe <- load_probe_config("symmetrical",
                             custom_params = list(heat_pulse_duration = duration))
  x <- sapflow(pulses = p$data, probe = probe, site = list(tz = "UTC"))
  v <- velocity(calc_velocity(x, methods = "HRM", k = 0.0025, probe_spacing = 0.6, ...))
  v[v$method == "HRM", ]
}

expected_hrm <- function(p, rows, averaging) {
  ratio <- function(d, u) {
    if (averaging == "ratio_of_means") mean(d[rows]) / mean(u[rows]) else mean(d[rows] / u[rows])
  }
  r <- c(outer = ratio(p$rise$do, p$rise$uo), inner = ratio(p$rise$di, p$rise$ui))
  list(ratio = r, vh = 0.0025 / 0.6 * log(r) * 3600)
}

test_that("the default HRM is the mean of the ratios, 60-100 s after the pulse ends", {
  p <- hrm_pulse()
  res <- hrm_velocity(p)
  rows <- which(p$tp >= 63 & p$tp < 103)
  expect_length(rows, 40L)
  e <- expected_hrm(p, rows, "mean_of_ratios")
  expect_equal(res$vh_raw_cm_hr, unname(e$vh), tolerance = 1e-10)
  expect_equal(res$temp_ratio, unname(e$ratio), tolerance = 1e-10)
  expect_equal(res$hrm_window_start_sec, c(63, 63))
  expect_equal(res$hrm_window_end_sec, c(102, 102))
})

test_that("each HRM option changes only what it should", {
  p <- hrm_pulse()
  start <- hrm_velocity(p, hrm_timing = "pulse_start",
                        hrm_averaging = "mean_of_ratios")
  rows <- which(p$tp >= 60 & p$tp < 100)
  e <- expected_hrm(p, rows, "mean_of_ratios")
  expect_equal(start$vh_raw_cm_hr, unname(e$vh), tolerance = 1e-10)
  expect_equal(start$hrm_window_start_sec, c(60, 60))
  expect_equal(start$hrm_window_end_sec, c(99, 99))

  # The pulse duration sets the shift.
  short <- hrm_velocity(p, duration = 2)
  expect_equal(short$hrm_window_start_sec, c(62, 62))

  # The two averages differ on these traces.
  means <- hrm_velocity(p, hrm_averaging = "ratio_of_means")
  ratios <- hrm_velocity(p, hrm_averaging = "mean_of_ratios")
  expect_gt(max(abs(means$vh_raw_cm_hr - ratios$vh_raw_cm_hr)), 0.01)
})

test_that("the HRM window is found at sampling intervals that are not exact", {
  p <- hrm_pulse(interval = 1 / 3)
  p$data$datetime <- p$data$datetime[1] + (seq_len(nrow(p$data)) - 1L) * 0.3333325
  res <- hrm_velocity(p)
  # 120 samples from 63 s, the last one about 102.67 s after the pulse starts.
  expect_equal(res$hrm_window_start_sec[1], 63, tolerance = 1e-4)
  expect_equal(res$hrm_window_end_sec[1], 102 + 2 / 3, tolerance = 1e-4)
})

test_that("calc_velocity() takes and records the HRM options", {
  x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical", wood = "eucalyptus",
               site = list(tz = "UTC"))
  expect_error(calc_velocity(x, methods = "HRM", hrm_averaging = "median"),
               "hrm_averaging")
  expect_error(calc_velocity(x, methods = "HRM", hrm_timing = "middle"), "hrm_timing")

  y <- calc_velocity(x, methods = "HRM", hrm_averaging = "mean_of_ratios",
                     hrm_timing = "pulse_start")
  expect_true(any(grepl('hrm_averaging = "mean_of_ratios"', write_script(y), fixed = TRUE)))
  expect_true(any(grepl('hrm_timing = "pulse_start"', write_script(y), fixed = TRUE)))
  v <- velocity(y)
  expect_true(all(v$hrm_window_start_sec[v$method == "HRM" & !is.na(v$vh_raw_cm_hr)] == 60))

  z <- calc_velocity(x, methods = "HRM")
  w <- velocity(z)
  expect_true(all(w$hrm_window_start_sec[w$method == "HRM" & !is.na(w$vh_raw_cm_hr)] ==
                    60 + x$tree$probe$heat_pulse_duration))
})

test_that("the ICT options reproduce Sap Flow Tool's uncorrected HRM velocities", {
  skip_on_cran()
  # A logger file and Sap Flow Tool's export of it, kept outside the package.
  bin <- Sys.getenv("SAPFLUXR_SFT_BIN", "E:/engineer/SFM0B419.BIN")
  sft_dir <- Sys.getenv("SAPFLUXR_SFT_DIR", "E:/R/project/journal_article/data")
  sft_file <- list.files(sft_dir, "SFM0B419.*UncorrectedVelocities.*\\.csv$",
                         full.names = TRUE)[1]
  skip_if_not(file.exists(bin) && isTRUE(file.exists(sft_file)),
              "local Sap Flow Tool files not available")

  sft <- utils::read.csv(sft_file, skip = 5, check.names = FALSE)
  key <- format(as.POSIXct(paste(sft$Date, sft$Time), format = "%d/%m/%Y %H:%M:%S",
                           tz = "UTC"), "%Y-%m-%d %H:%M:%S")
  probe <- load_probe_config("symmetrical", custom_params = list(heat_pulse_duration = 3))
  x <- sapflow(pulses = read_heat_pulse(bin), probe = probe, wood = "eucalyptus")
  # The window from the end of the pulse is the default; the averaging is not.
  v <- velocity(calc_velocity(x, methods = "HRM", k = 0.0025, probe_spacing = 0.6,
                              hrm_averaging = "ratio_of_means"))
  v <- v[v$method == "HRM" & v$pulse_id > 0, ]
  at <- match(format(v$datetime, "%Y-%m-%d %H:%M:%S", tz = "UTC"), key)
  expect_false(anyNA(at))
  sft_vh <- ifelse(v$sensor_position == "outer", sft[[4]][at], sft[[5]][at])
  expect_lt(max(abs(v$vh_raw_cm_hr - sft_vh)), 1e-6)
})
