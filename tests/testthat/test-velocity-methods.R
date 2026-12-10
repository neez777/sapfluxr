all_methods <- c("HRM", "MHR", "Tmax_Coh", "Tmax_Klu")

test_that("calc_velocity() reproduces legacy velocities for every baseline", {
  base <- golden_sapflow()
  stages <- c(mean_30s = "hpv", mean_3s = "hpv_baseline_mean_3s",
              slope_intercept = "hpv_baseline_slope_intercept")

  for (baseline in names(stages)) {
    legacy <- golden_stage(stages[[baseline]])
    x <- suppressWarnings(calc_velocity(base, methods = all_methods, baseline = baseline))
    v <- velocity(x)

    expect_identical(nrow(v), nrow(legacy))
    m <- match_legacy_rows(v, legacy)
    expect_false(anyNA(m$index))
    expect_equal(m$new$vh_raw_cm_hr, m$legacy$Vh_cm_hr_raw, tolerance = 1e-10)
    for (col in c("temp_ratio", "prepulse_temp_c", "mhr_upstream_peak_sec",
                  "mhr_downstream_peak_sec", "tmax_peak_time_sec")) {
      expect_equal(m$new[[col]], m$legacy[[col]], tolerance = 1e-10, label = col)
    }
    # Same samples; the legacy axis labelled them one second later.
    for (col in c("hrm_window_start_sec", "hrm_window_end_sec")) {
      expect_equal(m$new[[col]] + 1, m$legacy[[col]], tolerance = 1e-10, label = col)
    }
    expect_true(all(v$baseline_method == baseline))
  }
})

test_that("missing pulses get rows, ids and flags", {
  legacy <- golden_stage("hpv")
  x <- calc_velocity(golden_sapflow(), methods = all_methods)
  v <- velocity(x)

  # A pulse recovered from a time gap: legacy left pulse_id NA.
  gap_times <- sort(unique(legacy$datetime[is.na(legacy$pulse_id)]))
  expect_equal(sort(unique(as.numeric(v$datetime[v$pulse_id < 0]))),
               as.numeric(gap_times))
  expect_true(all(v$quality_flag[v$pulse_id < 0] == "ERROR"))
  expect_true(all(v$flag_reason[v$pulse_id < 0] == "missing_pulse"))

  # A pulse the logger recorded as missing (legacy flagged it CALC_FAILED).
  logged <- x$pulses$diagnostics$pulse_id[x$pulses$diagnostics$is_missing_pulse]
  expect_true(all(v$flag_reason[v$pulse_id %in% logged] == "missing_pulse"))
  expect_false(is.null(x$tree$pulse_gaps))
})

test_that("legacy flags map onto the four quality levels", {
  legacy <- golden_stage("hpv")
  v <- velocity(calc_velocity(golden_sapflow(), methods = all_methods))
  m <- match_legacy_rows(v, legacy)

  expect_true(all(m$new$quality_flag[m$legacy$quality_flag == "OK"] == "OK"))
  failed <- m$legacy$quality_flag == "CALC_FAILED"
  expect_true(all(m$new$quality_flag[failed] == "ERROR"))
  expect_true(all(m$new$flag_reason[failed] %in% c("calc_failed", "missing_pulse")))
  # Tmax cannot solve these pulses: peak times exceed x^2 / 4k.
  expect_true(all(v$flag_reason[v$method %in% c("Tmax_Coh", "Tmax_Klu") &
                                  v$pulse_id > 0] %in% c("calc_failed", "missing_pulse")))
})

test_that("calc_velocity() records itself and can be rerun", {
  x <- calc_velocity(golden_sapflow(), methods = "HRM")
  expect_identical(steps(x)$step, c("sapflow", "calc_velocity"))
  expect_identical(x$capabilities$methods, "HRM")
  expect_equal(x$tree$velocity_parameters$probe_spacing, 0.5)

  # replacing its own result alone is not worth a warning
  expect_no_warning(y <- calc_velocity(x, methods = c("HRM", "MHR")))
  expect_identical(steps(y)$step, c("sapflow", "calc_velocity"))
  expect_identical(sort(unique(y$velocity$method)), c("HRM", "MHR"))

  # The default methods are left out of the script; others are written.
  expect_true("  calc_velocity()" %in% write_script(y))
  z <- suppressWarnings(calc_velocity(y, methods = "MHR", baseline = "mean_3s"))
  expect_true('  calc_velocity(methods = "MHR", baseline = "mean_3s")' %in% write_script(z))
})

test_that("calc_velocity() checks its inputs", {
  x <- golden_sapflow()
  expect_error(calc_velocity(x, methods = "HRMXa"), "unsupported")
  expect_error(calc_velocity(x, baseline = "mean_10s"), "baseline")

  no_wood <- sapflow(pulses = golden_stage("trim_heat_pulse"), probe = "symmetrical")
  expect_error(calc_velocity(no_wood), "Thermal diffusivity")
  expect_s3_class(calc_velocity(no_wood, methods = "HRM", k = 0.0025), "sapflow")
})

test_that("imported velocities are recalculated from their ratio with a new k", {
  legacy_in <- golden_stage("sfm1_select")
  legacy_out <- golden_stage("sfm1_recalc_k")

  vh <- legacy_in[c("datetime", "pulse_id", "method", "sensor_position",
                    "Vh_cm_hr_raw", "temp_ratio")]
  names(vh)[names(vh) == "Vh_cm_hr_raw"] <- "vh_raw_cm_hr"
  x <- sapflow(velocity = vh, probe = "symmetrical")
  y <- calc_velocity(x, k = 0.0027)

  m <- match_legacy_rows(velocity(y), legacy_out)
  expect_equal(m$new$vh_raw_cm_hr, m$legacy$Vh_cm_hr_raw, tolerance = 1e-10)
  expect_equal(y$integrity$imported_vh_raw, x$velocity$vh_raw_cm_hr)

  expect_error(calc_velocity(x), "Give `k`")

  # Without `k`, the wood properties give it (the measured value here).
  ex <- system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
  xw <- sapflow(velocity = vh, probe = "symmetrical", wood = ex)
  k_wood <- xw$tree$wood$derived_properties$thermal_diffusivity_actual_cm2_s
  expect_true(is.numeric(k_wood))
  expect_equal(calc_velocity(xw)$velocity$vh_raw_cm_hr,
               calc_velocity(xw, k = k_wood)$velocity$vh_raw_cm_hr)

  # Undoing restores the imported values.
  y <- sapfluxr:::invalidate_from(y, "calc_velocity")
  expect_equal(y$velocity$vh_raw_cm_hr, x$velocity$vh_raw_cm_hr)
  sapfluxr:::validate_sapflow(y)
})

test_that("calc_velocity() reports its progress through progressr", {
  x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical", wood = "eucalyptus",
               site = list(tz = "UTC"))
  updates <- list()
  # progressr is off by default outside interactive sessions.
  withr::with_options(list(progressr.enable = TRUE), withCallingHandlers(
    calc_velocity(x, methods = "HRM"),
    progression = function(p) updates[[length(updates) + 1L]] <<- p
  ))
  types <- vapply(updates, function(p) p$type, "")
  steps <- updates[[1]]$steps
  expect_identical(steps, 2L * length(unique(example_heat_pulse$measurements$pulse_id)))
  amounts <- vapply(updates[types == "update"], function(p) as.numeric(p$amount), 1)
  expect_equal(sum(amounts), steps)
  # Throttled: fewer updates than pulses (about 100 per pass).
  expect_lt(length(amounts), steps / 2)
  messages <- vapply(updates, function(p) paste(p$message, collapse = ""), "")
  expect_true(any(grepl("velocities", messages)))
  # The progressor stays open until the calculation ends (it shuts down
  # with the function that created it).
  expect_gt(min(which(types == "shutdown")), max(which(types == "update")))

})
