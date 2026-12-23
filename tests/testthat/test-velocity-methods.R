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

  # The methods are written to the script, defaults included, with the settings
  # the step used.
  expect_match(one_line(write_script(y)),
               'calc_velocity(methods = c("HRM", "MHR"), baseline = "mean_30s", hrm_averaging',
               fixed = TRUE)
  z <- suppressWarnings(calc_velocity(y, methods = "MHR", baseline = "mean_3s"))
  expect_match(one_line(write_script(z)),
               'calc_velocity(methods = "MHR", baseline = "mean_3s", smoothing = "none")',
               fixed = TRUE)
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

  # Without `k`, the tree settings give it (from the wood sample here).
  ex <- system.file("extdata", "Sample_Tree.yaml", package = "sapfluxr")
  xw <- sapflow(velocity = vh, probe = "symmetrical", tree = ex)
  k_wood <- xw$tree$settings$derived$thermal_diffusivity_cm2_s
  expect_true(is.numeric(k_wood))
  expect_equal(calc_velocity(xw)$velocity$vh_raw_cm_hr,
               calc_velocity(xw, k = k_wood)$velocity$vh_raw_cm_hr)

  # Undoing restores the imported values.
  y <- sapfluxr:::invalidate_from(y, "calc_velocity")
  expect_equal(y$velocity$vh_raw_cm_hr, x$velocity$vh_raw_cm_hr)
  sapfluxr:::validate_sapflow(y)
})

test_that("imported velocities that keep the logger's diffusivity give a warning", {
  v <- make_velocity(n = 6)
  v$temp_ratio <- exp(v$vh_raw_cm_hr * 0.5 / (0.0025 * 3600))
  build <- function(data = v, logger_k = 0.0025, k = 0.0020, ...) {
    attr(data, "sapfluxr_device") <- list(k = logger_k, probe_spacing = 0.5)
    sapflow(velocity = data, probe = "symmetrical", site = list(tz = "UTC"),
            tree = load_tree("generic", overrides = list(thermal_diffusivity_cm2_s = k)), ...)
  }
  wound <- function(x) correct_wound(x, wound_diameter = 0.2)

  # Building the object says nothing: calc_velocity() may be next.
  expect_no_warning(x <- build())
  expect_warning(y <- wound(x), "logger's.*0.0025.*tree's \\(0.002\\).*HRM velocities are 25% higher.*calc_velocity")
  # Only the first step warns.
  expect_warning(flagged <- flag_quality(x), "logger's")
  expect_no_warning(wound(flagged))

  # Recalculated: no warning, and the difference was the percentage given.
  expect_no_warning(z <- wound(calc_velocity(x)))
  expect_equal(velocity(y)$vh_wound_cm_hr, 1.25 * velocity(z)$vh_wound_cm_hr)

  expect_warning(wound(build(k = 0.0026)), "3.8% lower")
  expect_no_warning(wound(build(k = 0.00252)))
  expect_warning(wound(build(k = 0.00252, config = list(
    thermal_diffusivity = list(logger_tolerance_percent = 0.5)))), "0.8% lower")

  bare <- v[names(v) != "temp_ratio"]
  expect_warning(wound(build(bare)), "no temperature ratios")
})

test_that("an unknown diffusivity gives no warning", {
  v <- make_velocity(n = 6)
  start <- function(logger_k, tree) {
    attr(v, "sapfluxr_device") <- list(k = logger_k, probe_spacing = 0.5)
    correct_wound(sapflow(velocity = v, probe = "symmetrical", tree = tree,
                          site = list(tz = "UTC")), wound_diameter = 0.2)
  }
  known <- load_tree("generic", overrides = list(thermal_diffusivity_cm2_s = 0.0020))
  unknown <- load_tree(list(tree = list(id = "no wood")))
  expect_identical(unknown$derived$thermal_diffusivity_source, "default")
  expect_no_warning(start(NULL, known))
  expect_no_warning(start(NA_real_, known))
  expect_no_warning(start(0.0030, unknown))
})

test_that("calc_velocity() reports its progress through progressr", {
  x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical", tree = "generic",
               site = list(tz = "UTC"))
  updates <- list()
  # progressr is off by default outside interactive sessions.
  withr::with_options(list(progressr.enable = TRUE), withCallingHandlers(
    calc_velocity(x, methods = "HRM"),
    progression = function(p) updates[[length(updates) + 1L]] <<- p
  ))
  types <- vapply(updates, function(p) p$type, "")
  steps <- updates[[1]]$steps
  expect_identical(steps, 3L)
  amounts <- vapply(updates[types == "update"], function(p) as.numeric(p$amount), 1)
  expect_equal(sum(amounts), steps)
  messages <- vapply(updates, function(p) paste(p$message, collapse = ""), "")
  expect_true(any(grepl("velocities", messages)))
  # The progressor stays open until the calculation ends.
  expect_gt(min(which(types %in% c("finish", "shutdown"))),
            max(which(types == "update")))

})

test_that("the matrix baselines match calculate_baseline()", {
  m <- example_heat_pulse$measurements
  x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical", site = list(tz = "UTC"))
  for (b in c("mean_30s", "mean_3s", "slope_intercept")) {
    v <- velocity(calc_velocity(x, methods = "HRM", baseline = b, k = 0.0025))
    for (id in unique(m$pulse_id)[c(1, 10, 50)]) {
      r <- sapfluxr:::calculate_baseline(m[m$pulse_id == id, ], pre_pulse_rows = 30,
                                        method = b, sampling_interval = 1)
      got <- v$prepulse_temp_c[v$pulse_id == id]
      expect_equal(got, c(mean(c(r$do, r$uo)), mean(c(r$di, r$ui))), tolerance = 1e-12)
    }
  }
})

test_that("changing k scales the ratio methods", {
  x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical", site = list(tz = "UTC"))
  a <- velocity(calc_velocity(x, methods = c("HRM", "MHR"), k = 0.0025))
  b <- velocity(calc_velocity(x, methods = c("HRM", "MHR"), k = 0.005))
  expect_equal(b$vh_raw_cm_hr, a$vh_raw_cm_hr * 2)
  expect_equal(b$temp_ratio, a$temp_ratio)
})

test_that("velocity_variants() gives every variant side by side", {
  x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical", site = list(tz = "UTC"))
  y <- calc_velocity(x, methods = c("HRM", "MHR"), k = 0.0025)
  vv <- velocity_variants(y)
  n_pulses <- length(unique(example_heat_pulse$measurements$pulse_id))
  counts <- table(vv$method)
  expect_equal(as.integer(counts[["HRM"]]), 12L * 2L * n_pulses)
  expect_equal(as.integer(counts[["MHR_SG"]]), 3L * 2L * n_pulses)
  expect_equal(as.integer(counts[["Tmax_Klu"]]), 2L * n_pulses)
  expect_true(all(is.na(vv$baseline[vv$method == "Tmax_Coh"])))
  expect_true(all(is.na(vv$hrm_timing[vv$method == "MHR"])))

  # Each variant is what calc_velocity() gives with those choices.
  pick <- vv[vv$method == "HRM" & vv$baseline == "slope_intercept" &
               vv$hrm_averaging == "mean_of_ratios" & vv$hrm_timing == "pulse_start", ]
  v <- velocity(calc_velocity(x, methods = "HRM", baseline = "slope_intercept",
                              hrm_averaging = "mean_of_ratios",
                              hrm_timing = "pulse_start", k = 0.0025))
  v <- v[!is.na(v$prepulse_temp_c), ]
  expect_equal(pick$vh_cm_hr, v$vh_raw_cm_hr)
  sg <- velocity(calc_velocity(x, methods = "Tmax_Klu", smoothing = "sg", k = 0.0025))
  sg <- sg[sg$method == "Tmax_Klu_SG" & !is.na(sg$prepulse_temp_c), ]
  expect_equal(vv$vh_cm_hr[vv$method == "Tmax_Klu_SG"], sg$vh_raw_cm_hr)

  # HRM scales with k.
  k2 <- velocity_variants(y, methods = "HRM", k = 0.005)
  hrm <- vv[vv$method == "HRM", ]
  expect_equal(k2$vh_cm_hr, hrm$vh_cm_hr * 2)
  expect_error(velocity_variants(y, methods = "HRMX"), "Unknown method")

  # Each variant is named, and the one calc_velocity() used is marked.
  expect_identical(length(unique(vv$variant[vv$method == "HRM"])), 12L)
  used <- unique(vv$variant[vv$in_use])
  expect_setequal(used, c("HRM (Burgess), from end of pulse (ICT), 30 s mean",
                          "MHR, 30 s mean"))
  expect_true("Tmax (Kluitenberg), smoothed" %in% vv$variant)
  expect_false(any(velocity_variants(x, methods = "MHR", k = 0.0025)$in_use))
})

test_that("plot_velocity_variants() draws the chosen variants", {
  x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical", site = list(tz = "UTC"))
  p <- plot_velocity_variants(x, methods = c("MHR", "MHR_SG"), sensor = "inner",
                              k = 0.0025)
  expect_s3_class(p, "ggplot")
  expect_identical(nlevels(p$data$variant), 6L)
  expect_true(all(p$data$sensor_position == "inner"))
  keep <- c("MHR, 30 s mean", "MHR, smoothed, 30 s mean")
  p2 <- plot_velocity_variants(x, methods = c("MHR", "MHR_SG"), variants = keep,
                               k = 0.0025)
  expect_identical(levels(p2$data$variant), keep)
  expect_error(plot_velocity_variants(x, variants = "MHR", k = 0.0025),
               "Unknown variant")
})
