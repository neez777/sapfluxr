# Access to the golden fixtures recorded from legacy-0.9.3
# (data-raw/golden/capture_legacy_fixtures.R). Rebuilt stages must reproduce
# them.

golden_example <- local({
  cache <- NULL
  function() {
    path <- testthat::test_path("fixtures", "golden", "legacy_example.rds")
    testthat::skip_if_not(file.exists(path), "golden example fixture not available")
    if (is.null(cache)) cache <<- readRDS(path)
    cache
  }
})

golden_stage <- function(name) {
  stage <- golden_example()$stages[[name]]
  testthat::skip_if(is.null(stage), paste("golden stage", name, "not recorded"))
  stage$output
}

# The wood and probe objects the fixtures were recorded with.
golden_wood <- function() {
  # The real tree the fixtures were recorded with; the shipped example tree is
  # invented, so this copy stays with the (build-ignored) golden fixtures.
  path <- testthat::test_path("fixtures", "golden", "legacy_wood_config.yml")
  testthat::skip_if_not(file.exists(path), "golden wood configuration not available")
  suppressMessages(suppressWarnings(
    calculate_wood_properties(load_wood_properties(path))
  ))
}

# Legacy HRM: the mean of the per-sample ratios over 60-100 s on a time axis
# that put 0 s on the last pre-pulse sample. On today's axis (0 s when the
# pulse starts) at 1 Hz that is 59-99 s from the start of the pulse.
golden_hrm_config <- list(hrm = list(start_seconds = 59, end_seconds = 99,
                                     timing = "pulse_start",
                                     averaging = "mean_of_ratios"))

golden_sapflow <- function(weather = FALSE) {
  sapflow(pulses = golden_stage("trim_heat_pulse"), probe = "symmetrical",
          wood = golden_wood(), tree_id = "example",
          weather = if (weather) golden_stage("vpd"),
          site = list(latitude = -31.95077, longitude = 115.85103,
                      tz = "Australia/Perth"),
          config = golden_hrm_config)
}

# The legacy chain up to quality flags: four methods, then flag_quality().
golden_flagged <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      x <- suppressWarnings(calc_velocity(
        golden_sapflow(weather = TRUE),
        methods = c("HRM", "MHR", "Tmax_Coh", "Tmax_Klu")
      ))
      cache <<- flag_quality(x)
    }
    cache
  }
})

# The same with legacy's rapid-change flags. flag_quality() no longer flags the
# reading after a spike, which legacy did, so later stages have a few more
# readings to work with. Tests of those stages against legacy start from
# legacy's flags, so they test only their own step.
golden_legacy_flagged <- function() {
  x <- golden_flagged()
  m <- match_legacy_rows(x$velocity, golden_stage("qc_flags"))
  extra <- m$index[m$legacy$quality_flag == "DATA_OUTLIER" & m$new$quality_flag == "OK"]
  rapid <- which(x$velocity$flag_reason == "rapid_change")[1]
  for (col in c("quality_flag", "flag_reason")) {
    x$velocity[[col]][extra] <- x$velocity[[col]][rapid]
  }
  x
}

# The example run through every step, to daily totals.
golden_full <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      base <- golden_flagged()
      first_day <- as.Date(min(base$velocity$datetime), tz = "Australia/Perth")
      x <- find_zero_flow(base, approach = "manual", dates = first_day)
      x <- correct_wound(correct_spacing(x, model = "segment", math = "burgess"))
      bp <- golden_stage("calibration_segmented")$breakpoint
      x <- apply_sdma(calibrate_methods(x, secondary = "MHR", threshold = bp,
                                        window = legacy_window))
      x <- suppressWarnings(integrate_flux(calc_flux_density(x)))
      cache <<- aggregate_flux(x)
    }
    cache
  }
})

# Legacy calibrated each method on every reading from zero flow up to the
# threshold; the parity tests use that window.
legacy_window <- c(0, "threshold")

# Legacy rows matched to new rows by pulse, method and sensor.
match_legacy_rows <- function(new, legacy) {
  real <- !is.na(legacy$pulse_id)
  legacy <- legacy[real, , drop = FALSE]
  index <- match(paste(legacy$pulse_id, legacy$method, legacy$sensor_position),
                 paste(new$pulse_id, new$method, new$sensor_position))
  list(legacy = legacy, new = new[index, , drop = FALSE], index = index)
}
