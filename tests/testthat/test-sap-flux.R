golden_through_sdma <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      base <- golden_flagged()
      first_day <- as.Date(min(base$velocity$datetime), tz = "Australia/Perth")
      x <- find_zero_flow(base, approach = "manual", dates = first_day)
      x <- correct_wound(correct_spacing(x, model = "segment", math = "burgess"))
      bp <- golden_stage("calibration_segmented")$breakpoint
      # Legacy calibrated the heartwood inner sensor too.
      x <- calibrate_methods(x, secondary = "MHR", threshold = bp, check_flow = FALSE)
      cache <<- apply_sdma(x)
    }
    cache
  }
})

legacy_rows <- function(d, methods) {
  d[d$method %in% methods & !is.na(d$pulse_id), , drop = FALSE]
}

test_that("flux density reproduces legacy for HRM and calibrated MHR", {
  x <- calc_flux_density(golden_through_sdma())
  d <- flux(x, "density")
  legacy <- legacy_rows(golden_stage("flux_density"), c("HRM", "MHR"))
  m <- match_legacy_rows(d[d$pulse_id > 0, ], legacy)

  # On the example no pulse reaches Pe 1, so sDMA leaves HRM as wound-corrected,
  # which is what legacy's HRM rows hold.
  expect_false(anyNA(m$index))
  expect_equal(m$new$jv_cm3_cm2_hr, m$legacy$Jv_cm3_cm2_hr, tolerance = 1e-10)
  expect_equal(x$flux$conversion$z, golden_wood()$derived_properties$sap_flux_conversion_factor)
})

test_that("flux density can follow temperature", {
  x <- golden_through_sdma()
  static <- flux(calc_flux_density(x, temperature = "static", temperature_c = 20), "density")
  dynamic <- flux(calc_flux_density(x, temperature = "dynamic"), "density")
  z20 <- sap_flux_conversion_factor_at_temp(x$tree$wood, 20)
  expect_equal(static$jv_cm3_cm2_hr, static$vh_cm_hr * z20)
  z_row <- sap_flux_conversion_factor_at_temp(x$tree$wood, velocity(x)$prepulse_temp_c)
  expect_equal(dynamic$jv_cm3_cm2_hr, dynamic$vh_cm_hr * z_row)
  expect_error(calc_flux_density(x, temperature = "static"), "temperature_c")
})

test_that("integration reproduces legacy whole-tree flow", {
  x <- integrate_flux(calc_flux_density(golden_through_sdma()))
  q <- flux(x, "tree")
  legacy <- legacy_rows(golden_stage("sap_flux"), c("HRM", "MHR"))
  key_new <- paste(q$pulse_id, q$method)
  i <- match(paste(legacy$pulse_id, legacy$method), key_new)
  expect_false(anyNA(i))
  expect_equal(q$q_total_cm3_hr[i], legacy$Q_total_cm3_hr, tolerance = 1e-10)
  expect_equal(q$q_outer_cm3_hr[i], legacy$Q_outer_cm3_hr, tolerance = 1e-10)
  expect_equal(q$q_unmeasured_cm3_hr[i], legacy$Q_unmeasured_cm3_hr, tolerance = 1e-10)
  expect_equal(q$q_total_l_hr[i], legacy$Q_total_L_hr, tolerance = 1e-10)
  expect_false("q_total_l_day" %in% names(q))
  # Tmax failed on every pulse, so it is left out rather than shown as zero flow.
  expect_identical(sort(unique(q$method)), c("HRM", "MHR"))
  tmax <- integrate_flux(calc_flux_density(golden_through_sdma()), methods = "Tmax_Klu") |>
    expect_warning("treated as zero flow")

  areas <- golden_stage("sapwood_areas")
  expect_equal(x$flux$areas$total_sapwood_area_cm2, areas$total_sapwood_area_cm2)
  expect_identical(attr(q$datetime, "tzone"), "Australia/Perth")
})

test_that("daily totals reproduce legacy", {
  x <- aggregate_flux(integrate_flux(calc_flux_density(golden_through_sdma())))
  daily <- flux(x, "daily")
  legacy <- golden_stage("daily_flux")
  legacy <- legacy[legacy$method %in% c("HRM", "MHR"), ]
  i <- match(paste(legacy$date, legacy$method), paste(daily$date, daily$method))
  expect_false(anyNA(i))
  expect_equal(daily$q_total_l[i], legacy$Q_total_L_day, tolerance = 1e-10)
  expect_equal(daily$q_outer_l[i], legacy$Q_outer_L_day, tolerance = 1e-10)
  expect_equal(daily$n_measurements[i], legacy$n_measurements)
  expect_equal(daily$completeness[i], legacy$data_completeness)

  hourly <- flux(x, "hourly")
  expect_equal(sum(hourly$q_total_l[hourly$method == "HRM"]),
               sum(daily$q_total_l[daily$method == "HRM"]), tolerance = 1e-8)
})

test_that("aggregation options and reruns behave", {
  x <- integrate_flux(calc_flux_density(golden_through_sdma()))
  d_only <- aggregate_flux(x, periods = "daily", min_completeness = 0.99)
  expect_null(d_only$flux$hourly)
  daily <- flux(d_only, "daily")
  expect_true(all(is.na(daily$q_total_l[daily$completeness < 0.99])))
  expect_error(flux(d_only, "hourly"), "aggregate_flux")

  # Rerunning integration clears the totals but keeps the flux density.
  expect_warning(y <- integrate_flux(d_only, method = "constant_velocity"),
                 "removed the results of: aggregate_flux.", fixed = TRUE)
  expect_null(y$flux$daily)
  expect_false(is.null(y$flux$density))
  expect_true(any(grepl('integrate_flux\\(method = "constant_velocity"\\)', write_script(y))))

  outer_only <- integrate_flux(calc_flux_density(golden_through_sdma()), sensors = "outer")
  expect_true(all(flux(outer_only, "tree")$q_inner_cm3_hr == 0))
  expect_error(integrate_flux(calc_flux_density(golden_through_sdma()),
                              geometry = list(dbh = NULL, sapwood_thickness = "a")),
               "Missing required tree geometry")
})

test_that("the whole pipeline runs end to end and its script reproduces it", {
  x <- aggregate_flux(integrate_flux(calc_flux_density(golden_through_sdma())))
  expect_identical(
    steps(x)$step,
    c("sapflow", "calc_velocity", "flag_quality", "find_zero_flow", "correct_spacing",
      "correct_wound", "calibrate_methods", "apply_sdma", "calc_flux_density",
      "integrate_flux", "aggregate_flux")
  )
  script <- write_script(x)
  expect_true(any(grepl("aggregate_flux()", script, fixed = TRUE)))
  expect_output(print(x), "Steps:")
})
