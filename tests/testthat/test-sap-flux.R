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
      x <- calibrate_methods(x, secondary = "MHR", breakpoint = bp, check_flow = FALSE,
                             window = legacy_window)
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
  expect_equal(x$flux$conversion$z, golden_tree()$derived$sap_flux_conversion_factor)
})

test_that("sDMA is a method of its own, and HRM stays HRM", {
  x <- golden_through_sdma()
  v <- x$velocity
  hrm <- which(v$method == "HRM")
  # Make sDMA differ from HRM on some pulses, as when Pe reaches 1.
  switched <- hrm[seq(1, length(hrm), by = 5)]
  v$vh_sdma_cm_hr[switched] <- v$vh_sdma_cm_hr[switched] + 3
  x$velocity <- refresh_vh_current(v)

  d <- flux(calc_flux_density(x), "density")
  key <- function(t) paste(t$pulse_id, t$sensor_position)
  sdma <- d[d$method == "sDMA", ]
  hrm_d <- d[d$method == "HRM", ]
  expect_equal(nrow(sdma), length(hrm))
  expect_equal(sdma$vh_cm_hr, v$vh_sdma_cm_hr[hrm][match(key(sdma), key(v[hrm, ]))])
  # HRM is the velocity before sDMA (here wound corrected; calibration is not applied to HRM).
  before <- v[hrm, ]
  before$vh_sdma_cm_hr <- NA_real_
  before <- refresh_vh_current(before)
  expect_equal(hrm_d$vh_cm_hr, before$vh_cm_hr[match(key(hrm_d), key(before))])
  expect_false(isTRUE(all.equal(hrm_d$vh_cm_hr, sdma$vh_cm_hr[match(key(hrm_d), key(sdma))])))

  # Without sDMA there are no sDMA rows.
  y <- golden_through_sdma()
  y$velocity$vh_sdma_cm_hr <- NULL
  y$velocity$sdma_source <- NULL
  y$velocity <- refresh_vh_current(y$velocity)
  expect_false("sDMA" %in% flux(calc_flux_density(y), "density")$method)
})

test_that("flux density can follow temperature", {
  x <- golden_through_sdma()
  static <- flux(calc_flux_density(x, temperature = "static", temperature_c = 20), "density")
  dynamic <- flux(calc_flux_density(x, temperature = "dynamic"), "density")
  derived <- x$tree$settings$derived
  constants <- config_defaults()$physical_constants
  z20 <- sap_flux_conversion_factor_at_temp(derived, constants, 20)
  expect_equal(static$jv_cm3_cm2_hr, static$vh_cm_hr * z20)
  z_row <- sap_flux_conversion_factor_at_temp(derived, constants,
                                              velocity(x)$prepulse_temp_c)
  measured <- dynamic$method != "sDMA"  # sDMA rows are copies appended after them
  expect_equal(dynamic$jv_cm3_cm2_hr[measured], dynamic$vh_cm_hr[measured] * z_row)
  # Without a temperature, the tree settings' own is used, and recorded.
  own <- calc_flux_density(x, temperature = "static")
  expect_identical(flux(own, "density"), static)
  expect_match(one_line(write_script(own)), "temperature_c = 20", fixed = TRUE)
  x$tree$settings$wood$temperature_c <- NULL
  expect_error(calc_flux_density(x, temperature = "static"), "temperature_c")
})

test_that("Becker and Edwards' coefficient applies to the volume of wood", {
  constants <- config_defaults()$physical_constants
  # By hand: 600 kg/m3 dry with a moisture content of 1 is 600/1530 wood and 0.6
  # water by volume, and k is 0.4404 at 20 degrees C.
  derived <- list(dry_density_kg_m3 = 600, moisture_content_kg_kg = 1)
  expect_equal(sap_flux_conversion_factor_at_temp(derived, constants, 20),
               0.4404 * 600 / 1530 + 0.6)

  # The heat capacity it gives dry wood is a possible one, from 0 to 50 degrees C.
  dry <- list(dry_density_kg_m3 = 600, moisture_content_kg_kg = 0)
  heat_capacity <- sap_flux_conversion_factor_at_temp(dry, constants, c(0, 20, 50)) *
    constants$sap_density_kg_m3 * constants$sap_specific_heat_j_kg_k / 600
  expect_equal(heat_capacity, c(1100, 1200, 1350), tolerance = 0.01)

  # So at 20 degrees C it agrees with the constant factor, for light and dense wood.
  for (dry_density in c(300, 540, 900)) {
    wood <- load_tree("generic", overrides = list(dry_density_kg_m3 = dry_density,
                                                  fresh_density_kg_m3 = 1100))$derived
    expect_equal(sap_flux_conversion_factor_at_temp(wood, constants, 20),
                 wood$sap_flux_conversion_factor, tolerance = 0.005)
  }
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
  expect_identical(sort(unique(q$method)), c("HRM", "MHR", "sDMA"))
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
  # Legacy counted every row; empty readings no longer count.
  q <- flux(x, "tree")
  empty <- tapply(q$flux_missing, paste(as.Date(q$datetime, tz = "Australia/Perth"),
                                        q$method), sum)
  n_empty <- as.vector(empty[paste(legacy$date, legacy$method)])
  expect_true(any(n_empty > 0))
  expect_equal(daily$n_measurements[i], legacy$n_measurements - n_empty)
  expect_equal(daily$completeness[i], (legacy$n_measurements - n_empty) / 48)

  hourly <- flux(x, "hourly")
  expect_equal(sum(hourly$q_total_l[hourly$method == "HRM"]),
               sum(daily$q_total_l[daily$method == "HRM"]), tolerance = 1e-8)
})

test_that("completeness counts only readings with flux density", {
  x <- suppressWarnings(integrate_flux(calc_flux_density(golden_through_sdma())))
  q <- x$flux$tree
  expect_type(q$flux_missing, "logical")
  hrm <- which(q$method == "HRM")
  day <- as.Date(q$datetime[hrm[1]], tz = "Australia/Perth")
  on_day <- hrm[as.Date(q$datetime[hrm], tz = "Australia/Perth") == day]
  before <- flux(aggregate_flux(x, periods = "daily"), "daily")
  before <- before[before$method == "HRM" & before$date == day, ]

  x$flux$tree$flux_missing[on_day[1:3]] <- TRUE
  after <- flux(aggregate_flux(x, periods = "daily"), "daily")
  after <- after[after$method == "HRM" & after$date == day, ]
  expect_identical(after$n_measurements, before$n_measurements - 3L)
  expect_lt(after$completeness, before$completeness)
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
  expect_true(any(grepl('integrate_flux\\(method = "constant_velocity"[,)]', write_script(y))))

  outer_only <- integrate_flux(calc_flux_density(golden_through_sdma()), sensors = "outer")
  expect_true(all(flux(outer_only, "tree")$q_inner_cm3_hr == 0))
  expect_error(integrate_flux(calc_flux_density(golden_through_sdma()),
                              geometry = list(dbh_cm = NULL, sapwood_thickness_cm = "a")),
               "add dbh_cm, sapwood_thickness_cm to the tree settings")
  expect_error(integrate_flux(calc_flux_density(golden_through_sdma()),
                              geometry = list(dbh = 40)), "did you mean `dbh_cm`")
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
  expect_true(any(grepl("aggregate_flux(", script, fixed = TRUE)))
  expect_output(print(x), "Steps:")
})

test_that("cumulative water use is the running total of the daily totals", {
  x <- suppressWarnings(aggregate_flux(integrate_flux(calc_flux_density(golden_through_sdma()))))
  d <- plot_data(x, "flux", level = "cumulative")
  expect_setequal(unique(d$method), unique(flux(x, "daily")$method))
  for (m in unique(d$method)) {
    s <- d[d$method == m, ]
    expect_true(all(diff(s$date) > 0))
    expect_equal(s$q_cumulative_l, cumsum(s$q_total_l))
    expect_equal(s$days_missing, rep(0L, nrow(s)))
  }

  # A day with no total adds nothing and is counted as missing.
  daily <- flux(x, "daily")
  daily <- daily[daily$method == "HRM", ]
  daily$q_total_l[2] <- NA
  cf <- cumulative_flux(daily)
  expect_equal(cf$q_cumulative_l[2], cf$q_cumulative_l[1])
  expect_equal(cf$days_missing, c(0L, rep(1L, nrow(cf) - 1L)))
  expect_equal(cf$q_cumulative_l[nrow(cf)], sum(daily$q_total_l, na.rm = TRUE))

  expect_s3_class(plot_flux(x, "cumulative"), "ggplot")
  y <- integrate_flux(calc_flux_density(golden_through_sdma())) |> suppressWarnings()
  expect_error(plot_data(y, "flux", level = "cumulative"), "aggregate_flux")
})
