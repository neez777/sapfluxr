# A logger-summary deployment must run the whole downstream pipeline:
# k recalculation -> QC -> spacing -> wound -> flux density -> integration ->
# daily totals, in both the constant and the dynamic (Becker and Edwards) modes.

quiet <- function(expr) {
  utils::capture.output(r <- suppressMessages(expr))
  r
}

test_that("a logger-summary deployment runs the full pipeline", {
  fx_long <- make_sfm1_fixture(long_deployment = TRUE)
  x <- suppressMessages(read_vh_summary(fx_long$path))
  dep <- select_deployment(x, "SFM1TEST1_20240601")
  expect_equal(nrow(dep), 2 * 14 * 24)

  wood <- quiet(load_wood_properties(
    system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")))

  d <- quiet(recalc_vh_with_k(dep, k_new = 0.0027))
  d <- quiet(flag_vh_quality(d, verbose = FALSE))
  expect_true(all(d$quality_flag == "OK"))

  d <- quiet(apply_spacing_correction(
    d, changepoints = as.Date(character(0)), offset_model = "segment",
    correction_math = "burgess", sensor_position = "both",
    wood_properties = wood, verbose = FALSE))
  expect_s3_class(d, "vh_results")
  expect_identical(attr(d, "data_source"), "logger_summary")

  d <- quiet(apply_wound_correction(
    d, wound_diameter = 0.17, confirm_parameters = FALSE, verbose = FALSE))
  ok <- !is.na(d$Vh_cm_hr_raw) & d$Vh_cm_hr_raw > 0
  expect_equal(d$Vs_cm_hr[ok], 1.7283 * d$Vh_cm_hr_raw[ok], tolerance = 1e-4)
  # Vh_cm_hr stays locked to the (recalculated) raw velocity
  expect_equal(d$Vh_cm_hr, d$Vh_cm_hr_raw)

  daily <- list()
  for (mode in c("constant", "dynamic")) {
    f <- quiet(calc_sap_flux_density(vh_data = d, wood_properties = wood, temperature_mode = mode))
    expect_false(anyNA(f$Jv_cm3_cm2_hr), info = mode)
    f$dbh <- 30
    f$sapwood_thickness <- 2.5
    f$bark_thickness_dbh <- 0.5
    f$bark_thickness_probe <- 0.5

    q <- quiet(apply_sap_flux_integration(f))
    expect_gt(min(q$Q_total_L_hr), 0)

    daily[[mode]] <- quiet(aggregate_daily_flux(q, group_cols = "method"))
    expect_equal(nrow(daily[[mode]]), 14, info = mode)
    expect_s3_class(daily[[mode]]$date, "Date")
    expect_true(all(daily[[mode]]$data_completeness == 1), info = mode)
    expect_true(all(daily[[mode]]$Q_total_L_day > 0), info = mode)
  }

  # The temperature-dependent conversion is not the constant one
  expect_false(isTRUE(all.equal(daily$constant$Q_total_L_day, daily$dynamic$Q_total_L_day)))
})

test_that("an outer-only deployment integrates without zero-filling the inner sensor", {
  x <- suppressMessages(read_vh_summary(make_sfm1_fixture()$path))
  dep <- select_deployment(x, "SFM1TEST1_20231127")
  expect_equal(summarise_deployments(dep)$status, "outer only")

  wood <- quiet(load_wood_properties(
    system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")))
  d <- quiet(apply_wound_correction(
    dep, wound_diameter = 0.17, confirm_parameters = FALSE, verbose = FALSE))
  f <- quiet(calc_sap_flux_density(vh_data = d, wood_properties = wood))
  f$dbh <- 30
  f$sapwood_thickness <- 2.5
  f$bark_thickness_dbh <- 0.5
  f$bark_thickness_probe <- 0.5

  # Default (both sensors): the dead inner sensor is zero-filled, and says so
  expect_warning(quiet(apply_sap_flux_integration(f)), "treated as zero")
  # Outer only: no warning, and the outer sensor is given the inner sapwood
  both <- suppressWarnings(quiet(apply_sap_flux_integration(f)))
  outer <- expect_no_warning(quiet(apply_sap_flux_integration(f, sensor_positions = "outer")))
  expect_gt(mean(outer$Q_total_L_hr, na.rm = TRUE), mean(both$Q_total_L_hr, na.rm = TRUE))
  expect_true(all(outer$Q_inner_cm3_hr == 0))
})
