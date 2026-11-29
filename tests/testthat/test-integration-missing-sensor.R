# Radial integration must not hide a failed sensor: missing flux density is
# still treated as zero flow (existing behaviour), but now with a warning, and
# an outer-only geometry can be requested so a dead inner sensor is excluded.

areas_both <- calc_sapwood_areas(
  dbh = 30, bark_thickness_dbh = 0.5, bark_thickness_probe = 0.5, sapwood_thickness = 2.5)
areas_outer <- calc_sapwood_areas(
  dbh = 30, bark_thickness_dbh = 0.5, bark_thickness_probe = 0.5, sapwood_thickness = 2.5,
  sensor_positions = "outer")

flux_na_inner <- data.frame(
  datetime = rep(as.POSIXct(c("2024-01-01 12:00:00", "2024-01-01 13:00:00"), tz = "UTC"), each = 2),
  sensor_position = rep(c("outer", "inner"), 2),
  Jv_cm3_cm2_hr = c(10, NA, 12, 5)
)

test_that("calc_sap_flux warns when a needed sensor has missing flux density", {
  expect_warning(
    calc_sap_flux(flux_na_inner, areas_both),
    "treated as zero")
  w <- tryCatch(calc_sap_flux(flux_na_inner, areas_both),
                warning = function(w) conditionMessage(w))
  expect_match(w, "inner: 1 of 2 timestamps")
  expect_no_match(w, "outer:")
})

test_that("the zero-fill behaviour itself is unchanged", {
  r <- suppressWarnings(calc_sap_flux(flux_na_inner, areas_both))
  expect_equal(unname(r$Q_inner_cm3_hr[1]), 0)
  expect_gt(unname(r$Q_inner_cm3_hr[2]), 0)
})

test_that("a sensor absent from the data also warns", {
  only_outer <- flux_na_inner[flux_na_inner$sensor_position == "outer", ]
  expect_warning(calc_sap_flux(only_outer, areas_both), "treated as zero")
})

test_that("an outer-only geometry does not warn about the unused inner sensor", {
  expect_no_warning(r <- calc_sap_flux(flux_na_inner, areas_outer))
  expect_equal(unname(r$Q_inner_cm3_hr), c(0, 0))
  expect_true(all(unname(r$Q_total_cm3_hr) > 0))
})

test_that("apply_sap_flux_integration accepts sensor_positions", {
  fd <- cbind(flux_na_inner, dbh = 30, sapwood_thickness = 2.5,
              bark_thickness_dbh = 0.5, bark_thickness_probe = 0.5)

  expect_no_warning(utils::capture.output(
    r <- apply_sap_flux_integration(fd, sensor_positions = "outer")))
  rings <- attr(r, "sapwood_areas")$rings
  expect_true(all(rings$sensor_source == "outer"))
  expect_equal(unname(r$Q_total_cm3_hr),
               unname(calc_sap_flux(flux_na_inner, areas_outer)$Q_total_cm3_hr))

  expect_error(apply_sap_flux_integration(fd, sensor_positions = "middle"), "should be one of")
})
