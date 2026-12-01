golden_velocity <- function() {
  suppressWarnings(calc_velocity(golden_sapflow(),
                                 methods = c("HRM", "MHR", "Tmax_Coh", "Tmax_Klu")))
}

test_that("flag_quality() flags the same rows as legacy", {
  legacy <- golden_stage("qc_flags")
  x <- flag_quality(golden_velocity())
  m <- match_legacy_rows(velocity(x), legacy)

  legacy_outlier <- m$legacy$quality_flag == "DATA_OUTLIER"
  new_outlier <- grepl("outlier|rapid_change", m$new$flag_reason)
  expect_identical(new_outlier, legacy_outlier)
  expect_true(all(m$new$quality_flag[new_outlier] == "SUSPECT"))
  expect_identical(m$new$quality_flag == "OK", m$legacy$quality_flag == "OK")
  expect_identical(steps(x)$step, c("sapflow", "calc_velocity", "flag_quality"))
})

test_that("flag_quality() catches illogical, negative and cross-sensor values", {
  vh <- make_velocity(n = 20, sensors = c("outer", "inner"))
  vh$vh_raw_cm_hr <- 2
  vh$vh_raw_cm_hr[3] <- 600
  vh$vh_raw_cm_hr[5] <- -0.5
  x <- flag_quality(sapflow(velocity = vh), outlier_window = 3)
  v <- velocity(x)
  # flagged extreme_velocity on import, then escalated
  expect_identical(v$flag_reason[v$pulse_id == 3 & v$sensor_position == "outer"],
                   "extreme_velocity;illogical_value")
  expect_identical(v$quality_flag[v$pulse_id == 3 & v$sensor_position == "outer"], "ERROR")
  expect_identical(v$flag_reason[v$pulse_id == 5 & v$sensor_position == "outer"],
                   "negative_velocity")

  y <- flag_quality(sapflow(velocity = vh), flag_negative = FALSE, hard_max = 1000)
  expect_false(any(grepl("negative|illogical", velocity(y)$flag_reason)))
})

test_that("fill_gaps() interpolates the same values as legacy", {
  legacy <- golden_stage("qc_interpolate")
  x <- fill_gaps(flag_quality(golden_velocity()))
  v <- velocity(x)
  m <- match_legacy_rows(v, legacy)

  interpolated <- m$legacy$quality_flag == "INTERPOLATED"
  expect_identical(!is.na(m$new$vh_filled_cm_hr), interpolated)
  expect_equal(m$new$vh_filled_cm_hr[interpolated], m$legacy$Vh_cm_hr[interpolated],
               tolerance = 1e-10)
  expect_equal(m$new$vh_cm_hr[interpolated], m$legacy$Vh_cm_hr[interpolated],
               tolerance = 1e-10)
  expect_true(all(m$new$quality_flag[interpolated] == "WARNING"))
  expect_true(all(grepl("interpolated", m$new$flag_reason[interpolated])))

  large <- m$legacy$quality_flag == "LARGE_GAP"
  expect_true(all(grepl("gap_too_long", m$new$flag_reason[large])))

  # The original values are untouched.
  expect_equal(v$vh_raw_cm_hr, velocity(golden_velocity())$vh_raw_cm_hr)
})

test_that("interpolation replaces an outlier's level but keeps its reason", {
  vh <- data.frame(
    datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:19 * 1800,
    pulse_id = 1:20, method = "HRM", sensor_position = "outer",
    vh_raw_cm_hr = c(rep(2, 10), 40, rep(2, 9))
  )
  x <- fill_gaps(flag_quality(sapflow(velocity = vh)))
  v <- velocity(x)
  expect_equal(v$vh_cm_hr[11], 2)
  expect_identical(v$quality_flag[11], "WARNING")
  expect_identical(v$flag_reason[11], "outlier;interpolated")
  expect_equal(v$vh_raw_cm_hr[11], 40)
})

test_that("fill_gaps() previews without changing anything", {
  x <- flag_quality(golden_velocity())
  preview <- fill_gaps(x, dry_run = TRUE)
  expect_s3_class(preview, "tbl_df")
  expect_true(all(c("start", "end", "duration_hours", "filled") %in% names(preview)))
  expect_identical(steps(x)$step, c("sapflow", "calc_velocity", "flag_quality"))
})

test_that("rerunning flag_quality() undoes gap filling", {
  x <- fill_gaps(flag_quality(golden_velocity()))
  expect_warning(y <- flag_quality(x, max_change = 6), "fill_gaps")
  expect_false("vh_filled_cm_hr" %in% names(velocity(y)))
  expect_false(any(grepl("interpolated", velocity(y)$flag_reason)))
  expect_true(any(grepl("flag_quality\\(max_change = 6\\)", write_script(y))))
})
