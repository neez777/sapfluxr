# pipeline_status(): which steps have run and which can run next.

status_data <- function(methods = "HRM") {
  times <- as.POSIXct("2024-11-01 00:00", tz = "UTC") + 0:5 * 1800
  vh <- expand.grid(i = 1:6, method = methods, sensor_position = c("outer", "inner"),
                    stringsAsFactors = FALSE)
  vh$datetime <- times[vh$i]
  vh$pulse_id <- vh$i
  vh$vh_raw_cm_hr <- vh$i + 0.5
  vh$i <- NULL
  sapflow(velocity = vh, probe = "symmetrical")
}

test_that("every exported step is listed in pipeline order", {
  st <- pipeline_status(status_data())
  expect_s3_class(st, "tbl_df")
  expect_identical(names(st), c("step", "done", "ready", "reason"))
  expect_identical(st$step[1:3], c("calc_velocity", "flag_quality", "fill_gaps"))
  expect_identical(utils::tail(st$step, 1), "aggregate_flux")
  expect_false("sapflow" %in% st$step)
  # Registered but not (yet) exported steps are not offered.
  expect_false("exclude_points" %in% st$step)
  expect_true(all(st$step %in% getNamespaceExports("sapfluxr")))
})

test_that("prerequisites give the reason a step is not ready", {
  st <- pipeline_status(status_data())
  row <- function(s) st[st$step == s, ]
  expect_false(any(st$done))
  expect_true(row("flag_quality")$ready)
  expect_identical(row("flag_quality")$reason, "")
  expect_false(row("calc_velocity")$ready)
  expect_match(row("calc_velocity")$reason, "raw temperature traces")
  expect_false(row("calibrate_methods")$ready)
  expect_match(row("calibrate_methods")$reason, "at least two velocity methods")
  expect_false(row("correct_spacing")$ready)
  expect_match(row("correct_spacing")$reason, "find_zero_flow")
  expect_false(row("calc_flux_density")$ready)
  expect_match(row("calc_flux_density")$reason, "tree settings are not set")
})

test_that("done follows the history, including reruns", {
  x <- status_data(c("HRM", "MHR"))
  x <- flag_quality(x, check_position = FALSE)
  x <- fill_gaps(x)
  st <- pipeline_status(x)
  expect_identical(st$step[st$done], c("flag_quality", "fill_gaps"))
  expect_true(st$ready[st$step == "calibrate_methods"])
  x <- suppressWarnings(flag_quality(x, check_position = FALSE))
  st <- pipeline_status(x)
  expect_identical(st$step[st$done], "flag_quality")
})
