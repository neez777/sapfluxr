test_that("the step registry is ordered and complete", {
  reg <- sapfluxr:::step_registry()
  orders <- vapply(reg, function(e) e$order, numeric(1))
  expect_false(anyDuplicated(orders) > 0)
  expect_identical(names(reg), names(sort(orders)))
  expect_true(all(c("calc_velocity", "find_zero_flow", "correct_spacing",
                    "correct_wound", "calibrate_methods", "apply_sdma",
                    "calc_flux_density", "integrate_flux", "aggregate_flux")
                  %in% names(reg)))
})

test_that("begin_step() reports unmet prerequisites", {
  x <- make_sapflow()
  expect_error(sapfluxr:::begin_step(x, "correct_spacing"), "find_zero_flow")
  expect_error(sapfluxr:::begin_step(x, "calibrate_methods"), "two velocity methods")
  expect_error(sapfluxr:::begin_step(x, "calc_flux_density"), "wood properties")
  expect_error(sapfluxr:::begin_step(x, "no_such_step"), "Unknown step")
  expect_silent(sapfluxr:::begin_step(x, "find_zero_flow"))
})

# An object that looks as if zero-flow, spacing and wound steps have run.
corrected_object <- function() {
  x <- make_sapflow()
  x$zero_flow <- list(anchors = data.frame(offset = -0.1))
  x <- fake_step(x, "find_zero_flow")
  x$velocity$vh_spacing_cm_hr <- x$velocity$vh_raw_cm_hr + 0.1
  x$velocity$spacing_a <- 1
  x <- fake_step(x, "correct_spacing", list(model = "segment"))
  x$velocity$vh_wound_cm_hr <- x$velocity$vh_spacing_cm_hr * 1.5
  x$velocity$peclet <- 0.2
  x <- fake_step(x, "correct_wound")
  x$velocity <- sapfluxr:::refresh_vh_current(x$velocity)
  keys <- x$velocity[1, c("pulse_id", "method", "sensor_position")]
  x <- sapfluxr:::add_flags(x, keys, "WARNING", "wound_check", "correct_wound")
  sapfluxr:::validate_sapflow(x)
}

test_that("rerunning a step removes its own and later results", {
  x <- corrected_object()
  expect_equal(x$velocity$vh_cm_hr, x$velocity$vh_wound_cm_hr)
  expect_identical(x$velocity$quality_flag[1], "WARNING")

  y <- sapfluxr:::begin_step(x, "correct_spacing")
  expect_identical(attr(y, "invalidated")$removed, c("correct_spacing", "correct_wound"))
  expect_warning(sapfluxr:::record_step(y, "correct_spacing"),
                 "removed the results of: correct_spacing, correct_wound")
  expect_identical(steps(y)$step, c("sapflow", "find_zero_flow"))
  expect_false(any(c("vh_spacing_cm_hr", "vh_wound_cm_hr", "spacing_a", "peclet")
                   %in% names(y$velocity)))
  expect_equal(y$velocity$vh_cm_hr, y$velocity$vh_raw_cm_hr)
  expect_identical(y$velocity$quality_flag[1], "OK")
  expect_false(is.null(y$zero_flow))
  sapfluxr:::validate_sapflow(y)

  z <- sapfluxr:::begin_step(x, "find_zero_flow")
  expect_identical(attr(z, "invalidated")$removed,
                   c("find_zero_flow", "correct_spacing", "correct_wound"))
  expect_null(z$zero_flow)
})

test_that("appending to a step keeps its own results", {
  x <- corrected_object()
  y <- sapfluxr:::begin_step(x, "find_zero_flow", append = TRUE)
  expect_identical(attr(y, "invalidated")$removed, c("correct_spacing", "correct_wound"))
  expect_false(is.null(y$zero_flow))
  expect_identical(steps(y)$step, c("sapflow", "find_zero_flow"))
})

test_that("undoing velocity calculation on raw data removes the velocities", {
  traces <- data.frame(datetime = as.POSIXct("2024-10-03", tz = "UTC") + 0:1,
                       pulse_id = 1L, do = 1, di = 1, uo = 1, ui = 1)
  x <- sapflow(pulses = traces)
  x$velocity <- make_velocity()
  x$velocity$vh_cm_hr <- x$velocity$vh_raw_cm_hr
  x$velocity$quality_flag <- "OK"
  x$velocity$flag_reason <- ""
  x <- sapfluxr:::set_vh_raw_signature(x)
  x <- fake_step(x, "calc_velocity")

  y <- sapfluxr:::begin_step(x, "calc_velocity")
  expect_identical(attr(y, "invalidated")$removed, "calc_velocity")
  expect_null(y$velocity)
  expect_null(y$integrity$vh_raw_signature)
})

test_that("write_script() rebuilds the sapflow call and the step chain", {
  vh <- make_velocity()
  attr(vh, "sapfluxr_call") <- quote(read_velocity("data/sfm1.csv", preset = "ict_sfm1"))
  x <- sapflow(velocity = vh, tree_id = "SX01", probe = NULL)
  x <- fake_step(x, "find_zero_flow", list(approach = "stable",
                                          sources = c("velocity", "soil")))
  x <- fake_step(x, "correct_spacing", list(model = "gradient"))

  script <- write_script(x)
  expect_s3_class(script, "sapflow_script")
  expect_true("library(sapfluxr)" %in% script)
  expect_true('velocity <- read_velocity("data/sfm1.csv", preset = "ict_sfm1")' %in% script)
  expect_true('x <- sapflow(velocity = velocity, tree_id = "SX01")' %in% script)
  expect_true("x <- x |>" %in% script)
  # approach = "stable" is the default, so it is left out.
  expect_true('  find_zero_flow(sources = c("velocity", "soil")) |>' %in% script)
  expect_identical(utils::tail(unclass(script), 1), '  correct_spacing(model = "gradient")')

  path <- tempfile(fileext = ".R")
  on.exit(unlink(path))
  write_script(x, file = path)
  expect_identical(readLines(path), unclass(script))
  expect_output(print(script), "library\\(sapfluxr\\)")
})

test_that("write_script() marks data that was not imported by sapfluxr", {
  x <- make_sapflow()
  script <- write_script(x)
  expect_true(any(grepl("^# velocity <- \\.\\.\\.", script)))
  expect_false(any(grepl("tree_id = \"tree\"", script)))
})

test_that("a written script reproduces the object", {
  vh <- make_velocity()
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(vh, path)
  attr(vh, "sapfluxr_call") <- call("readRDS", path)
  x <- sapflow(velocity = vh, tree_id = "roundtrip",
               site = list(latitude = -31.95, longitude = 115.86,
                           tz = "Australia/Perth"))

  code <- setdiff(unclass(write_script(x)), "library(sapfluxr)")
  env <- new.env(parent = asNamespace("sapfluxr"))
  eval(parse(text = code), envir = env)

  expect_equal(velocity(env$x), velocity(x))
  expect_identical(env$x$tree$site, x$tree$site)
})

test_that("deparse_arg() writes values that read back identically", {
  round_trip <- function(value) {
    eval(parse(text = sapfluxr:::deparse_arg(value)), envir = asNamespace("sapfluxr"))
  }
  values <- list(
    0.1, 1 / 3, c(a = 1.5, b = NA), 1:3, NA_character_, c("HRM", "MHR"),
    TRUE, as.Date(c("2024-10-03", "2024-11-01")),
    as.POSIXct(c("2024-10-03 02:00:00", "2024-10-04 03:30:00"), tz = "Australia/Perth"),
    list(vpd = c(mean_max = 0.5, sd_max = 0.1), soil = list(mean_min = "p90"))
  )
  for (v in values) expect_identical(round_trip(v), v)

  df <- tibble::tibble(date = as.Date("2024-10-03"), offset = -0.15)
  expect_identical(round_trip(df), df)
  expect_identical(sapfluxr:::deparse_arg(NULL), "NULL")
})

test_that("arguments equal to the function defaults are left out", {
  args <- list(tree_id = "tree", probe = "symmetrical", wood = NULL)
  kept <- sapfluxr:::non_default_args("sapflow", args)
  expect_identical(names(kept), "probe")
})
