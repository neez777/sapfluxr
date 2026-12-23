test_that("defaults load and resolve unchanged without user settings", {
  defaults <- sapfluxr:::config_defaults()
  expect_identical(defaults$baseline$method, "mean_30s")
  expect_identical(sapfluxr:::resolve_config(), defaults)
})

test_that("user settings override defaults by key", {
  cfg <- sapfluxr:::resolve_config(user = list(baseline = list(method = "mean_3s")))
  expect_identical(cfg$baseline$method, "mean_3s")
  expect_identical(cfg$baseline$short_window_seconds,
                   sapfluxr:::config_defaults()$baseline$short_window_seconds)

  cfg <- sapfluxr:::resolve_config(
    user = list(hrm = list(start_seconds = 50)),
    overrides = list(hrm = list(start_seconds = 70))
  )
  expect_identical(cfg$hrm$start_seconds, 70)
})

test_that("an unknown setting is an error that suggests the right one", {
  resolve <- function(...) sapfluxr:::resolve_config(user = list(...))
  expect_error(resolve(baseline = list(methd = "x"), colour = "red"),
               "`baseline.methd` (did you mean", fixed = TRUE)
  expect_error(resolve(baseline = list(methd = "x"), colour = "red"), "`colour`")
  # Under the wrong section, it says which.
  expect_error(resolve(baseline = list(averaging = "x")), "`hrm.averaging`")

  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path))
  writeLines(c("smothing:", "  method: sg"), path)
  expect_error(sapfluxr:::resolve_config(user = path),
               paste0("in '", basename(path), "': `smothing` (did you mean `smoothing`?)"),
               fixed = TRUE)
})

test_that("settings can come from a YAML file", {
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path))
  writeLines(c("predawn:", "  window: [3, 5]"), path)
  cfg <- sapfluxr:::resolve_config(user = path)
  expect_equal(cfg$predawn$window, c(3, 5))

  expect_error(sapfluxr:::resolve_config(user = "no/such/file.yaml"), "not found")
  expect_error(sapfluxr:::resolve_config(user = 42), "named list")
})

test_that("config_value() and resolve_arg() read dotted paths", {
  x <- make_sapflow()
  expect_identical(sapfluxr:::config_value(x, "baseline.method"), "mean_30s")
  expect_identical(sapfluxr:::config_value(x$config, "hrm.end_seconds"), 100L)
  expect_identical(sapfluxr:::config_value(x, "no.such", default = 1), 1)
  expect_error(sapfluxr:::config_value(x, "no.such"), "not defined")

  expect_identical(sapfluxr:::resolve_arg(NULL, x, "baseline.method"), "mean_30s")
  expect_identical(sapfluxr:::resolve_arg("slope_intercept", x, "baseline.method"),
                   "slope_intercept")
})

test_that("sapflow() stores resolved settings", {
  vh <- make_velocity()
  x <- sapflow(velocity = vh, config = list(baseline = list(method = "mean_3s")))
  expect_identical(x$config$baseline$method, "mean_3s")
})
