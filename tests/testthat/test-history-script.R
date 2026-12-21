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
                 "removed the results of: correct_wound.", fixed = TRUE)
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

# Probe and wood objects in scripts ------------------------------------------

# Runs a written script and returns the object it builds.
rerun_script <- function(x) {
  code <- setdiff(unclass(write_script(x)), "library(sapfluxr)")
  env <- new.env(parent = asNamespace("sapfluxr"))
  suppressMessages(eval(parse(text = code), envir = env))
  env$x
}

# The bundled sample pulses, saved where a script can read them back, with
# the logger's heat pulse duration set when `duration` is given.
saved_pulses <- function(path, duration = NULL) {
  hp <- read_heat_pulse(system.file("extdata", "Sample_HeatPulse_Data.txt.gz",
                                    package = "sapfluxr"))
  if (!is.null(duration)) hp$metadata$device$heat_pulse_duration <- duration
  saveRDS(hp, path)
  attr(hp, "sapfluxr_call") <- call("readRDS", path)
  hp
}

test_that("a probe with custom settings is rebuilt with the same values", {
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  pulses <- saved_pulses(path)
  probe <- load_probe_config("symmetrical", custom_params = list(
    heat_pulse_duration = 2.68, upstream_distance = 6, downstream_distance = 6
  ))
  x <- sapflow(pulses = pulses, probe = probe, wood = "generic_sw", tree_id = "demo") |>
    calc_velocity()

  script <- unclass(write_script(x))
  expect_true(any(grepl(
    'probe = load_probe_config("symmetrical", custom_params = list(heat_pulse_duration = 2.68, upstream_distance = 6, downstream_distance = 6))',
    script, fixed = TRUE)))
  y <- rerun_script(x)
  expect_identical(sapfluxr:::settings_differences(y$tree$probe, x$tree$probe), character(0))
  expect_identical(velocity(y)$vh_raw_cm_hr, velocity(x)$vh_raw_cm_hr)
})

test_that("wood with overrides and tree overrides is rebuilt with the same values", {
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  pulses <- saved_pulses(path)
  # The sample tree has the core measurements sap flux density needs.
  wood_file <- system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
  wood <- load_wood_properties(
    wood_file,
    overrides = list(thermal_diffusivity_default_cm2_s = 0.0015),
    tree_overrides = list(dbh = 45.2, bark_thickness_dbh = 1,
                          bark_thickness_probe = 0.5, sapwood_thickness = 3.2)
  )
  x <- sapflow(pulses = pulses, probe = "symmetrical", wood = wood, tree_id = "demo") |>
    calc_velocity() |>
    calc_flux_density()

  script <- unclass(write_script(x))
  expect_true(any(grepl(paste0("wood = load_wood_properties(", deparse(wood_file),
                               ", overrides = list("), script, fixed = TRUE)))
  expect_true(any(grepl("tree_overrides = list(dbh = 45.2", script, fixed = TRUE)))
  y <- rerun_script(x)
  expect_identical(sapfluxr:::settings_differences(y$tree$wood, x$tree$wood), character(0))
  expect_identical(flux(y, "density"), flux(x, "density"))
})

test_that("a setting changed on the object is noted, never written as the file", {
  vh <- make_velocity()
  probe <- load_probe_config("symmetrical")
  probe$heat_pulse_duration <- 3
  wood <- load_wood_properties()
  wood$wood_constants$thermal_diffusivity_default_cm2_s <- 0.002

  x <- sapflow(velocity = vh, probe = probe, wood = wood)
  expect_warning(script <- unclass(write_script(x)), "can't rebuild everything")
  expect_true(any(grepl("^# sapflow\\(probe\\): .*\\(heat_pulse_duration\\)", script)))
  expect_true(any(grepl("^# sapflow\\(wood\\): .*\\(wood_constants\\)", script)))
  expect_true(any(grepl("probe = NULL, wood = NULL", script, fixed = TRUE)))
  expect_false(any(grepl("\\.yaml", script)))
})

test_that("a bundled preset keeps its heat pulse duration on rerun, as object or name", {
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  # The logger records 3 s; the preset says 2 s.
  pulses <- saved_pulses(path, duration = 3)

  # An object keeps its own duration, and so does its rerun.
  x <- suppressMessages(sapflow(pulses = pulses, probe = load_probe_config("symmetrical"),
                                wood = "generic_sw"))
  expect_equal(x$tree$probe$heat_pulse_duration, 2)
  script <- unclass(write_script(x))
  expect_true(any(grepl('probe = load_probe_config("symmetrical")', script, fixed = TRUE)))
  expect_false(any(grepl("configurations", script)))
  expect_equal(rerun_script(x)$tree$probe$heat_pulse_duration, 2)

  # A name takes the logger's duration, and so does its rerun.
  x <- suppressMessages(sapflow(pulses = pulses, probe = "symmetrical", wood = "generic_sw"))
  expect_equal(x$tree$probe$heat_pulse_duration, 3)
  script <- unclass(write_script(x))
  expect_true(any(grepl('probe = "symmetrical"', script, fixed = TRUE)))
  expect_false(any(grepl("configurations", script)))
  expect_equal(rerun_script(x)$tree$probe$heat_pulse_duration, 3)

  # The path of a bundled preset's file is written as its name.
  bundled <- system.file("configurations", "probe_asymmetrical.yaml", package = "sapfluxr")
  x <- sapflow(velocity = make_velocity(), probe = load_probe_config(bundled))
  expect_true(any(grepl('probe = load_probe_config("asymmetrical")', write_script(x),
                        fixed = TRUE)))
})

test_that("a probe or wood file of the user's own is written as its path", {
  probe_file <- tempfile(fileext = ".yaml")
  wood_file <- tempfile(fileext = ".yaml")
  on.exit(unlink(c(probe_file, wood_file)))
  file.copy(system.file("configurations", "probe_symmetrical.yaml", package = "sapfluxr"),
            probe_file)
  file.copy(system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr"),
            wood_file)

  x <- sapflow(velocity = make_velocity(), probe = load_probe_config(probe_file),
               wood = load_wood_properties(wood_file))
  script <- unclass(write_script(x))
  expect_true(any(grepl(paste0("probe = ", deparse(probe_file)), script, fixed = TRUE)))
  expect_true(any(grepl(paste0("wood = ", deparse(wood_file)), script, fixed = TRUE)))

  # With overrides, the file is loaded with them.
  x <- sapflow(velocity = make_velocity(),
               wood = load_wood_properties(wood_file, tree_overrides = list(dbh = 30)))
  expect_true(any(grepl(paste0("wood = load_wood_properties(", deparse(wood_file),
                               ", tree_overrides = list(dbh = 30))"),
                        write_script(x), fixed = TRUE)))
})

test_that("hardcoded defaults are not written as a file path", {
  probe <- load_probe_config("symmetrical")
  probe$yaml_source <- "hardcoded_defaults"

  # Loaded by name, the call is written.
  x <- sapflow(velocity = make_velocity(), probe = probe)
  script <- unclass(write_script(x))
  expect_true(any(grepl('probe = load_probe_config("symmetrical")', script, fixed = TRUE)))
  expect_false(any(grepl("hardcoded_defaults", script)))

  # With no call recorded, it is noted as built in code.
  probe$source_call <- NULL
  x <- sapflow(velocity = make_velocity(), probe = probe)
  expect_warning(script <- unclass(write_script(x)), "built in code")
  expect_false(any(grepl("hardcoded_defaults", script)))
  expect_true(any(grepl("probe = NULL", script, fixed = TRUE)))
})
