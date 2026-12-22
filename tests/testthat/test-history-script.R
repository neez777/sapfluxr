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

# A script's lines but the one attaching the package, for tests run on the source.
without_library <- function(script) {
  lines <- unclass(script)
  lines[lines != "library(sapfluxr)"]
}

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
  # Every recorded setting is written, defaults included.
  expect_true('  find_zero_flow(approach = "stable", sources = c("velocity", "soil")) |>'
              %in% script)
  expect_identical(utils::tail(unclass(script), 1), '  correct_spacing(model = "gradient")')

  # Written to a file, the settings go next to it.
  path <- tempfile(fileext = ".R")
  settings <- sub("\\.R$", "_settings.yaml", path)
  on.exit(unlink(c(path, settings)))
  written <- write_script(x, file = path)
  expect_identical(readLines(path), unclass(written))
  expect_true(file.exists(settings))
  expect_true(any(grepl(paste0('config = "', basename(settings), '"'), readLines(path),
                        fixed = TRUE)))
  expect_identical(yaml::read_yaml(settings), x$config)
  expect_output(print(script), "library\\(sapfluxr\\)")
})

test_that("write_script() marks data that was not imported by sapfluxr", {
  x <- make_sapflow()
  script <- write_script(x)
  expect_true(any(grepl("^# velocity <- \\.\\.\\.", script)))
  # Every setting given to sapflow() is written.
  expect_true(any(grepl("tree_id = \"test\"", script)))
  expect_true(any(grepl('tree_id = "tree"', write_script(sapflow(velocity = make_velocity())),
                        fixed = TRUE)))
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

  code <- without_library(write_script(x))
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

test_that("every recorded argument is written except NULL", {
  args <- list(tree_id = "tree", probe = "symmetrical", wood = NULL)
  expect_identical(sapfluxr:::recorded_args(args),
                   list(tree_id = "tree", probe = "symmetrical"))
  expect_identical(sapfluxr:::recorded_args(list()), list())
})

# Probe and wood objects in scripts ------------------------------------------

# Runs a written script and returns the object it builds.
rerun_script <- function(x) {
  code <- without_library(write_script(x))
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

  script <- one_line(write_script(x))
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

  script <- one_line(write_script(x))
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
  expect_true(grepl("probe = NULL, wood = NULL", one_line(script), fixed = TRUE))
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
                        one_line(write_script(x)), fixed = TRUE)))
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

# Pinned settings and check_settings() ---------------------------------------

# Replaces the package defaults for the rest of the calling test.
local_changed_defaults <- function(change, env = parent.frame()) {
  cache <- sapfluxr:::.sapfluxr_cache
  old <- sapfluxr:::config_defaults()
  cache$config_defaults <- change(old)
  withr::defer(cache$config_defaults <- old, envir = env)
}

test_that("a printed script lists only the settings that differ from the defaults", {
  x <- sapflow(velocity = make_velocity(),
               config = list(hrm = list(averaging = "ratio_of_means"),
                             gap_filling = list(max_gap_readings = 2)))
  script <- unclass(write_script(x))
  expect_true(any(grepl(
    'config = list(hrm = list(averaging = "ratio_of_means"), gap_filling = list(max_gap_readings = 2))',
    one_line(script), fixed = TRUE)))
  expect_true(any(grepl("^# config: the settings that differ", script)))
  expect_true(any(grepl('^check_settings\\(version = "[0-9.]+", defaults = "[0-9a-f]{8}"\\)$',
                        script)))

  # Nothing changed, nothing listed.
  expect_false(any(grepl("config =", write_script(sapflow(velocity = make_velocity())))))

  expect_identical(
    sapfluxr:::settings_changes(list(a = list(b = 1, c = 2), d = "x"),
                                list(a = list(b = 1, c = 3), d = "x")),
    list(a = list(c = 2))
  )
})

test_that("a script with a settings file reruns with the settings it was written with", {
  dir <- withr::local_tempdir()
  vh <- make_velocity()
  data_path <- file.path(dir, "vh.rds")
  saveRDS(vh, data_path)
  attr(vh, "sapfluxr_call") <- call("readRDS", "vh.rds")
  x <- sapflow(velocity = vh) |> fill_gaps()
  write_script(x, file = file.path(dir, "tree.R"))
  expect_true(file.exists(file.path(dir, "tree_settings.yaml")))
  script <- readLines(file.path(dir, "tree.R"))
  expect_true(any(grepl('settings_file = "tree_settings.yaml"', script, fixed = TRUE)))

  # The defaults change after the script was written: a new default gap
  # length, and a new setting the file doesn't have.
  local_changed_defaults(function(d) {
    d$gap_filling$max_gap_readings <- 3L
    d$hrm$new_setting <- 1
    d
  })
  withr::local_dir(dir)
  env <- new.env(parent = asNamespace("sapfluxr"))
  expect_warning(
    eval(parse(text = without_library(script)), envir = env),
    "default settings have changed.*taken from the installed defaults: hrm.new_setting"
  )
  # The pinned value is used, not the new default.
  expect_identical(env$x$config$gap_filling$max_gap_readings,
                   x$config$gap_filling$max_gap_readings)
  expect_identical(velocity(env$x), velocity(x))
})

test_that("check_settings() warns about another version or changed defaults", {
  version <- as.character(utils::packageVersion("sapfluxr"))
  hash <- sapfluxr:::settings_hash(sapfluxr:::config_defaults())
  expect_silent(ok <- check_settings(version, hash))
  expect_true(ok)

  expect_warning(ok <- check_settings("0.9.3", hash),
                 paste0("written for sapfluxr 0.9.3, and ", version, " is installed"),
                 fixed = TRUE)
  expect_false(ok)
  expect_warning(check_settings(version, "00000000"), "default settings have changed")

  # The settings file names what is missing and what is no longer used.
  path <- withr::local_tempfile(fileext = ".yaml")
  pinned <- sapfluxr:::config_defaults()
  pinned$baseline$method <- NULL
  pinned$retired <- list(a = 1)
  yaml::write_yaml(pinned, path)
  expect_warning(check_settings(version, "00000000", settings_file = path),
                 "taken from the installed defaults: baseline.method; .*no longer used: retired")

  expect_error(check_settings(1, hash), "version")
  expect_error(check_settings(version, NA_character_), "checksum")
})

test_that("the checksum is the same for the same settings", {
  a <- sapfluxr:::settings_hash(list(x = 0.1, y = list(z = "a")))
  expect_match(a, "^[0-9a-f]{8}$")
  expect_identical(sapfluxr:::settings_hash(list(x = 0.1, y = list(z = "a"))), a)
  expect_false(identical(sapfluxr:::settings_hash(list(x = 0.2, y = list(z = "a"))), a))
  expect_identical(steps(sapflow(velocity = make_velocity()))$step, "sapflow")
  expect_identical(sapflow(velocity = make_velocity())$history[[1]]$defaults,
                   sapfluxr:::settings_hash(sapfluxr:::config_defaults()))
})

test_that("settings read during a step come from the object, not the package", {
  # The short baseline window used by mean_3s.
  traces <- data.frame(do = c(1, 1, 1, 2, 2, 2), di = 1, uo = 1, ui = 1)
  three <- sapfluxr:::calculate_baseline(traces, 6, "mean_3s", sampling_interval = 1,
                                         short_window_seconds = 3)
  six <- sapfluxr:::calculate_baseline(traces, 6, "mean_3s", sampling_interval = 1,
                                       short_window_seconds = 6)
  expect_equal(three$do, 2)
  expect_equal(six$do, 1.5)
  hp <- data.frame(datetime = as.POSIXct("2024-10-03", tz = "UTC") + 0:1,
                   pulse_id = 1L, do = 1, di = 1, uo = 1, ui = 1)
  x <- sapflow(pulses = hp, config = list(baseline = list(short_window_seconds = 5)))
  expect_equal(sapfluxr:::trace_settings(x)$short_window, 5)

  # The Becker and Edwards coefficients.
  wood <- load_wood_properties(system.file("extdata", "Sample_Wood_Config.yml",
                                           package = "sapfluxr"))
  vh <- make_velocity()
  vh$prepulse_temp_c <- 20
  default <- flux(calc_flux_density(sapflow(velocity = vh, wood = wood),
                                    temperature = "static", temperature_c = 20), "density")
  changed <- flux(calc_flux_density(
    sapflow(velocity = vh, wood = wood,
            config = list(becker_edwards = list(a0 = 0.5))),
    temperature = "static", temperature_c = 20), "density")
  expect_false(isTRUE(all.equal(changed$jv_cm3_cm2_hr, default$jv_cm3_cm2_hr)))
})

# Settings used, changed settings and layout ----------------------------------

test_that("a script shows the settings each step used", {
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  pulses <- saved_pulses(path)
  x <- sapflow(pulses = pulses, probe = "symmetrical", wood = "generic_sw",
               tree_id = "demo",
               config = list(hrm = list(averaging = "ratio_of_means"),
                             quality_calculation = list(max_change_cm_hr = 6))) |>
    calc_velocity(methods = "HRM") |>
    flag_quality()
  script <- one_line(write_script(x))
  expect_match(script, paste0(
    'calc_velocity(methods = "HRM", baseline = "mean_30s", ',
    'hrm_averaging = "ratio_of_means", hrm_timing = "pulse_end", smoothing = "none")'
  ), fixed = TRUE)
  expect_match(script, "outlier_window = 5, outlier_threshold = 3, max_change = 6",
               fixed = TRUE)
  # Only settings the step used: no smoothing window, no cross-sensor limit.
  expect_no_match(script, "sg_window")
  expect_no_match(script, "cross_sensor_threshold")

  # steps() says the same, and the history keeps what was given.
  expect_match(steps(x)$arguments[2], 'hrm_averaging = "ratio_of_means"', fixed = TRUE)
  expect_null(x$history[[2]]$args$hrm_averaging)

  y <- rerun_script(x)
  expect_identical(velocity(y), velocity(x))
})

test_that("used_args() fills only the settings a step used", {
  used <- function(x, step, args) {
    sapfluxr:::used_args(x, list(step = step, args = args))
  }
  x <- make_sapflow()
  spacing <- list(model = "segment", math = "burgess", measurement_time = NULL,
                  segment_percentile = NULL)
  expect_equal(used(x, "correct_spacing", spacing)$measurement_time, 80)
  expect_equal(used(x, "correct_spacing", spacing)$segment_percentile, 0)
  spacing$model <- "gradient"
  spacing$math <- "linear"
  expect_null(used(x, "correct_spacing", spacing)$measurement_time)
  expect_null(used(x, "correct_spacing", spacing)$segment_percentile)

  # Zero-flow criteria for the sources used, with the ones given kept.
  zero <- list(approach = "stable", sources = c("velocity", "vpd"), penalty = NULL,
               criteria = list(velocity = list(mean_max = 1)), min_n_points = NULL)
  filled <- used(x, "find_zero_flow", zero)
  expect_equal(filled$criteria, list(velocity = list(mean_max = 1, sd_max = 0.5),
                                     vpd = list(mean_max = 0.2, sd_max = 0.1)))
  expect_equal(filled$min_n_points, 4)
  expect_null(filled$penalty)
  # A limit taken away stays away.
  zero$criteria <- list(velocity = list(sd_max = NULL))
  expect_identical(used(x, "find_zero_flow", zero)$criteria, zero$criteria)

  # A given threshold needs no regression.
  cal <- list(threshold = NULL, regression = NULL, fit = NULL)
  expect_identical(used(x, "calibrate_methods", cal)$regression, "segmented")
  cal$threshold <- 10
  expect_null(used(x, "calibrate_methods", cal)$regression)

  # Velocities from a logger have no baseline.
  expect_null(used(x, "calc_velocity", list(methods = "HRM", baseline = NULL))$baseline)

  # The calibration windows of the methods fitted.
  x$calibration <- list(fits = data.frame(sensor_position = c("outer", "inner"),
                                          method = "MHR_SG"))
  expect_identical(used(x, "calibrate_methods", list(window = NULL))$window,
                   list(MHR_SG = c("0.3", "threshold")))
  one <- used(x, "calibrate_methods",
              list(window = list(outer_MHR_SG = c(0.1, 1))))$window
  expect_identical(names(one), c("outer_MHR_SG", "MHR_SG"))
  expect_identical(used(x, "calibrate_methods", list(window = c(0, 1)))$window, c(0, 1))
})

test_that("a saved script lists the settings changed from the defaults", {
  dir <- withr::local_tempdir()
  x <- sapflow(velocity = make_velocity(),
               config = list(hrm = list(averaging = "ratio_of_means"),
                             gap_filling = list(max_gap_readings = 2)))
  script <- unclass(write_script(x, file = file.path(dir, "tree.R")))
  expect_true(any(grepl("^# Settings changed from the defaults of sapfluxr", script)))
  expect_true(paste0('#   hrm.averaging = "ratio_of_means"  ',
                     '(default "mean_of_ratios")') %in% script)
  expect_true("#   gap_filling.max_gap_readings = 2  (default 1)" %in% script)

  script <- unclass(write_script(sapflow(velocity = make_velocity()),
                                 file = file.path(dir, "tree.R")))
  expect_true(any(grepl("^# Every setting in that file is the default of sapfluxr", script)))
})

test_that("long calls are wrapped without changing them", {
  wrap <- sapfluxr:::wrap_call
  same <- function(code, ...) {
    lines <- wrap(code, ...)
    expect_identical(parse(text = lines, keep.source = FALSE)[[1]],
                     parse(text = code, keep.source = FALSE)[[1]])
    lines
  }
  expect_identical(wrap("f(a = 1)"), "f(a = 1)")
  expect_identical(wrap("f(a = 1)", indent = 2L), "  f(a = 1)")
  expect_identical(
    same('f(first = "one, (two", second = g(x = 1, y = "a \\" b"), third = 3)', width = 30L),
    c("f(", '  first = "one, (two",', "  second = g(", "    x = 1,", '    y = "a \\" b"', "  ),",
      "  third = 3", ")")
  )
  # Values in c() are packed, several to a line.
  dates <- paste0("c(", paste0('"2024-11-', 10:29, '"', collapse = ", "), ")")
  lines <- same(dates)
  expect_true(all(nchar(lines) <= 90))
  expect_lt(length(lines), 8)
  same(paste0("tibble::tibble(`odd name` = c(1, 2), x = list(a = 'b)', d = NULL), ",
              "note = \"\u00b0C, (a)\", other = NULL)"), width = 20L)
  # Text that can't be wrapped is left alone.
  long <- paste0('"', strrep("a = f(b, ", 20), '"')
  expect_identical(wrap(long), long)
  expect_identical(sapfluxr:::split_arguments(""), character(0))
  expect_identical(sapfluxr:::split_arguments("a = 1, b = c(1, 2), '(,'"),
                   c("a = 1", "b = c(1, 2)", "'(,'"))
})
