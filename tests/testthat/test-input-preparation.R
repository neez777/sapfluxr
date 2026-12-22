# Preparing imported data before sapflow(): clock offset, drift, trimming,
# and the availability timeline, on the outputs of the new readers. The steps
# must reach the written script, or a trimmed analysis could not be rerun.

import_fixture <- function(name) test_path("fixtures", "import", name)
perth_site <- list(latitude = -31.95, longitude = 115.86, tz = "Etc/GMT-8")

test_that("preparation steps are chained onto the reader's call", {
  v <- read_velocity(import_fixture("sfm1_device.csv")) |>
    apply_clock_offset(utc_offset = 8, tz = "Etc/GMT-8") |>
    trim_to_days(from = "2028-07-15", to = "2028-07-16", tz = "Etc/GMT-8")

  call <- attr(v, "sapfluxr_call")
  expect_identical(as.character(call[[1]]), "trim_to_days")
  expect_identical(as.character(call[[2]][[1]]), "apply_clock_offset")
  expect_identical(as.character(call[[2]][[2]][[1]]), "read_velocity")
  expect_equal(eval(call), v)
  expect_equal(unique(as.Date(v$datetime, tz = "Etc/GMT-8")),
               as.Date(c("2028-07-15", "2028-07-16")))
  expect_equal(attr(v, "sapfluxr_device")$source, "ict_sfm1")
})

test_that("write_script writes the import, preparation and sapflow lines", {
  v <- read_velocity(import_fixture("sfm1_device.csv")) |>
    apply_clock_offset(utc_offset = 8, tz = "Etc/GMT-8") |>
    trim_to_days(dates = as.Date(c("2028-07-15", "2028-07-16")), tz = "Etc/GMT-8")
  w <- read_weather(import_fixture("weather_bom_dayfirst.csv")) |>
    apply_clock_offset(utc_offset = 8, tz = "Etc/GMT-8")
  x <- sapflow(velocity = v, weather = w, site = perth_site)
  script <- as.character(write_script(x))

  start <- grep("^velocity <- read_velocity\\(", script)
  expect_length(start, 1)
  # The reader, then each preparation step, in one pipe.
  expect_match(one_line(script[start:length(script)]), paste0(
    "^velocity <- read_velocity\\([^)]*\\) \\|> ",
    "apply_clock_offset\\(utc_offset = 8, tz = \"Etc/GMT-8\"\\) \\|> ",
    "trim_to_days\\(dates = as.Date\\(c\\(\"2028-07-15\", \"2028-07-16\"\\)\\)"
  ))
  expect_true(any(grepl("^weather <- read_weather\\(", script)))

  # the written script rebuilds the same object
  env <- new.env()
  eval(parse(text = script), envir = env)
  expect_equal(velocity(env$x), velocity(x))
  expect_equal(env$x$weather, x$weather)
})

test_that("runs of consecutive days are written as seq()", {
  days <- as.Date(c("2024-11-01", "2024-11-02", "2024-11-03", "2024-11-07", "2024-11-09",
                    "2024-11-10"))
  code <- paste(deparse(dates_call(days)), collapse = "")
  expect_match(code, "seq(as.Date(\"2024-11-01\"), as.Date(\"2024-11-03\"), by = \"day\")",
               fixed = TRUE)
  expect_equal(eval(dates_call(days)), days)
  expect_equal(eval(dates_call(days[1])), days[1])
})

test_that("fix_clock_drift and trimming are recorded for raw heat pulse data", {
  hp <- read_heat_pulse(import_fixture("sft_7mm_8pulses.csv")) |>
    fix_clock_drift(observed_device_time = as.POSIXct("2013-07-09 04:00:00", tz = "UTC"),
                    observed_actual_time = as.POSIXct("2013-07-09 03:59:00", tz = "UTC")) |>
    trim_to_days(dates = as.Date("2013-07-09"))
  call <- attr(hp, "sapfluxr_call")
  expect_identical(as.character(call[[2]][[1]]), "fix_clock_drift")
  expect_equal(eval(call)$diagnostics, hp$diagnostics)
})

test_that("data not read with a sapfluxr reader are trimmed without a call", {
  d <- data.frame(datetime = as.POSIXct("2024-11-01", tz = "UTC") + 3600 * (0:47), v = 1)
  expect_null(attr(trim_to_days(d, from = "2024-11-02", tz = "UTC"), "sapfluxr_call"))
})

test_that("a list of units is trimmed unit by unit, each keeping its call", {
  e <- read_velocity(import_fixture("edaphic_synthetic.dat"))
  t <- trim_to_days(e, from = "2026-01-11", to = "2026-01-11")
  expect_named(t, c("a", "b"))
  expect_equal(unique(as.Date(t$b$datetime, tz = "UTC")), as.Date("2026-01-11"))
  expect_equal(eval(attr(t$a, "sapfluxr_call")), t$a)
})

test_that("the availability timeline shows one row set per series and unit", {
  av <- summarise_data_availability(
    list(dendro = read_series(import_fixture("dendro_tomst_long.csv")),
         velocity = read_velocity(import_fixture("edaphic_synthetic.dat")),
         weather = read_weather(import_fixture("weather_bom_dayfirst.csv"))),
    tz = "UTC")

  expect_setequal(unique(av$source), c("dendro: tree_a", "dendro: tree_b", "velocity: a",
                                       "velocity: b", "weather"))
  vel <- av[av$source == "velocity: a", ]
  expect_equal(unique(vel$interval_min), 15)
  # a full synthetic day has every pulse
  expect_equal(vel$completeness[vel$date == as.Date("2026-01-11")], 100)
})
