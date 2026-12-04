# Readers: read_weather(), read_series(), read_heat_pulse().
#
# Fixtures in fixtures/import/ are synthetic, built by
# data-raw/synthetic_examples.R (weather, dendrometer, SFM1 and the 7 mm vine
# Sap Flow Tool layout) and data-raw/synthetic_toa5.R (Edaphic TOA5). They copy
# the real export layouts; no values come from field measurements.

import_fixture <- function(name) test_path("fixtures", "import", name)

# A small Campbell TOA5 file laid out like the Edaphic CR350 export: one probe
# and the weather and soil columns, with made-up values. RH is logged as a
# fraction, as in the real export.
write_synthetic_toa5 <- function(path, n = 6) {
  stamps <- format(as.POSIXct("2026-10-31 09:45:00", tz = "UTC") + (seq_len(n) - 1) * 900,
                   "%Y-%m-%d %H:%M:%S")
  q <- function(x) paste0('"', x, '"', collapse = ",")
  rows <- vapply(seq_len(n), function(i) {
    paste(paste0('"', stamps[i], '"'), i - 1, 13.4, 0.07, 1.4 + i / 10, 0.12, 95 + i,
          400 + 10 * i, 0, 1.3, 20 + i / 2, 1.5, 98.1, 0.50 + i / 100, 0.6 + i / 20,
          0.21 + i / 1000, 18.5, sep = ",")
  }, "")
  writeLines(c(
    q(c("TOA5", "Synthetic", "CR350", "0000", "CR350.Std.01.00", "CPU:synthetic.CRB", "1", "Main_Data")),
    q(c("TIMESTAMP", "RECORD", "Batt_volt", "TotalSapFlow_a", "SFD_Outer_a", "Alpha_Outer_a",
        "Tmax_Outer_a", "Solar", "Precipitation", "WindSpeed", "AirTemp", "Vapor_Pressure",
        "AtmPressure", "RelHumidity", "VPD", "Soil_Water", "Soil_Temp")),
    q(c("TS", "RN", "", "L/hr", "cm/hr", "", "secs", "W/m\u00b2", "mm", "m/s", "\u00b0C", "kPa",
        "kPa", "RH", "kPa", "m^3/m^3", "Deg_C")),
    q(c("", "", rep("Smp", 15))),
    rows
  ), path, useBytes = TRUE)
  path
}

# --- read_weather ------------------------------------------------------------

test_that("read_weather reads a BOM, day-first station file", {
  w <- read_weather(import_fixture("weather_bom_dayfirst.csv"))

  expect_s3_class(w, "tbl_df")
  expect_named(w, c("datetime", "air_temp_c", "relative_humidity", "pressure_kpa"))
  expect_equal(nrow(w), 432)
  # 3/08/2026 is 3 August, not 8 March
  expect_equal(w$datetime[1], as.POSIXct("2026-08-03 13:40:00", tz = "UTC"))
  expect_true(all(diff(as.numeric(w$datetime)) == 600))
  expect_true(all(w$pressure_kpa > 95 & w$pressure_kpa < 110))
  expect_true(all(w$relative_humidity <= 100))
  expect_equal(attr(w, "column_mapping")[["datetime"]], "Date_Time")
})

test_that("read_weather records a call that reproduces the import", {
  f <- import_fixture("weather_bom_dayfirst.csv")
  w <- read_weather(f, tz = "Australia/Perth")
  call <- attr(w, "sapfluxr_call")

  expect_true(is.call(call))
  expect_identical(as.character(call[[1]]), "read_weather")
  expect_equal(eval(call), w)
  expect_equal(attr(w$datetime, "tzone"), "Australia/Perth")
})

test_that("read_weather honours col_map and reports unknown columns", {
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("when,temp_inside,temp_outside,humid",
               "2026-08-02 00:00:00,21.0,9.5,0.81",
               "2026-08-02 00:10:00,21.1,9.4,0.83"), f)

  w <- read_weather(f, col_map = c(datetime = "when", air_temp_c = "temp_outside",
                                   relative_humidity = "humid"))
  expect_equal(w$air_temp_c, c(9.5, 9.4))
  # fractional RH is converted to per cent
  expect_equal(w$relative_humidity, c(81, 83))

  expect_error(read_weather(f, col_map = c(datetime = "when", air_temp_c = "outside")),
               "not found in file")
  expect_error(read_weather(f, col_map = c("when")), "named character vector")
})

test_that("read_weather converts pressure logged in hPa", {
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("Date_Time,Air Temperature_C,Atmospheric Pressure_hPa",
               "2/08/2026 00:00,9.5,1013.2", "2/08/2026 00:10,9.4,1013.0"), f)
  w <- read_weather(f)
  expect_equal(w$pressure_kpa, c(101.32, 101.30))
})

test_that("read_weather reads the weather columns of an Edaphic TOA5 file", {
  f <- write_synthetic_toa5(withr::local_tempfile(fileext = ".dat"))
  w <- read_weather(f, preset = "implexx_toa5_weather")

  expect_named(w, c("datetime", "air_temp_c", "relative_humidity", "pressure_kpa",
                    "vpd_kpa", "wind_speed_m_s", "solar_w_m2", "rain_mm"))
  expect_equal(nrow(w), 6)
  expect_equal(w$datetime[2], as.POSIXct("2026-10-31 10:00:00", tz = "UTC"))
  expect_equal(w$relative_humidity[1], 51)
  expect_equal(w$air_temp_c[1], 20.5)
  # sap flow columns are not picked up as weather
  expect_false(any(grepl("sfd|alpha|tmax", names(w), ignore.case = TRUE)))
})

# --- read_series -------------------------------------------------------------

test_that("read_series reads a combined TOMST dendrometer export", {
  d <- read_series(import_fixture("dendro_tomst_long.csv"))

  expect_named(d, c("datetime", "series", "variable", "value", "unit"))
  expect_setequal(unique(d$series), c("tree_a", "tree_b"))
  expect_true(all(d$variable == "dendrometer"))
  expect_true(all(d$unit == "um"))
  expect_type(d$value, "double")
  expect_false(anyNA(d$value))
  steps <- tapply(as.numeric(d$datetime), d$series, function(t) unique(diff(t)))
  expect_true(all(unlist(steps) == 900))
  expect_identical(attr(d, "default_clock"), "UTC")

  one <- read_series(import_fixture("dendro_tomst_long.csv"), series = "tree_b")
  expect_equal(unique(one$series), "tree_b")
  expect_identical(as.character(attr(one, "sapfluxr_call")[[1]]), "read_series")
  expect_error(read_series(import_fixture("dendro_tomst_long.csv"), series = "e9"),
               "Available series: tree_a, tree_b")
})

test_that("read_series maps a generic long file with col_map", {
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("plant;stamp;radius_um",
               "v1;02/08/2026 00:00;512.4", "v1;02/08/2026 00:15;512.9",
               "v2;02/08/2026 00:00;300.1"), f)
  d <- read_series(f, col_map = c(datetime = "stamp", series = "plant", value = "radius_um"))

  expect_equal(d$series, c("v1", "v1", "v2"))
  expect_equal(d$value, c(512.4, 512.9, 300.1))
  expect_equal(d$datetime[2], as.POSIXct("2026-08-02 00:15:00", tz = "UTC"))
  # radius_um is recognised as the value column without a map
  auto <- read_series(f, col_map = c(datetime = "stamp", series = "plant"))
  expect_equal(auto$value, d$value)

  g <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("stamp,reading", "02/08/2026 00:00,512.4"), g)
  expect_error(read_series(g, col_map = c(datetime = "stamp")),
               "required column\\(s\\): value")
  expect_identical(attr(d, "default_clock"), "local")
})

test_that("read_series reads the soil columns of an Edaphic TOA5 file", {
  f <- write_synthetic_toa5(withr::local_tempfile(fileext = ".dat"))
  s <- read_series(f, variable = "soil_moisture", preset = "implexx_toa5_soil")

  expect_equal(nrow(s), 6)
  expect_true(all(s$variable == "soil_moisture"))
  expect_true(all(s$series == "soil"))
  expect_true(all(s$unit == "m3/m3"))
  expect_equal(s$value[1], 0.211)
})

# --- read_heat_pulse ---------------------------------------------------------

test_that("read_heat_pulse reads a Sap Flow Tool export of raw temperatures", {
  hp <- read_heat_pulse(import_fixture("sft_7mm_8pulses.csv"))

  expect_s3_class(hp, "heat_pulse_data")
  m <- hp$measurements
  expect_true(all(c("datetime", "pulse_id", "do", "di", "uo", "ui") %in% names(m)))
  expect_equal(length(unique(m$pulse_id)), 8)
  expect_equal(nrow(m), 8 * 434)
  # temperatures, never ratios
  expect_true(all(m$do > 0 & m$do < 40, na.rm = TRUE))
  # wall-clock time kept, labelled with `tz`
  expect_equal(m$datetime[1], as.POSIXct("2013-07-09 00:00:07", tz = "UTC"))
  expect_equal(attr(m$datetime, "tzone"), "UTC")
  perth <- read_heat_pulse(import_fixture("sft_7mm_8pulses.csv"), tz = "Australia/Perth")
  expect_equal(format(perth$measurements$datetime[1], "%Y-%m-%d %H:%M:%S %Z"),
               "2013-07-09 00:00:07 AWST")
  expect_identical(as.character(attr(hp, "sapfluxr_call")[[1]]), "read_heat_pulse")
})

test_that("read_heat_pulse splits a generic CSV into pulses at time gaps", {
  f <- withr::local_tempfile(fileext = ".csv")
  t0 <- as.POSIXct("2026-08-02 12:00:00", tz = "UTC")
  stamps <- format(c(t0 + 0:99, t0 + 1800 + 0:99), "%Y-%m-%d %H:%M:%S")
  writeLines(c("time,OD,ID,OU,IU",
               paste(stamps, 20.1, 20.0, 20.1, 20.0, sep = ",")), f)
  cm <- c(datetime = "time", do = "OD", di = "ID", uo = "OU", ui = "IU")

  hp <- read_heat_pulse(f, col_map = cm)
  expect_s3_class(hp, "heat_pulse_data")
  expect_equal(as.vector(table(hp$measurements$pulse_id)), c(100, 100))
  expect_equal(hp$diagnostics$datetime, c(t0, t0 + 1800))
  expect_equal(hp$metadata$format, "generic_csv")

  expect_error(read_heat_pulse(f, col_map = cm[1:4]), "missing required target")
  expect_error(read_heat_pulse(f, col_map = c(cm[1:4], ui = "IUX")), "not found in file")
})

test_that("read_heat_pulse uses a mapped pulse_id column", {
  f <- withr::local_tempfile(fileext = ".csv")
  stamps <- format(as.POSIXct("2026-08-02 12:00:00", tz = "UTC") + 0:5, "%Y-%m-%d %H:%M:%S")
  writeLines(c("time,pulse,OD,ID,OU,IU",
               paste(stamps, rep(c("p1", "p2"), each = 3), 20, 20, 20, 20, sep = ",")), f)
  hp <- read_heat_pulse(f, col_map = c(datetime = "time", pulse_id = "pulse", do = "OD",
                                       di = "ID", uo = "OU", ui = "IU"))
  expect_equal(hp$measurements$pulse_id, rep(1:2, each = 3))
})

# --- readers feed sapflow() and write_script() --------------------------------

test_that("reader calls become the import lines of the written script", {
  hp <- read_heat_pulse(import_fixture("sft_7mm_8pulses.csv"))
  w <- read_weather(import_fixture("weather_bom_dayfirst.csv"))
  x <- sapflow(pulses = hp, weather = w)
  script <- paste(write_script(x), collapse = "\n")

  expect_match(script, "read_heat_pulse(", fixed = TRUE)
  expect_match(script, "read_weather(", fixed = TRUE)
  expect_match(script, "sft_7mm_8pulses.csv", fixed = TRUE)
})

# --- Grant's full test files (local only) -------------------------------------

test_data_dir <- function() {
  d <- Sys.getenv("SAPFLUXR_TEST_DATA", "E:/R/project/test_data")
  testthat::skip_if_not(dir.exists(d), "Full test data not available")
  testthat::skip_on_cran()
  d
}

test_that("readers handle the full local test files", {
  d <- test_data_dir()

  w <- read_weather(file.path(d, "weather.csv"))
  expect_gt(nrow(w), 1000)
  expect_equal(as.numeric(stats::median(diff(w$datetime)), units = "mins"), 10)

  den <- read_series(file.path(d, "all_dendro_2024_2025.csv"))
  expect_gt(length(unique(den$series)), 1)

  ew <- read_weather(file.path(d, "edaphic_preprocessed.dat"), preset = "implexx_toa5_weather")
  expect_true(all(c("air_temp_c", "vpd_kpa", "wind_speed_m_s") %in% names(ew)))
  expect_true(all(ew$relative_humidity <= 100, na.rm = TRUE))
  expect_true(all(ew$relative_humidity > 1, na.rm = TRUE))

  es <- read_series(file.path(d, "edaphic_preprocessed.dat"), variable = "soil_moisture",
                    preset = "implexx_toa5_soil")
  expect_true(all(es$value >= 0 & es$value <= 1, na.rm = TRUE))

  vine <- read_heat_pulse(file.path(d, "ict_raw_7mm.csv"))
  expect_gt(length(unique(vine$measurements$pulse_id)), 8)
})

test_that("a pulse missing from a raw record gets a placeholder", {
  lines <- readLines(import_fixture("sft_7mm_8pulses.csv"))
  pulse4 <- 3 + 434 * 3 + seq_len(434)
  f <- withr::local_tempfile(fileext = ".csv")
  writeLines(lines[-pulse4], f)

  hp <- read_heat_pulse(f)
  expect_equal(length(unique(hp$measurements$pulse_id)), 7)

  # calc_velocity() finds the gap in any format and adds a flagged placeholder
  x <- sapflow(pulses = hp, probe = "symmetrical",
               site = list(latitude = -31.95, longitude = 115.86, tz = "UTC"))
  x <- suppressWarnings(calc_velocity(x, methods = "HRM", k = 0.0045, probe_spacing = 0.7))
  v <- velocity(x)
  gap <- v[v$flag_reason == "missing_pulse", ]
  expect_equal(nrow(gap), 2)
  expect_equal(unique(format(gap$datetime, "%H:%M")), "01:30")
  expect_true(all(is.na(gap$vh_raw_cm_hr)))
})

test_that("the ICT JSON reader marks missing pulses as it reads", {
  hp <- read_heat_pulse(system.file("extdata", "Sample_HeatPulse_Data.txt.gz",
                                    package = "sapfluxr"))
  expect_equal(hp$metadata$n_missing_pulses, 1)
  d <- hp$diagnostics
  expect_equal(sum(d$is_missing_pulse %in% TRUE), 1)
  expect_equal(d$pulse_id, seq_len(nrow(d)))
  expect_true(all(hp$measurements$pulse_id %in% d$pulse_id[!d$is_missing_pulse]))
})

test_that("compressed heat pulse files read the same as plain ones", {
  gz <- system.file("extdata", "Sample_HeatPulse_Data.txt.gz", package = "sapfluxr")
  plain <- withr::local_tempfile(fileext = ".txt")
  con <- gzfile(gz, "rb")
  writeBin(readBin(con, "raw", n = 5e7), plain)
  close(con)

  from_gz <- read_heat_pulse(gz)
  from_plain <- read_heat_pulse(plain)
  expect_identical(from_gz$measurements, from_plain$measurements)
  expect_identical(from_gz$diagnostics, from_plain$diagnostics)
  expect_identical(from_gz$metadata$file_name, "Sample_HeatPulse_Data.txt.gz")
  expect_identical(decompressed_copy(plain), plain)
})
