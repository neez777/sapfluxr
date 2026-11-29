# Dendrometer and soil moisture importers (TOMST layouts and generic CSV).

test_that("a combined TOMST export is read into tidy long form", {
  f <- make_tomst_combined(days = 4, series = c("t1", "t2"))
  x <- read_dendrometer_data(f)

  expect_s3_class(x, "logger_series")
  expect_identical(names(x), c("datetime", "series", "value_raw", "temp_c"))
  expect_equal(nrow(x), 2 * 4 * 96)
  expect_setequal(unique(x$series), c("t1", "t2"))
  expect_s3_class(x$datetime, "POSIXct")
  expect_identical(attr(x$datetime, "tzone"), "UTC")

  expect_identical(attr(x, "variable"), "dendrometer")
  expect_identical(attr(x, "units"), "raw")
  expect_identical(attr(x, "default_clock"), "UTC")
  expect_identical(attr(x, "format"), "tomst_combined")
})

test_that("times come from the UTC column, not the local column that loses midnight", {
  f <- make_tomst_combined(days = 4, series = "t1")
  x <- read_dendrometer_data(f)
  expect_equal(as.numeric(x$datetime[1]),
               as.numeric(as.POSIXct("2024-07-11 07:30:00", tz = "UTC")))
  expect_false(anyNA(x$datetime))
  steps <- as.numeric(diff(x$datetime), units = "mins")
  expect_true(all(steps == 15))
})

test_that("the -200 no-sensor value is not read as a temperature", {
  f <- make_tomst_combined(series = "t1")
  x <- read_dendrometer_data(f)
  expect_false(any(x$temp_c == -200, na.rm = TRUE))
  expect_gt(min(x$temp_c, na.rm = TRUE), 10)
})

test_that("readings are the raw V7 values", {
  f <- make_tomst_combined(series = "t1")
  x <- read_dendrometer_data(f)
  raw <- utils::read.csv(f)
  expect_equal(x$value_raw, raw$V7)
})

test_that("a raw TOMST download uses semicolons, decimal commas and the file name", {
  f <- make_tomst_raw(n = 192)
  x <- read_dendrometer_data(f)
  expect_identical(attr(x, "format"), "tomst_raw")
  expect_equal(nrow(x), 192)
  expect_identical(unique(x$series), tools::file_path_sans_ext(basename(f)))
  expect_equal(x$value_raw[1:3], c(1501, 1502, 1503))
  expect_true(all(x$temp_c > 14 & x$temp_c < 26))
  expect_identical(read_dendrometer_data(f, series_name = "tree7")$series[1], "tree7")
})

test_that("a generic CSV is mapped by detected or named columns", {
  t <- format(seq(as.POSIXct("2024-07-11 00:00:00", tz = "UTC"), by = "30 min", length.out = 96),
              "%Y-%m-%d %H:%M:%S")
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(Date_Time = t, `Stem diameter (um)` = seq(500, 595),
                              `Temp C` = 18, check.names = FALSE), f, row.names = FALSE)
  x <- read_dendrometer_data(f, series_name = "oak")
  expect_identical(attr(x, "format"), "csv")
  expect_identical(attr(x, "default_clock"), "local")
  expect_equal(x$value_raw[1:2], c(500, 501))
  expect_equal(unique(x$temp_c), 18)
  expect_identical(unique(x$series), "oak")

  y <- read_dendrometer_data(f, value_col = "Stem diameter (um)", temperature_col = "Temp C")
  expect_equal(y$value_raw, x$value_raw)
})

test_that("soil moisture uses the same reader and its own variable name", {
  f <- make_tomst_combined(series = "plot1")
  x <- read_soil_moisture_data(f)
  expect_identical(attr(x, "variable"), "soil_moisture")
  expect_s3_class(x, "logger_series")

  t <- format(seq(as.POSIXct("2024-07-11", tz = "UTC"), by = "1 hour", length.out = 24),
              "%Y-%m-%d %H:%M:%S")
  g <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(datetime = t, VWC = seq(0.1, 0.33, length.out = 24)), g,
                   row.names = FALSE)
  expect_equal(read_soil_moisture_data(g)$value_raw[24], 0.33)
})

test_that("importers fail clearly on bad input", {
  expect_error(read_dendrometer_data("nope.csv"), "not found")
  f <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(Date_Time = "2024-07-11 00:00:00", other = 1), f, row.names = FALSE)
  expect_error(read_dendrometer_data(f), "value column")
  expect_error(read_dendrometer_data(f, value_col = "missing"), "not found in the file")
})

test_that("summarise_logger_series describes each series", {
  f <- make_tomst_combined(days = 4, series = c("t1", "t2"))
  s <- summarise_logger_series(read_dendrometer_data(f))
  expect_equal(nrow(s), 2)
  expect_identical(s$series, c("t1", "t2"))
  expect_equal(s$n, c(384, 384))
  expect_equal(s$interval_min, c(15, 15))
  expect_true(all(s$has_temperature))
  expect_error(summarise_logger_series(data.frame()), "logger_series")
})

test_that("select_series keeps the class and attributes", {
  x <- read_dendrometer_data(make_tomst_combined(series = c("t1", "t2")))
  y <- select_series(x, "t2")
  expect_s3_class(y, "logger_series")
  expect_identical(unique(y$series), "t2")
  expect_identical(attr(y, "variable"), "dendrometer")
  expect_error(select_series(x, "zzz"), "not found")
})

test_that("a logger series moves to the analysis zone with apply_clock_offset", {
  x <- select_series(read_dendrometer_data(make_tomst_combined(series = c("t1", "t2"))), "t1")
  y <- apply_clock_offset(x, utc_offset = 0, tz = "Australia/Perth")
  expect_s3_class(y, "logger_series")
  expect_identical(format(y$datetime[1], "%H:%M"), "15:30")
  expect_equal(attr(y, "clock_offset"), 0)
})
