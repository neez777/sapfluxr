# Availability per source and trimming to whole local days.

hourly <- function(start, n, tz = "UTC") {
  seq(as.POSIXct(start, tz = tz), by = "1 hour", length.out = n)
}

test_that("availability counts readings per local day and shows gaps", {
  a <- data.frame(datetime = c(hourly("2024-11-01 00:00:00", 24),
                               hourly("2024-11-03 06:00:00", 18)))
  av <- summarise_data_availability(list(weather = a), tz = "UTC")

  expect_s3_class(av, "data_availability")
  expect_identical(names(av), c("source", "date", "n", "expected", "completeness", "interval_min"))
  expect_equal(av$date, as.Date(c("2024-11-01", "2024-11-02", "2024-11-03")))
  expect_equal(av$n, c(24, 0, 18))
  expect_equal(av$completeness, c(100, 0, 75))
  expect_equal(unique(av$interval_min), 60)
})

test_that("days are defined in the analysis zone, not the label", {
  # 22:00 to 23:59 UTC on 1 Nov is already 2 Nov in Perth
  a <- data.frame(datetime = hourly("2024-11-01 16:00:00", 24))
  utc <- summarise_data_availability(list(x = a), tz = "UTC")
  perth <- summarise_data_availability(list(x = a), tz = "Australia/Perth")
  expect_equal(utc$n, c(8, 16))
  expect_equal(perth$n, c(24))
  expect_equal(perth$date, as.Date("2024-11-02"))
})

test_that("each source type contributes its own notion of a reading", {
  vh <- read_velocity(make_sfm1_fixture()$path)
  dep <- select_deployment(vh, "SFM1TEST1_20240312")
  av_vh <- summarise_data_availability(list(sfm = dep), tz = "UTC")
  expect_equal(sum(av_vh$n), 48)

  ds <- read_dendrometer_data(make_tomst_combined(days = 3, series = "t1"))
  av_d <- summarise_data_availability(list(dendro = ds), tz = "UTC")
  expect_equal(sum(av_d$n), 3 * 96)

  hp <- sapfluxr::example_heat_pulse
  av_h <- summarise_data_availability(list(hp = hp))
  expect_equal(sum(av_h$n), sum(!hp$diagnostics$is_missing_pulse %in% TRUE))
})

test_that("NA-only readings do not count as availability", {
  w <- data.frame(datetime = hourly("2024-11-01 00:00:00", 48), t = c(rep(1, 24), rep(NA, 24)))
  av <- summarise_data_availability(list(w = w), tz = "UTC")
  # Coverage ends at the last valid reading, so the all-NA day is not listed
  expect_equal(av$n, 24)
  expect_equal(nrow(av), 1)
})

test_that("select_common_days finds days every source covers", {
  a <- data.frame(datetime = hourly("2024-11-01 00:00:00", 24 * 5))
  b <- data.frame(datetime = hourly("2024-11-03 00:00:00", 24 * 5))
  c1 <- data.frame(datetime = hourly("2024-11-01 00:00:00", 24 * 7))
  c1 <- c1[!(as.Date(c1$datetime) == as.Date("2024-11-04") & format(c1$datetime, "%H") > "11"), , drop = FALSE]
  av <- summarise_data_availability(list(a = a, b = b, c = c1), tz = "UTC")

  expect_equal(select_common_days(av), as.Date(c("2024-11-03", "2024-11-05")))
  expect_equal(select_common_days(av, min_completeness = 40), as.Date(c("2024-11-03", "2024-11-04", "2024-11-05")))
  expect_equal(select_common_days(av, sources = c("a", "c")),
               as.Date(c("2024-11-01", "2024-11-02", "2024-11-03", "2024-11-05")))
  expect_error(select_common_days(data.frame()), "summarise_data_availability")
})

test_that("trim_to_days keeps whole local days from a data frame and keeps attributes", {
  d <- data.frame(datetime = hourly("2024-11-01 06:00:00", 72), v = seq_len(72))
  attr(d, "tag") <- "kept"
  y <- trim_to_days(d, as.Date(c("2024-11-02", "2024-11-03")), tz = "UTC")
  expect_equal(nrow(y), 48)
  expect_equal(range(as.Date(y$datetime)), as.Date(c("2024-11-02", "2024-11-03")))
  expect_identical(attr(y, "tag"), "kept")
  expect_equal(attr(y, "trimmed_days"), as.Date(c("2024-11-02", "2024-11-03")))
  expect_error(trim_to_days(d, as.Date(character(0))), "at least one")
})

test_that("trim_to_days keeps one deployment's days and its reader call", {
  vh <- read_velocity(make_sfm1_fixture(long_deployment = TRUE)$path)
  dep <- select_deployment(vh, "SFM1TEST1_20240601")
  y <- trim_to_days(dep, as.Date("2024-06-05"), tz = "UTC")
  expect_s3_class(y, "tbl_df")
  expect_equal(nrow(y), 48)
  expect_identical(as.character(attr(y, "sapfluxr_call")[[1]]), "trim_to_days")
  expect_identical(as.character(attr(y, "sapfluxr_call")[[2]][[1]]), "select_deployment")
})

test_that("trim_to_days keeps whole pulses of raw heat pulse data", {
  hp <- sapfluxr::example_heat_pulse
  y <- trim_to_days(hp, as.Date("2024-11-03"), tz = "UTC")
  expect_s3_class(y, "heat_pulse_data")
  expect_true(all(as.Date(y$diagnostics$datetime) == as.Date("2024-11-03")))
  expect_true(all(y$measurements$pulse_id %in% y$diagnostics$pulse_id))
  expect_equal(y$metadata$n_pulses, nrow(y$diagnostics))
  expect_equal(y$metadata$trimmed_days, as.Date("2024-11-03"))
})
