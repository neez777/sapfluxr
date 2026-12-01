# ============================================================================
# test-daily-aggregation.R
# ============================================================================
# Tests for daily aggregation functions (Step 9)
#
# Tests cover:
# - aggregate_daily() - temporal aggregation to daily totals
# - normalise_daily() - daily normalisation
# - Internal helper functions (detect_interval, parse_interval)
# ============================================================================

library(testthat)
library(sapfluxr)

# ============================================================================
# Tests for aggregate_daily()
# ============================================================================

# ============================================================================
# Tests for normalise_daily()
# ============================================================================

# ============================================================================
# Tests for internal helper functions
# ============================================================================

test_that("detect_interval identifies hourly data", {
  datetime <- seq(
    as.POSIXct("2024-01-01 00:00:00", tz = "UTC"),
    as.POSIXct("2024-01-01 23:00:00", tz = "UTC"),
    by = "hour"
  )

  interval <- sapfluxr:::detect_interval(datetime)

  expect_equal(interval, 1.0)
})

test_that("detect_interval identifies half-hourly data", {
  datetime <- seq(
    as.POSIXct("2024-01-01 00:00:00", tz = "UTC"),
    as.POSIXct("2024-01-01 23:30:00", tz = "UTC"),
    by = "30 min"
  )

  interval <- sapfluxr:::detect_interval(datetime)

  expect_equal(interval, 0.5)
})

test_that("detect_interval handles irregular data", {
  # Mostly hourly with one gap
  datetime <- c(
    seq(as.POSIXct("2024-01-01 00:00:00", tz = "UTC"),
        as.POSIXct("2024-01-01 10:00:00", tz = "UTC"), by = "hour"),
    as.POSIXct("2024-01-01 15:00:00", tz = "UTC"),  # 5-hour gap
    seq(as.POSIXct("2024-01-01 16:00:00", tz = "UTC"),
        as.POSIXct("2024-01-01 23:00:00", tz = "UTC"), by = "hour")
  )

  interval <- sapfluxr:::detect_interval(datetime)

  # Should use median (1 hour), not affected by the 5-hour gap
  expect_equal(interval, 1.0)
})

# ============================================================================
# Integration test with realistic data
# ============================================================================

