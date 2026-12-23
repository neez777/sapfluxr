# The wound's width over time: measured widths, growth and reinstallations.

# As wound_diameters() calls it, with the dates as they come from a tree file.
wound_width <- function(timestamps, installation, tz = "UTC") {
  calc_wound_diameter(timestamps, installation_in_tz(installation, tz))
}

# ============================================================================
# Test 1: Single Reinstallation
# ============================================================================

test_that("calc_wound_diameter handles single reinstallation correctly", {
  # Setup: 3 months of data with 1 reinstallation
  timestamps <- seq(
    as.POSIXct("2024-01-01 00:00:00", tz = "UTC"),
    as.POSIXct("2024-03-31 23:00:00", tz = "UTC"),
    by = "hour"
  )

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.Date("2024-02-01"),
    wound_diameter_mm = c(2.6, 2.4)  # initial, after reinstall
  )

  result <- wound_width(timestamps, wound_config)

  # Check results
  expect_type(result, "double")
  expect_equal(length(result), length(timestamps))

  # January data should have 2.6mm = 0.26cm
  jan_data <- result[timestamps < as.POSIXct("2024-02-01", tz = "UTC")]
  expect_true(all(jan_data == 0.26))

  # Feb-Mar data should have 2.4mm = 0.24cm
  feb_mar_data <- result[timestamps >= as.POSIXct("2024-02-01", tz = "UTC")]
  expect_true(all(feb_mar_data == 0.24))

  # Should have exactly 2 unique values
  expect_equal(length(unique(result)), 2)
})

# ============================================================================
# Test 2: Multiple Reinstallations (3 periods)
# ============================================================================

test_that("calc_wound_diameter handles multiple reinstallations", {
  # Setup: 1 year with 3 reinstallations (4 periods)
  timestamps <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    as.POSIXct("2024-12-31", tz = "UTC"),
    by = "day"
  )

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.Date(c("2024-03-15", "2024-07-20", "2024-11-05")),
    wound_diameter_mm = c(2.6, 2.4, 2.7, 2.5)
  )

  result <- wound_width(timestamps, wound_config)

  # Check structure
  expect_type(result, "double")
  expect_equal(length(result), length(timestamps))

  # Check each period
  period1 <- result[timestamps < as.POSIXct("2024-03-15", tz = "UTC")]
  period2 <- result[timestamps >= as.POSIXct("2024-03-15", tz = "UTC") &
                    timestamps < as.POSIXct("2024-07-20", tz = "UTC")]
  period3 <- result[timestamps >= as.POSIXct("2024-07-20", tz = "UTC") &
                    timestamps < as.POSIXct("2024-11-05", tz = "UTC")]
  period4 <- result[timestamps >= as.POSIXct("2024-11-05", tz = "UTC")]

  expect_true(all(period1 == 0.26))
  expect_true(all(period2 == 0.24))
  expect_true(all(period3 == 0.27))
  expect_true(all(period4 == 0.25))

  # Should have exactly 4 unique values
  expect_equal(length(unique(result)), 4)
})

# ============================================================================
# Test 3: Edge Case - Reinstallation at Data Start
# ============================================================================

test_that("calc_wound_diameter handles reinstallation at data start", {
  timestamps <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    as.POSIXct("2024-02-28", tz = "UTC"),
    by = "day"
  )

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.Date("2024-01-01"),  # At start
    wound_diameter_mm = c(2.6, 2.4)
  )

  result <- wound_width(timestamps, wound_config)

  # All data should be in second period (after reinstall)
  expect_true(all(result == 0.24))
})

# ============================================================================
# Test 4: Edge Case - Reinstallation at Data End
# ============================================================================

test_that("calc_wound_diameter handles reinstallation at data end", {
  timestamps <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    as.POSIXct("2024-02-28", tz = "UTC"),
    by = "day"
  )

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.Date("2024-02-28"),  # At end
    wound_diameter_mm = c(2.6, 2.4)
  )

  result <- wound_width(timestamps, wound_config)

  # Most data should be in first period
  period1 <- result[timestamps < as.POSIXct("2024-02-28", tz = "UTC")]
  period2 <- result[timestamps >= as.POSIXct("2024-02-28", tz = "UTC")]

  expect_true(all(period1 == 0.26))
  expect_true(all(period2 == 0.24))
})

# ============================================================================
# Test 5: Validation - Wrong Number of Wound Diameters
# ============================================================================

test_that("calc_wound_diameter errors on wrong number of wound diameters", {
  timestamps <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    as.POSIXct("2024-12-31", tz = "UTC"),
    by = "day"
  )

  # 2 reinstalls but only 2 wound values (should be 3)
  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.Date(c("2024-03-01", "2024-06-01")),
    wound_diameter_mm = c(2.6, 2.4)  # WRONG - should be 3!
  )

  expect_error(
    wound_width(timestamps, wound_config),
    "wound_diameter_mm needs [23] values, one for each period"
  )

  # 1 reinstall but 3 wound values (should be 2)
  wound_config2 <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.Date("2024-03-01"),
    wound_diameter_mm = c(2.6, 2.4, 2.8)  # WRONG - too many!
  )

  expect_error(
    wound_width(timestamps, wound_config2),
    "wound_diameter_mm needs [23] values, one for each period"
  )
})

# ============================================================================
# Test 6: Validation - Unsorted Reinstallation Dates
# ============================================================================

test_that("calc_wound_diameter errors on unsorted reinstall dates", {
  timestamps <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    as.POSIXct("2024-12-31", tz = "UTC"),
    by = "day"
  )

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.Date(c("2024-06-01", "2024-03-01")),  # Wrong order!
    wound_diameter_mm = c(2.6, 2.4, 2.8)
  )

  expect_error(
    wound_width(timestamps, wound_config),
    "must be in order"
  )
})

# ============================================================================
# Test 7: Date Format Flexibility
# ============================================================================

test_that("calc_wound_diameter accepts multiple date formats", {
  timestamps <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    as.POSIXct("2024-03-31", tz = "UTC"),
    by = "day"
  )

  # Test with character dates
  wound_config_char <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = "2024-02-01",
    wound_diameter_mm = c(2.6, 2.4)
  )

  result_char <- wound_width(timestamps, wound_config_char)

  # Test with Date objects
  wound_config_date <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.Date("2024-02-01"),
    wound_diameter_mm = c(2.6, 2.4)
  )

  result_date <- wound_width(timestamps, wound_config_date)

  # Test with POSIXct
  wound_config_posix <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.POSIXct("2024-02-01", tz = "UTC"),
    wound_diameter_mm = c(2.6, 2.4)
  )

  result_posix <- wound_width(timestamps, wound_config_posix)

  # All should give same results
  expect_equal(result_char, result_date)
  expect_equal(result_date, result_posix)
})

# ============================================================================
# Test 8: Segment Assignment Boundaries
# ============================================================================

test_that("calc_wound_diameter assigns segments correctly at boundaries", {
  # Create timestamps at exact boundary times
  timestamps <- as.POSIXct(c(
    "2024-01-31 23:59:59",  # Just before reinstall
    "2024-02-01 00:00:00",  # Exact reinstall time
    "2024-02-01 00:00:01"   # Just after reinstall
  ), tz = "UTC")

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.POSIXct("2024-02-01 00:00:00", tz = "UTC"),
    wound_diameter_mm = c(2.6, 2.4)
  )

  result <- wound_width(timestamps, wound_config)

  # Before reinstall should be 0.26
  expect_equal(result[1], 0.26)

  # At and after reinstall should be 0.24
  expect_equal(result[2], 0.24)
  expect_equal(result[3], 0.24)
})

# ============================================================================
# Test 9: Backward Compatibility - Static Mode
# ============================================================================

test_that("calc_wound_diameter still supports static mode (no reinstallations)", {
  timestamps <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    as.POSIXct("2024-12-31", tz = "UTC"),
    by = "day"
  )

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3
  )

  result <- wound_width(timestamps, wound_config)

  # All values should be the same (2.0 + 2*0.3 = 2.6mm = 0.26cm)
  expect_true(all(result == 0.26))
  expect_equal(length(unique(result)), 1)
})

# ============================================================================
# Test 10: Backward Compatibility - Legacy Temporal Mode
# ============================================================================

test_that("calc_wound_diameter still supports legacy temporal mode", {
  timestamps <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    as.POSIXct("2024-12-31", tz = "UTC"),
    by = "month"
  )

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    installed = as.POSIXct("2024-01-01", tz = "UTC"),
    removed = as.POSIXct("2024-12-31", tz = "UTC"),
    final_wound_diameter_mm = 2.8
  )

  result <- wound_width(timestamps, wound_config)

  # Should have interpolated values
  expect_type(result, "double")
  expect_equal(length(result), length(timestamps))

  # First value should be initial (0.26cm)
  expect_equal(result[1], 0.26, tolerance = 0.001)

  # Last value should be final (approximately 0.28cm due to interpolation)
  expect_equal(result[length(result)], 0.28, tolerance = 0.01)

  # Middle values should be interpolated
  expect_true(all(result >= 0.26 & result <= 0.28))
  expect_true(any(result > 0.26 & result < 0.28))  # Some intermediate values
})

# ============================================================================
# Test 11: From the tree settings
# ============================================================================

test_that("wound widths come from the tree settings, in the site's time zone", {
  vh <- make_velocity()
  tree <- function(...) {
    load_tree(list(site = list(timezone = "Australia/Perth"), installation = list(...)))
  }
  width <- function(tree, times) {
    wound_diameters(sapflow(velocity = vh, probe = "symmetrical", tree = tree),
                    as.POSIXct(times, tz = "Australia/Perth"))
  }
  # A measured width, with no drill bit needed.
  expect_equal(width(tree(wound_diameter_mm = 2.4), "2024-10-03"), 0.24)
  # One for each period; the change is at the time given, Perth time.
  two <- tree(reinstalled = "2024-02-01 10:30", wound_diameter_mm = c(2.6, 2.4))
  expect_equal(width(two, c("2024-02-01 10:29", "2024-02-01 10:30")), c(0.26, 0.24))
  # The wound addition's default is 0.3 mm on each side.
  expect_equal(width(tree(drill_bit_diameter_mm = 2), "2024-10-03"), 0.26)
  expect_equal(width(tree(drill_bit_diameter_mm = 2, wound_addition_mm = 0),
                     "2024-10-03"), 0.2)
  # A date without a time doesn't lose the time of another.
  mixed <- tree(reinstalled = c("2024-02-01", "2024-03-01 12:00"),
                wound_diameter_mm = c(2.6, 2.4, 2.5))
  expect_equal(width(mixed, c("2024-03-01 11:00", "2024-03-01 12:00")), c(0.24, 0.25))
  expect_error(width(tree(wound_addition_mm = 0.3), "2024-10-03"), "size is unknown")
})

# ============================================================================
# Test 12: Many Reinstallations (Stress Test)
# ============================================================================

test_that("calc_wound_diameter handles many reinstallations efficiently", {
  # 2 years of hourly data
  timestamps <- seq(
    as.POSIXct("2023-01-01", tz = "UTC"),
    as.POSIXct("2024-12-31 23:00:00", tz = "UTC"),
    by = "hour"
  )

  # Monthly reinstallations (24 reinstalls, 25 periods)
  reinstall_dates <- seq(
    as.Date("2023-02-01"),
    as.Date("2024-12-01"),
    by = "month"
  )

  # Generate wound diameters (varying between 2.3 and 2.8mm)
  wound_diams <- seq(2.6, 2.3, length.out = length(reinstall_dates) + 1)

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = reinstall_dates,
    wound_diameter_mm = wound_diams
  )

  # Should complete without error
  result <- wound_width(timestamps, wound_config)

  expect_type(result, "double")
  expect_equal(length(result), length(timestamps))

  # Should have correct number of unique values
  expect_equal(length(unique(result)), length(reinstall_dates) + 1)
})

# ============================================================================
# Test 13: Empty/Minimal Edge Cases
# ============================================================================

test_that("calc_wound_diameter handles edge cases gracefully", {
  # Single timestamp
  single_ts <- as.POSIXct("2024-06-15", tz = "UTC")

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.Date(c("2024-03-01", "2024-09-01")),
    wound_diameter_mm = c(2.6, 2.4, 2.8)
  )

  result_single <- wound_width(single_ts, wound_config)
  expect_equal(length(result_single), 1)
  expect_equal(result_single, 0.24)  # In middle period

  # Timestamp before all reinstallations
  early_ts <- as.POSIXct("2024-01-01", tz = "UTC")
  result_early <- wound_width(early_ts, wound_config)
  expect_equal(result_early, 0.26)  # Initial period

  # Timestamp after all reinstallations
  late_ts <- as.POSIXct("2024-12-31", tz = "UTC")
  result_late <- wound_width(late_ts, wound_config)
  expect_equal(result_late, 0.28)  # Final period
})

# ============================================================================
# Test 14: YAML Configuration Loading
# ============================================================================

test_that("segmented wound correction works from YAML config", {
  # This test verifies that reinstall_dates can be loaded from YAML
  # and used correctly (character format dates)

  timestamps <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    as.POSIXct("2024-06-30", tz = "UTC"),
    by = "day"
  )

  # Simulate config loaded from YAML (character dates)
  yaml_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = c("2024-03-01", "2024-05-01"),
    wound_diameter_mm = c(2.6, 2.3, 2.7)
  )

  result <- wound_width(timestamps, yaml_config)

  # Should have 3 unique values
  unique_vals <- unique(result)
  expect_equal(length(unique_vals), 3)

  # Values should be close to 0.26, 0.23, 0.27 (allowing for rounding)
  expect_true(any(abs(unique_vals - 0.26) < 0.001))
  expect_true(any(abs(unique_vals - 0.23) < 0.001))
  expect_true(any(abs(unique_vals - 0.27) < 0.001))
})

# ============================================================================
# Test 15: Segment Transition Counts
# ============================================================================

test_that("calc_wound_diameter transitions correctly between segments", {
  # Daily data across 3 months with 1 reinstallation
  timestamps <- seq(
    as.POSIXct("2024-01-01", tz = "UTC"),
    as.POSIXct("2024-03-31", tz = "UTC"),
    by = "day"
  )

  wound_config <- list(
    drill_bit_diameter_mm = 2.0,
    wound_addition_mm = 0.3,
    reinstalled = as.Date("2024-02-15"),
    wound_diameter_mm = c(2.6, 2.4)
  )

  result <- wound_width(timestamps, wound_config)

  # Count transitions (where wound diameter changes)
  transitions <- which(diff(result) != 0)

  # Should have exactly 1 transition (at reinstallation)
  expect_equal(length(transitions), 1)

  # Transition should occur around Feb 15
  transition_date <- timestamps[transitions[1]]
  expect_true(transition_date >= as.POSIXct("2024-02-14", tz = "UTC"))
  expect_true(transition_date <= as.POSIXct("2024-02-16", tz = "UTC"))
})

# ============================================================================
# Growth rates when only some removal diameters were measured
# ============================================================================

test_that("a period without a removal diameter grows at the last period's rate", {
  ts <- function(x) as.POSIXct(x, tz = "UTC")
  cfg <- list(
    drill_bit_diameter_mm = 2.0, wound_addition_mm = 0.3,   # base 2.6 mm
    installed = ts("2024-01-01"),
    reinstalled = ts(c("2024-01-11", "2024-01-21")),
    removed = ts("2024-01-31"), final_wound_diameter_mm = 3.6  # last period: 0.1 mm/day
  )
  at <- ts(c("2024-01-06", "2024-01-16", "2024-01-26"))     # 5 days into each period

  # First removal measured (3.1 mm after 10 days: 0.05 mm/day), second missing.
  cfg$wound_when_removed_mm <- c(3.1, NA)
  expect_equal(wound_width(at, cfg), c(2.85, 3.1, 3.1) / 10)

  # Fewer diameters than reinstallations: the rest use the last rate too.
  cfg$wound_when_removed_mm <- 3.1
  expect_equal(wound_width(at, cfg), c(2.85, 3.1, 3.1) / 10)

  # None measured: every period grows at the last period's rate.
  cfg$wound_when_removed_mm <- c(NA, NA)
  expect_equal(wound_width(at, cfg), rep(3.1, 3) / 10)
  cfg$wound_when_removed_mm <- NULL
  expect_equal(wound_width(at, cfg), rep(3.1, 3) / 10)
})

test_that("the width is steady before installation and after removal", {
  cfg <- list(drill_bit_diameter_mm = 2.0, wound_addition_mm = 0.3,
              installed = "2025-01-10", removed = "2025-01-20",
              final_wound_diameter_mm = 3.6)
  at <- as.POSIXct(c("2025-01-05", "2025-01-10", "2025-01-15", "2025-01-20",
                     "2025-01-25"), tz = "UTC")
  expect_equal(wound_width(at, cfg), c(2.6, 2.6, 3.1, 3.6, 3.6) / 10)
})

test_that("growth follows the calendar, not the span of the timestamps", {
  cfg <- list(drill_bit_diameter_mm = 2.0, wound_addition_mm = 0.3,
              installed = "2024-07-11", removed = "2025-06-18",
              final_wound_diameter_mm = 3.6)
  perth <- function(x) as.POSIXct(x, tz = "Australia/Perth")
  # A trimmed 18-day window in the middle of the season.
  window <- seq(perth("2024-12-01"), by = "1 day", length.out = 18)
  whole <- seq(perth("2024-07-11"), perth("2025-06-18"), by = "1 day")
  in_window <- wound_width(window, cfg, "Australia/Perth")
  expect_equal(in_window, wound_width(whole, cfg, "Australia/Perth")[
    match(as.numeric(window), as.numeric(whole))])
  expect_lt(diff(range(in_window)), 0.01)
})
