# tests/testthat/test-spacing-correction.R
# Tests for Spacing Correction Functions

# Test data generation helpers ------------------------------------------------

create_test_vh_data <- function(n = 100, add_zero_periods = TRUE) {
  # Create test velocity data with known zero periods

  dates <- seq(
    from = as.POSIXct("2024-01-01 00:00:00"),
    by = "30 min",
    length.out = n
  )

  # Create baseline velocity pattern (simulated diurnal)
  hour_of_day <- as.numeric(format(dates, "%H")) +
                 as.numeric(format(dates, "%M")) / 60
  base_vh <- 5 + 10 * sin((hour_of_day - 6) * pi / 12)  # Peaks at noon
  base_vh[base_vh < 0] <- 0

  # Add small random noise
  set.seed(123)
  noise <- rnorm(n, mean = 0, sd = 0.5)

  # Create zero-flow period with known offset
  if (add_zero_periods) {
    # Days 3-5: zero flow with offset = 0.8 cm/hr
    zero_period_idx <- which(dates >= as.POSIXct("2024-01-03 00:00:00") &
                            dates <= as.POSIXct("2024-01-05 23:59:59"))
    base_vh[zero_period_idx] <- 0
    noise[zero_period_idx] <- rnorm(length(zero_period_idx), mean = 0.8, sd = 0.1)
  }

  vh <- base_vh + noise

  # Create data frame for both sensors
  data.frame(
    datetime = rep(dates, 2),
    pulse_id = rep(1:n, 2),
    method = "HRM",
    sensor_position = rep(c("outer", "inner"), each = n),
    Vh_cm_hr = c(vh, vh * 0.9),  # Inner slightly lower
    quality_flag = "OK",
    stringsAsFactors = FALSE
  )
}

# Test calculate_burgess_coefficients() ---------------------------------------

test_that("calculate_burgess_coefficients() generates correct structure", {

  lookup <- calculate_burgess_coefficients()

  # Check class
  expect_s3_class(lookup, "burgess_lookup")
  expect_s3_class(lookup, "data.frame")

  # Check columns
  expect_true(all(c("zero_vh", "coef_a", "coef_b", "range_type") %in% names(lookup)))

  # Check default range
  expect_equal(min(lookup$zero_vh), -10)
  expect_equal(max(lookup$zero_vh), 10)
  expect_equal(nrow(lookup), 201)  # -10 to 10 by 0.1

  # Check attributes
  expect_equal(attr(lookup, "k_assumed"), 0.0025)
  expect_equal(attr(lookup, "x_nominal"), 0.5)
  expect_equal(attr(lookup, "t_measurement"), 80)
})

test_that("calculate_burgess_coefficients() handles custom parameters", {

  lookup <- calculate_burgess_coefficients(
    zero_vh_range = seq(-5, 5, by = 0.5),
    k = 0.003,
    x = 0.6,
    t = 90
  )

  expect_equal(nrow(lookup), 21)  # -5 to 5 by 0.5
  expect_equal(attr(lookup, "k_assumed"), 0.003)
  expect_equal(attr(lookup, "x_nominal"), 0.6)
  expect_equal(attr(lookup, "t_measurement"), 90)
})

test_that("calculate_burgess_coefficients() sets range_type correctly", {

  lookup <- calculate_burgess_coefficients()

  # Within ±5 should be "modeled"
  modeled_rows <- lookup[abs(lookup$zero_vh) <= 5, ]
  expect_true(all(modeled_rows$range_type == "modeled"))

  # Beyond ±5 should be "extrapolated"
  extrap_rows <- lookup[abs(lookup$zero_vh) > 5, ]
  expect_true(all(extrap_rows$range_type == "extrapolated"))
})

test_that("calculate_burgess_coefficients() extrapolation uses 1:1 offset", {

  lookup <- calculate_burgess_coefficients()

  # For extrapolated range, coef_a should be 1 and coef_b should be -zero_vh
  extrap_rows <- lookup[abs(lookup$zero_vh) > 5, ]

  expect_equal(extrap_rows$coef_a, rep(1, nrow(extrap_rows)))
  expect_equal(extrap_rows$coef_b, -extrap_rows$zero_vh)
})

# Test calculate_zero_offset() ------------------------------------------------

# Test get_correction_coefficients() ------------------------------------------

test_that("get_correction_coefficients() retrieves correct coefficients", {

  lookup <- calculate_burgess_coefficients()

  result <- get_correction_coefficients(zero_vh = 0.5, lookup_table = lookup)

  # Check structure
  expect_type(result, "list")
  expect_true(all(c("coef_a", "coef_b", "zero_vh", "range_type",
                    "severity") %in% names(result)))

  # For small offset, should be "minor" or "none"
  expect_true(result$severity %in% c("none", "minor"))
  expect_equal(result$range_type, "modeled")
})

test_that("get_correction_coefficients() assesses severity correctly", {

  lookup <- calculate_burgess_coefficients()

  # Minor: 1-3 cm/hr
  result_minor <- get_correction_coefficients(2.0, lookup)
  expect_equal(result_minor$severity, "minor")

  # Moderate: 3-5 cm/hr
  expect_warning(
    result_mod <- get_correction_coefficients(4.0, lookup),
    "significant probe misalignment"
  )
  expect_equal(result_mod$severity, "moderate")

  # Severe: 5-10 cm/hr
  expect_warning(
    result_sev <- get_correction_coefficients(7.0, lookup),
    "exceeds modeled range"
  )
  expect_equal(result_sev$severity, "severe")
})

test_that("get_correction_coefficients() rejects extreme offsets", {

  lookup <- calculate_burgess_coefficients()

  expect_error(
    get_correction_coefficients(15.0, lookup),
    "exceeds maximum correctable range"
  )

  expect_error(
    get_correction_coefficients(-12.0, lookup),
    "exceeds maximum correctable range"
  )
})

# Test apply_burgess_spacing_correction() ---------------------------------------------

# Test apply_spacing_correction_workflow() ------------------------------------

# Test print_spacing_correction_summary() --------------------------------------

