# tests/testthat/test-heat-pulse-velocity.R
# Test heat pulse velocity calculation functionality
# Source file: R/04_heat_pulse_velocity_core.R

library(testthat)

# Helper function to create mock heat_pulse_data with realistic temperature patterns
create_mock_heat_pulse_data_for_vh <- function() {

  # Create realistic temperature data with heat pulse pattern
  n_samples <- 120  # 2 minutes of data at 1 second intervals
  time_seq <- seq(from = as.POSIXct("2024-11-15 10:00:00"), by = 1, length.out = n_samples)

  # Simulate heat pulse effect (pulse starts at 30 seconds)
  baseline_temp <- 18.8
  heat_pulse_start <- 31  # After 30 second pre-pulse period

  # Create realistic temperature profiles with heat pulse
  do_temps <- rep(baseline_temp, n_samples)
  di_temps <- rep(baseline_temp - 0.2, n_samples)
  uo_temps <- rep(baseline_temp + 0.1, n_samples)
  ui_temps <- rep(baseline_temp - 0.1, n_samples)

  # Add heat pulse effect (stronger downstream, delayed upstream)
  for (i in heat_pulse_start:n_samples) {
    time_after_pulse <- i - heat_pulse_start
    # Downstream sensors get stronger, earlier signal
    do_temps[i] <- baseline_temp + 1.2 * exp(-time_after_pulse / 20) * (time_after_pulse > 0)
    di_temps[i] <- baseline_temp - 0.2 + 1.0 * exp(-time_after_pulse / 18) * (time_after_pulse > 0)
    # Upstream sensors get weaker, later signal
    uo_temps[i] <- baseline_temp + 0.1 + 0.8 * exp(-(time_after_pulse-5) / 25) * (time_after_pulse > 5)
    ui_temps[i] <- baseline_temp - 0.1 + 0.6 * exp(-(time_after_pulse-5) / 22) * (time_after_pulse > 5)
  }

  measurements <- data.frame(
    pulse_id = 1,
    datetime = time_seq,
    do = do_temps,
    di = di_temps,
    uo = uo_temps,
    ui = ui_temps,
    stringsAsFactors = FALSE
  )

  diagnostics <- data.frame(
    pulse_id = 1,
    datetime = time_seq[1],
    batt_volt = 4.1,
    batt_current = 200,
    batt_temp = 30,
    external_volt = 22,
    external_current = 85,
    stringsAsFactors = FALSE
  )

  heat_pulse_data <- list(
    diagnostics = diagnostics,
    measurements = measurements,
    metadata = list(
      file_path = "test_data.txt",
      format = "ict_current",
      import_time = Sys.time(),
      n_pulses = 1
    )
  )

  class(heat_pulse_data) <- c("heat_pulse_data", "list")
  return(heat_pulse_data)
}

test_that("calc_vh_single_pulse calculates HRM correctly", {
  heat_pulse_data <- create_mock_heat_pulse_data_for_vh()
  measurements <- heat_pulse_data$measurements

  default_params <- list(
    diffusivity = 0.0025,
    probe_spacing = 0.5,
    x = 0.5,
    L = 0.5,
    H = 0.8,
    tp_1 = 2,
    HRM_start = 60,
    HRM_end = 100,
    pre_pulse = 30
  )

  # Filter measurements for pulse_id 1
  pulse_data <- measurements[measurements$pulse_id == 1, ]
  result <- calc_vh_single_pulse(pulse_data, 1, default_params, "HRM")

  expect_true(nrow(result) == 2)  # Outer and inner
  expect_true(all(result$method == "HRM"))
  expect_true(all(result$sensor_position %in% c("outer", "inner")))
  expect_true(all(is.numeric(result$Vh_cm_hr)))
})

# ---- Auto-Fill Missing Pulses Tests ----

