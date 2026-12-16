# R/01b_data_validation.R
#' Validate Heat Pulse Data
#'
#' Performs comprehensive validation of imported heat pulse temperature data, checking for
#' data integrity, reasonable value ranges, and structural consistency. Calculates accurate
#' completeness metrics based on gap detection results from read_heat_pulse_data().
#'
#' @param heat_pulse_data A heat_pulse_data object from read_heat_pulse_data()
#' @param temperature_range Numeric vector of length 2 specifying min/max reasonable
#'   temperature values in Celsius (default: c(-10, 60))
#' @param voltage_range Numeric vector of length 2 specifying min/max reasonable
#'   voltage values (default: c(0, 30))
#' @param strict_validation Logical indicating whether to apply strict validation
#'   rules (default: FALSE)
#' @param detect_missing_pulses Deprecated - gap detection now happens in read_heat_pulse_data()
#' @param max_gap_to_fill_hours Numeric, used for warning messages about unfilled gaps (default: 24 hours)
#'
#' @return A list containing:
#'   \item{valid}{Logical indicating overall validation result}
#'   \item{issues}{Character vector of validation issues found}
#'   \item{warnings}{Character vector of warnings (non-critical issues)}
#'   \item{summary}{List with validation statistics including pulse_completeness}
#'
#' @details
#' **Gap Detection and Completeness:**
#' Gap detection now happens automatically during data import in read_heat_pulse_data().
#' This function uses those results to calculate accurate completeness metrics.
#'
#' If gaps were detected and filled, the validation summary will include:
#' - pulse_completeness: Proportion of actual pulses vs. expected
#' - n_actual_pulses: Number of pulses in the raw data
#' - n_expected_pulses: Total expected based on regular pulse interval
#' - n_missing_pulses: Number of missing pulses detected
#' - n_filled_pulses: Number filled with interpolated timestamps (pulse_id = NA)
#'
#' @examples
#' \dontrun{
#' heat_pulse_data <- read_heat_pulse_data("data.txt")
#' validation <- validate_heat_pulse_data(heat_pulse_data)
#' if (!validation$valid) {
#'   print(validation$issues)
#' }
#'
#' # Check pulse completeness
#' if (!is.null(validation$summary$pulse_completeness)) {
#'   cat("Pulse completeness:", validation$summary$pulse_completeness * 100, "%\n")
#' }
#' }
#'
#' @keywords internal
#' @noRd
validate_heat_pulse_data <- function(heat_pulse_data,
                              temperature_range = c(-10, 60),
                              voltage_range = c(0, 30),
                              strict_validation = FALSE,
                              detect_missing_pulses = TRUE,  # Deprecated, kept for compatibility
                              max_gap_to_fill_hours = 24) {

  if (!inherits(heat_pulse_data, "heat_pulse_data")) {
    stop("Input must be a heat_pulse_data object")
  }

  issues <- character(0)
  warnings <- character(0)

  # Validate structure
  structure_check <- validate_structure(heat_pulse_data)
  issues <- c(issues, structure_check$issues)
  warnings <- c(warnings, structure_check$warnings)

  # Validate data ranges
  range_check <- validate_ranges(heat_pulse_data, temperature_range, voltage_range)
  issues <- c(issues, range_check$issues)
  warnings <- c(warnings, range_check$warnings)

  # Validate temporal consistency
  temporal_check <- validate_temporal_consistency(heat_pulse_data)
  issues <- c(issues, temporal_check$issues)
  warnings <- c(warnings, temporal_check$warnings)

  # Validate sensor consistency
  sensor_check <- validate_sensor_consistency(heat_pulse_data)
  if (strict_validation) {
    issues <- c(issues, sensor_check$issues)
  } else {
    warnings <- c(warnings, sensor_check$issues)
  }

  # Add warnings if gaps were detected (gap detection happens in read_heat_pulse_data)
  if (!is.null(heat_pulse_data$gap_detection)) {
    gap_report <- heat_pulse_data$gap_detection$gap_report

    if (!is.null(gap_report) && nrow(gap_report) > 0) {
      n_gaps <- nrow(gap_report)
      n_filled <- sum(gap_report$filled)
      n_not_filled <- n_gaps - n_filled

      if (n_filled > 0) {
        warnings <- c(warnings, sprintf(
          "Missing data: %d gap(s) detected, %d pulse(s) filled with interpolated timestamps",
          n_gaps, heat_pulse_data$gap_detection$summary$n_filled
        ))
      }

      if (n_not_filled > 0) {
        warnings <- c(warnings, sprintf(
          "Large gaps: %d gap(s) > %.1f hours were not filled (%d missing pulses)",
          n_not_filled, max_gap_to_fill_hours,
          sum(gap_report$n_missing[!gap_report$filled])
        ))
      }
    }
  }

  # Calculate validation summary (NOW includes accurate completeness)
  summary_stats <- calculate_validation_summary(heat_pulse_data, issues, warnings)

  # Overall validation result
  valid <- length(issues) == 0

  return(list(
    valid = valid,
    issues = issues,
    warnings = warnings,
    summary = summary_stats
  ))
}

#' Validate Data Structure
#'
#' @param heat_pulse_data A heat_pulse_data object
#' @return List with issues and warnings
#' @keywords internal
#' @noRd
validate_structure <- function(heat_pulse_data) {

  issues <- character(0)
  warnings <- character(0)

  # Check required components
  required_components <- c("diagnostics", "measurements", "metadata")
  missing_components <- setdiff(required_components, names(heat_pulse_data))
  if (length(missing_components) > 0) {
    issues <- c(issues, paste("Missing required components:",
                              paste(missing_components, collapse = ", ")))
  }

  # Validate diagnostics structure
  if ("diagnostics" %in% names(heat_pulse_data)) {
    diag <- heat_pulse_data$diagnostics
    required_diag_cols <- c("pulse_id", "datetime")
    missing_diag_cols <- setdiff(required_diag_cols, names(diag))
    if (length(missing_diag_cols) > 0) {
      issues <- c(issues, paste("Missing diagnostic columns:",
                                paste(missing_diag_cols, collapse = ", ")))
    }

    # Check for empty diagnostics
    if (nrow(diag) == 0) {
      issues <- c(issues, "Diagnostics table is empty")
    }
  }

  # Validate measurements structure
  if ("measurements" %in% names(heat_pulse_data)) {
    meas <- heat_pulse_data$measurements
    required_meas_cols <- c("pulse_id", "datetime")
    expected_temp_cols <- c("do", "di", "uo", "ui")

    missing_meas_cols <- setdiff(required_meas_cols, names(meas))
    if (length(missing_meas_cols) > 0) {
      issues <- c(issues, paste("Missing measurement columns:",
                                paste(missing_meas_cols, collapse = ", ")))
    }

    missing_temp_cols <- setdiff(expected_temp_cols, names(meas))
    if (length(missing_temp_cols) > 0) {
      warnings <- c(warnings, paste("Missing temperature columns:",
                                    paste(missing_temp_cols, collapse = ", ")))
    }

    # Check for empty measurements
    if (nrow(meas) == 0) {
      issues <- c(issues, "Measurements table is empty")
    }
  }

  return(list(issues = issues, warnings = warnings))
}

#' Validate Data Ranges
#'
#' @param heat_pulse_data A heat_pulse_data object
#' @param temperature_range Range for temperature values
#' @param voltage_range Range for voltage values
#' @return List with issues and warnings
#' @keywords internal
#' @noRd
validate_ranges <- function(heat_pulse_data, temperature_range, voltage_range) {

  issues <- character(0)
  warnings <- character(0)

  # Validate temperature ranges
  if ("measurements" %in% names(heat_pulse_data)) {
    meas <- heat_pulse_data$measurements
    temp_cols <- intersect(c("do", "di", "uo", "ui"), names(meas))

    for (col in temp_cols) {
      temp_values <- meas[[col]][!is.na(meas[[col]])]
      if (length(temp_values) > 0) {
        out_of_range <- sum(temp_values < temperature_range[1] |
                              temp_values > temperature_range[2])
        if (out_of_range > 0) {
          warnings <- c(warnings, paste0("Column ", col, ": ", out_of_range,
                                         " values outside reasonable temperature range [",
                                         temperature_range[1], ", ", temperature_range[2], "]"))
        }
      }
    }
  }

  # Validate voltage ranges
  if ("diagnostics" %in% names(heat_pulse_data)) {
    diag <- heat_pulse_data$diagnostics
    voltage_cols <- intersect(c("batt_volt", "external_volt"), names(diag))

    for (col in voltage_cols) {
      volt_values <- diag[[col]][!is.na(diag[[col]])]
      if (length(volt_values) > 0) {
        out_of_range <- sum(volt_values < voltage_range[1] |
                              volt_values > voltage_range[2])
        if (out_of_range > 0) {
          warnings <- c(warnings, paste0("Column ", col, ": ", out_of_range,
                                         " values outside reasonable voltage range [",
                                         voltage_range[1], ", ", voltage_range[2], "]"))
        }
      }
    }
  }

  return(list(issues = issues, warnings = warnings))
}

#' Validate Temporal Consistency
#'
#' @param heat_pulse_data A heat_pulse_data object
#' @return List with issues and warnings
#' @keywords internal
#' @noRd
validate_temporal_consistency <- function(heat_pulse_data) {

  issues <- character(0)
  warnings <- character(0)

  # Check diagnostics timestamps
  if ("diagnostics" %in% names(heat_pulse_data)) {
    diag <- heat_pulse_data$diagnostics
    if ("datetime" %in% names(diag)) {
      # Check for missing timestamps
      missing_timestamps <- sum(is.na(diag$datetime))
      if (missing_timestamps > 0) {
        issues <- c(issues, paste("Missing timestamps in diagnostics:", missing_timestamps))
      }

      # Check for duplicate timestamps
      duplicate_timestamps <- sum(duplicated(diag$datetime[!is.na(diag$datetime)]))
      if (duplicate_timestamps > 0) {
        warnings <- c(warnings, paste("Duplicate timestamps in diagnostics:", duplicate_timestamps))
      }

      # Check temporal order
      if (nrow(diag) > 1 && any(!is.na(diag$datetime))) {
        ordered_times <- all(diff(diag$datetime[!is.na(diag$datetime)]) >= 0)
        if (!ordered_times) {
          warnings <- c(warnings, "Timestamps in diagnostics are not in chronological order")
        }
      }
    }
  }

  # Check measurements timestamps
  if ("measurements" %in% names(heat_pulse_data)) {
    meas <- heat_pulse_data$measurements
    if ("datetime" %in% names(meas)) {
      # Check for missing timestamps
      missing_timestamps <- sum(is.na(meas$datetime))
      if (missing_timestamps > 0) {
        issues <- c(issues, paste("Missing timestamps in measurements:", missing_timestamps))
      }

      # Check for reasonable time gaps
      if (nrow(meas) > 1 && any(!is.na(meas$datetime))) {
        time_diffs <- diff(meas$datetime[!is.na(meas$datetime)])
        # Flag gaps larger than 1 hour as potential issues
        large_gaps <- sum(time_diffs > 3600, na.rm = TRUE)
        if (large_gaps > 0) {
          warnings <- c(warnings, paste("Large time gaps (>1 hour) in measurements:", large_gaps))
        }
      }
    }
  }

  return(list(issues = issues, warnings = warnings))
}

#' Validate Sensor Consistency
#'
#' @param heat_pulse_data A heat_pulse_data object
#' @return List with issues and warnings
#' @keywords internal
#' @noRd
validate_sensor_consistency <- function(heat_pulse_data) {

  issues <- character(0)
  warnings <- character(0)

  if ("measurements" %in% names(heat_pulse_data)) {
    meas <- heat_pulse_data$measurements
    temp_cols <- intersect(c("do", "di", "uo", "ui"), names(meas))

    if (length(temp_cols) >= 2) {
      # Check for sensors reading identical values (possible sensor failure)
      for (i in 1:(length(temp_cols)-1)) {
        for (j in (i+1):length(temp_cols)) {
          col1 <- temp_cols[i]
          col2 <- temp_cols[j]
          identical_readings <- sum(meas[[col1]] == meas[[col2]], na.rm = TRUE)
          total_readings <- sum(!is.na(meas[[col1]]) & !is.na(meas[[col2]]))

          if (total_readings > 0 && identical_readings / total_readings > 0.9) {
            issues <- c(issues, paste0("Sensors ", col1, " and ", col2,
                                       " have suspiciously similar readings (",
                                       round(100 * identical_readings / total_readings, 1), "% identical)"))
          }
        }
      }

      # Check for excessive missing values
      for (col in temp_cols) {
        if (nrow(meas) > 0) {
          missing_pct <- sum(is.na(meas[[col]])) / nrow(meas)
          if (!is.na(missing_pct) && missing_pct > 0.5) {
            issues <- c(issues, paste0("Column ", col, " has excessive missing values (",
                                       round(100 * missing_pct, 1), "%)"))
          }
        }
      }
    }
  }

  return(list(issues = issues, warnings = warnings))
}

#' Report Gaps in the Pulse Sequence of Raw Measurement Data
#'
#' Finds gaps between pulses in raw heat pulse measurements and counts the
#' pulses missing from them, for the import's completeness figures. No rows are
#' added.
#'
#' Works at the pulse level: each pulse's time is its earliest measurement.
#' Without pulse ids, each unique timestamp counts as a pulse.
#'
#' @param measurements Data frame with datetime and pulse_id columns
#' @param expected_interval_hours Expected interval between pulses (hours). If
#'   NULL, the most common interval of at least 5 minutes.
#' @param max_gap_to_fill_hours Gaps up to this length (hours) count as
#'   fillable. Default: 24 hours.
#' @param verbose Logical, whether to print progress messages
#' @return List containing:
#'   \item{measurements_complete}{`measurements`, sorted by datetime}
#'   \item{gap_report}{Data frame of detected gaps with columns: gap_start,
#'     gap_end, n_missing, duration_hours, filled; or NULL}
#'   \item{summary}{List with n_actual, n_missing, n_filled, n_expected,
#'     expected_interval_hours and completeness_pct}
#' @keywords internal
#' @noRd
detect_and_fill_missing_pulse_timestamps <- function(measurements,
                                                       expected_interval_hours = NULL,
                                                       max_gap_to_fill_hours = 24,
                                                       verbose = FALSE) {

  if (!inherits(measurements$datetime, "POSIXct")) {
    measurements$datetime <- as.POSIXct(measurements$datetime)
  }
  if (is.unsorted(measurements$datetime, na.rm = TRUE) || anyNA(measurements$datetime)) {
    measurements <- measurements[order(measurements$datetime), ]
  }

  # Sorted by time, so a pulse's first row is its earliest measurement.
  ids <- measurements$pulse_id
  if (!is.null(ids) && any(!is.na(ids))) {
    first <- !is.na(ids) & !duplicated(ids)
    unique_datetimes <- sort(measurements$datetime[first])
    if (verbose) {
      message(sprintf("    Working with %d pulses (pulse-level detection)",
                      length(unique_datetimes)))
    }
  } else {
    unique_datetimes <- sort(unique(measurements$datetime))
    if (verbose) {
      message(sprintf("    No pulse_id found - using %d unique timestamps",
                      length(unique_datetimes)))
    }
  }

  no_gaps <- function(n_actual) {
    list(
      measurements_complete = measurements,
      gap_report = NULL,
      summary = list(n_actual = n_actual, n_missing = 0, n_filled = 0,
                     n_expected = n_actual, expected_interval_hours = NA,
                     completeness_pct = 100)
    )
  }

  steps <- as.numeric(diff(unique_datetimes), units = "hours")

  if (is.null(expected_interval_hours)) {
    if (length(unique_datetimes) < 2) {
      return(no_gaps(1))
    }
    # Gaps under 5 minutes are steps within a pulse, not between pulses.
    pulse_steps <- steps[steps >= 0.083]
    if (length(pulse_steps) == 0) {
      return(no_gaps(length(unique_datetimes)))
    }
    interval_table <- table(round(pulse_steps, 2))
    expected_interval_hours <- as.numeric(names(interval_table)[which.max(interval_table)])
    if (is.na(expected_interval_hours) || expected_interval_hours <= 0) {
      return(no_gaps(length(unique_datetimes)))
    }
    if (verbose) {
      message(sprintf("    Auto-detected pulse interval: %.2f hours (%.1f minutes)",
                      expected_interval_hours, expected_interval_hours * 60))
    }
  }

  gap <- which(steps > expected_interval_hours * 1.5)
  n_missing <- round(steps[gap] / expected_interval_hours) - 1
  gap <- gap[n_missing > 0]
  n_missing <- n_missing[n_missing > 0]

  gap_report <- NULL
  n_filled <- 0
  if (length(gap) > 0) {
    gap_report <- data.frame(
      gap_start = unique_datetimes[gap],
      gap_end = unique_datetimes[gap + 1],
      n_missing = n_missing,
      duration_hours = steps[gap],
      filled = steps[gap] <= max_gap_to_fill_hours
    )
    n_filled <- sum(n_missing[gap_report$filled])
  }

  n_actual <- length(unique_datetimes)
  n_missing_total <- as.integer(sum(n_missing))
  n_expected <- n_actual + n_filled

  if (verbose) {
    message(sprintf("      Gaps found: %d; missing pulses: %d (%d fillable); completeness %.1f%%",
                    length(gap), n_missing_total, n_filled,
                    if (n_expected > 0) 100 * n_actual / n_expected else 100))
  }

  list(
    measurements_complete = measurements,
    gap_report = gap_report,
    summary = list(
      n_actual = n_actual,
      n_missing = n_missing_total,
      n_filled = n_filled,
      n_expected = n_expected,
      expected_interval_hours = expected_interval_hours,
      # Unrounded: the display layer rounds.
      completeness_pct = if (n_expected > 0) 100 * n_actual / n_expected else 100
    )
  )
}


#' Calculate Validation Summary Statistics
#'
#' @param heat_pulse_data A heat_pulse_data object
#' @param issues Character vector of issues
#' @param warnings Character vector of warnings
#' @return List with summary statistics
#' @keywords internal
#' @noRd
calculate_validation_summary <- function(heat_pulse_data, issues, warnings) {

  summary_stats <- list(
    n_issues = length(issues),
    n_warnings = length(warnings),
    n_diagnostics = if ("diagnostics" %in% names(heat_pulse_data)) nrow(heat_pulse_data$diagnostics) else 0,
    n_measurements = if ("measurements" %in% names(heat_pulse_data)) nrow(heat_pulse_data$measurements) else 0
  )

  # Add data quality metrics - IMPROVED VERSION
  # Now accounts for missing pulses if gap detection was run
  if ("measurements" %in% names(heat_pulse_data)) {
    meas <- heat_pulse_data$measurements
    temp_cols <- intersect(c("do", "di", "uo", "ui"), names(meas))

    # Add gap detection summary if available (do this first)
    if (!is.null(heat_pulse_data$gap_detection)) {
      gap_sum <- heat_pulse_data$gap_detection$summary
      summary_stats$n_actual_pulses <- gap_sum$n_actual
      summary_stats$n_missing_pulses <- gap_sum$n_missing
      summary_stats$n_filled_pulses <- gap_sum$n_filled
      summary_stats$n_expected_pulses <- gap_sum$n_expected
      summary_stats$pulse_completeness <- gap_sum$completeness_pct / 100  # Convert to fraction
    }

    if (length(temp_cols) > 0) {
      # If gap detection was run and found missing pulses, use pulse completeness for all sensors
      # because missing pulses means all sensors are missing data for those time points
      if (!is.null(heat_pulse_data$gap_detection) &&
          !is.null(summary_stats$n_missing_pulses) &&
          summary_stats$n_missing_pulses > 0) {
        # All sensors have the same completeness as pulse completeness
        completeness <- rep(summary_stats$pulse_completeness, length(temp_cols))
        names(completeness) <- temp_cols
        summary_stats$data_completeness <- completeness
        summary_stats$overall_completeness <- summary_stats$pulse_completeness
      } else {
        # No missing pulses - calculate completeness from NA values in existing data
        completeness <- sapply(temp_cols, function(col) {
          1 - sum(is.na(meas[[col]])) / nrow(meas)
        })
        summary_stats$data_completeness <- completeness
        summary_stats$overall_completeness <- mean(completeness)
      }
    }
  }

  return(summary_stats)
}
