# Missing pulses in ICT raw-temperature files

#' Detect Missing Pulses in Diagnostic Data
#'
#' Finds gaps between consecutive pulse times. The expected interval is the
#' median gap; a gap longer than 1.5 intervals holds
#' `round(gap / interval) - 1` missing pulses.
#'
#' @param diagnostics Data frame with `datetime` and `pulse_id` columns.
#' @return List with `expected_interval_sec`, `n_gaps`, `total_missing` and
#'   `gaps` (a list with one entry per gap, or `NULL`).
#' @keywords internal
#' @noRd
detect_missing_pulses <- function(diagnostics) {

  none <- list(expected_interval_sec = NA, n_gaps = 0, total_missing = 0,
               gaps = NULL)
  if (nrow(diagnostics) < 2) {
    return(none)
  }

  # Seconds, whatever the spacing: diff() on POSIXct picks its own units.
  time_diffs <- as.numeric(diff(diagnostics$datetime), units = "secs")
  expected_interval_sec <- stats::median(time_diffs, na.rm = TRUE)
  none$expected_interval_sec <- expected_interval_sec

  after <- which(time_diffs > 1.5 * expected_interval_sec)
  n_missing <- round(time_diffs[after] / expected_interval_sec) - 1
  after <- after[n_missing > 0]
  n_missing <- n_missing[n_missing > 0]
  if (length(after) == 0) {
    return(none)
  }

  gaps <- lapply(seq_along(after), function(g) {
    i <- after[g]
    list(
      after_row = i,
      n_missing = n_missing[g],
      gap_start = diagnostics$datetime[i],
      gap_end = diagnostics$datetime[i + 1],
      gap_duration_sec = time_diffs[i]
    )
  })

  list(
    expected_interval_sec = expected_interval_sec,
    n_gaps = length(gaps),
    total_missing = sum(n_missing),
    gaps = gaps
  )
}

#' Insert Placeholder Rows for Missing Pulses
#'
#' Adds one diagnostics row per missing pulse, spaced at the expected interval
#' after the pulse before the gap, with the same columns as `diagnostics` (all
#' `NA` except `datetime`). All pulse ids are then renumbered in time order.
#'
#' @param diagnostics Original diagnostics data frame.
#' @param missing_info Result of `detect_missing_pulses()`.
#' @return Diagnostics with placeholder rows and an `is_missing_pulse` column.
#' @keywords internal
#' @noRd
insert_missing_pulse_rows <- function(diagnostics, missing_info) {

  diagnostics$is_missing_pulse <- FALSE
  if (missing_info$total_missing == 0) {
    return(diagnostics)
  }

  interval_sec <- missing_info$expected_interval_sec
  missing_times <- unlist(lapply(missing_info$gaps, function(gap) {
    as.numeric(gap$gap_start) + seq_len(gap$n_missing) * interval_sec
  }))

  # Placeholders take the table's own columns, so no stray columns appear.
  placeholders <- diagnostics[rep(NA_integer_, length(missing_times)), , drop = FALSE]
  rownames(placeholders) <- NULL
  placeholders$datetime <- as.POSIXct(missing_times, origin = "1970-01-01", tz = "UTC")
  placeholders$is_missing_pulse <- TRUE

  complete <- rbind(diagnostics, placeholders)
  complete <- complete[order(complete$datetime), , drop = FALSE]
  rownames(complete) <- NULL
  complete$pulse_id <- seq_len(nrow(complete))
  complete
}

#' Apply Updated pulse_ids to Measurements
#'
#' Maps each measurement's original pulse id to the renumbered id of the same
#' pulse (matched by pulse time) after placeholders were inserted.
#'
#' @param measurements Measurements with the original pulse ids.
#' @param original_diagnostics Diagnostics before placeholders were inserted.
#' @param complete_diagnostics Diagnostics from `insert_missing_pulse_rows()`.
#' @return Measurements with renumbered pulse ids, `datetime` first.
#' @keywords internal
#' @noRd
apply_pulse_ids_to_measurements <- function(measurements, original_diagnostics,
                                            complete_diagnostics) {
  real <- complete_diagnostics[!complete_diagnostics$is_missing_pulse, , drop = FALSE]
  new_id <- real$pulse_id[match(as.numeric(original_diagnostics$datetime),
                                as.numeric(real$datetime))]
  measurements$pulse_id <- new_id[match(measurements$pulse_id,
                                        original_diagnostics$pulse_id)]

  n_unmatched <- sum(is.na(measurements$pulse_id))
  if (n_unmatched > 0) {
    warning(sprintf("%d measurements could not be mapped to new pulse_ids",
                    n_unmatched))
  }

  others <- setdiff(names(measurements), c("datetime", "pulse_id"))
  measurements[, c("datetime", "pulse_id", others), drop = FALSE]
}
