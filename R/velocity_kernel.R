
#' Calculate velocity for single pulse
#'
#' @param pulse_data Pre-filtered data frame for this pulse
#' @param pulse_id ID of pulse to process
#' @param parameters List of parameters (`diffusivity`, `probe_spacing`, `L`,
#'   `H`, `tp_1`, `HRM_start`, `HRM_end`, `pre_pulse`, and optionally
#'   `HRM_averaging` and `HRM_timing`)
#' @param methods Character vector of methods
#' @param baseline_method Pre-pulse baseline method.
#' @return Data frame with results for this pulse
#' @keywords internal
#' @noRd
calc_vh_single_pulse <- function(pulse_data, pulse_id, parameters, methods,
                                  baseline_method = NULL) {

  # Data is already filtered by pulse_id, just validate
  if (is.null(pulse_data) || nrow(pulse_data) == 0) {
    stop("No data found for pulse ID: ", pulse_id)
  }

  # Check required temperature columns
  temp_cols <- c("do", "di", "uo", "ui")
  missing_cols <- setdiff(temp_cols, names(pulse_data))
  if (length(missing_cols) > 0) {
    stop("Missing temperature columns: ", paste(missing_cols, collapse = ", "))
  }

  # Extract parameters
  diffusivity <- parameters$diffusivity
  probe_spacing <- parameters$probe_spacing
  L <- parameters$L
  H <- parameters$H
  tp_1 <- parameters$tp_1
  HRM_start <- parameters$HRM_start
  HRM_end <- parameters$HRM_end
  pre_pulse <- parameters$pre_pulse
  HRM_averaging <- parameters$HRM_averaging %||% "ratio_of_means"
  HRM_timing <- parameters$HRM_timing %||% "pulse_end"

  # Detect sampling interval from timestamps
  sampling_interval <- 1.0
  if (nrow(pulse_data) >= 2 && "datetime" %in% names(pulse_data)) {
    time_diffs <- as.numeric(difftime(pulse_data$datetime[2:min(5, nrow(pulse_data))],
                                       pulse_data$datetime[1:(min(5, nrow(pulse_data)) - 1)],
                                       units = "secs"))
    median_diff <- stats::median(time_diffs)
    # Only use detected interval if positive (datetimes may be identical within a pulse)
    if (!is.na(median_diff) && median_diff > 0) {
      sampling_interval <- median_diff
    }
  }

  # Convert pre_pulse (seconds) to row count
  pre_pulse_rows <- round(pre_pulse / sampling_interval)

  baselines <- calculate_baseline(
    pulse_data        = pulse_data,
    pre_pulse_rows    = pre_pulse_rows,
    method            = baseline_method,
    sampling_interval = sampling_interval
  )

  # OPTIMISATION: Use C++ for preprocessing (delta temps, ratios, peak finding)
  preprocessed <- preprocess_pulse_data_cpp(
    do_vec            = pulse_data$do,
    di_vec            = pulse_data$di,
    uo_vec            = pulse_data$uo,
    ui_vec            = pulse_data$ui,
    baseline_values   = c(baselines$do, baselines$di, baselines$uo, baselines$ui),
    pre_pulse_rows    = pre_pulse_rows,
    sampling_interval = sampling_interval
  )

  # Extract preprocessed results
  deltaT_do <- preprocessed$deltaT_do
  deltaT_di <- preprocessed$deltaT_di
  deltaT_uo <- preprocessed$deltaT_uo
  deltaT_ui <- preprocessed$deltaT_ui
  peak_info <- preprocessed$peak_info

  # Time since the heat pulse started, s: pre-pulse samples are negative and
  # the first sample after the pre-pulse period is 0, as in the C++ peak
  # times. The HRM window is counted from the end of the pulse ("pulse_end",
  # ICT International / Sap Flow Tool) or its start ("pulse_start"). Half a
  # sample of slack picks the nearest samples when the interval is inexact.
  tp <- (seq_len(nrow(pulse_data)) - 1L - pre_pulse_rows) * sampling_interval
  offset <- if (identical(HRM_timing, "pulse_end")) tp_1 else 0
  HRM_period <- tp >= HRM_start + offset - sampling_interval / 2 &
    tp < HRM_end + offset - sampling_interval / 2

  # Initialize results
  method_results <- list()

  # Heat Ratio Method (HRM) - Use C++ implementation
  if ("HRM" %in% methods) {
    hrm_results <- calc_hrm_cpp(deltaT_do, deltaT_di, deltaT_uo, deltaT_ui,
                                HRM_period, tp, diffusivity, probe_spacing,
                                identical(HRM_averaging, "ratio_of_means"))
    method_results[["HRM"]] <- hrm_results
  }

  # Maximum Heat Ratio (MHR) - Use C++ implementation
  if ("MHR" %in% methods) {
    mhr_results <- calc_mhr_cpp(deltaT_do, deltaT_di, deltaT_uo, deltaT_ui,
                                diffusivity, probe_spacing, pre_pulse_rows,
                                sampling_interval)
    method_results[["MHR"]] <- mhr_results
  }

  # T-max methods - Use C++ implementations
  if ("Tmax_Coh" %in% methods) {
    tmax_coh_results <- calc_tmax_coh_cpp(deltaT_do, deltaT_di, diffusivity,
                                          probe_spacing, pre_pulse_rows,
                                          sampling_interval)
    method_results[["Tmax_Coh"]] <- tmax_coh_results
  }

  if ("Tmax_Klu" %in% methods) {
    tmax_klu_results <- calc_tmax_klu_cpp(deltaT_do, deltaT_di, diffusivity,
                                          probe_spacing, tp_1, pre_pulse_rows,
                                          sampling_interval)
    method_results[["Tmax_Klu"]] <- tmax_klu_results
  }

  # OPTIMISATION: Preallocate result data frame for much faster assembly
  # Old approach: Create separate data.frame for each method/sensor (slow)
  # New approach: Preallocate vectors and create single data.frame (fast)

  datetime_pulse <- pulse_data$datetime[1]
  n_results <- length(method_results) * 2  # 2 sensors per method

  # Representative pre-pulse temperatures per radial position (from the baselines
  # computed above). Used downstream for the Becker & Edwards sap-flux
  # conversion. Outer = mean(downstream-outer, upstream-outer); inner likewise.
  prepulse_temp_outer <- mean(c(baselines$do, baselines$uo), na.rm = TRUE)
  prepulse_temp_inner <- mean(c(baselines$di, baselines$ui), na.rm = TRUE)

  # Preallocate result vectors
  res_datetime <- rep(datetime_pulse, n_results)
  res_pulse_id <- rep(pulse_id, n_results)
  res_method <- character(n_results)
  res_sensor_position <- character(n_results)
  res_Vh_cm_hr <- numeric(n_results)
  res_temp_ratio <- numeric(n_results)
  res_prepulse_temp <- numeric(n_results)

  # Method-specific window columns (explicit naming)
  res_hrm_window_start <- rep(NA_real_, n_results)
  res_hrm_window_end <- rep(NA_real_, n_results)

  res_mhr_upstream_peak <- rep(NA_real_, n_results)
  res_mhr_downstream_peak <- rep(NA_real_, n_results)

  res_tmax_peak_time <- rep(NA_real_, n_results)

  # Fill in results (2 rows per method: outer and inner)
  idx <- 1
  for (method_name in names(method_results)) {
    method_result <- method_results[[method_name]]

    # Outer sensor
    res_method[idx] <- method_name
    res_sensor_position[idx] <- "outer"
    res_Vh_cm_hr[idx] <- method_result$outer
    res_temp_ratio[idx] <- if (is.null(method_result$temp_ratio_outer)) NA_real_ else method_result$temp_ratio_outer
    res_prepulse_temp[idx] <- prepulse_temp_outer

    # Populate method-specific window columns
    if (method_name == "HRM") {
      res_hrm_window_start[idx] <- method_result$window_start_outer
      res_hrm_window_end[idx] <- method_result$window_end_outer
    } else if (method_name == "MHR") {
      res_mhr_upstream_peak[idx] <- method_result$window_start_outer
      res_mhr_downstream_peak[idx] <- method_result$window_end_outer
    } else if (method_name %in% c("Tmax_Coh", "Tmax_Klu")) {
      res_tmax_peak_time[idx] <- method_result$calc_time_outer
    }

    idx <- idx + 1

    # Inner sensor
    res_method[idx] <- method_name
    res_sensor_position[idx] <- "inner"
    res_Vh_cm_hr[idx] <- method_result$inner
    res_temp_ratio[idx] <- if (is.null(method_result$temp_ratio_inner)) NA_real_ else method_result$temp_ratio_inner
    res_prepulse_temp[idx] <- prepulse_temp_inner

    # Populate method-specific window columns
    if (method_name == "HRM") {
      res_hrm_window_start[idx] <- method_result$window_start_inner
      res_hrm_window_end[idx] <- method_result$window_end_inner
    } else if (method_name == "MHR") {
      res_mhr_upstream_peak[idx] <- method_result$window_start_inner
      res_mhr_downstream_peak[idx] <- method_result$window_end_inner
    } else if (method_name %in% c("Tmax_Coh", "Tmax_Klu")) {
      res_tmax_peak_time[idx] <- method_result$calc_time_inner
    }

    idx <- idx + 1
  }

  # Create single data frame (much faster than bind_rows on many small frames)
  result_df <- data.frame(
    datetime = res_datetime,
    pulse_id = res_pulse_id,
    method = res_method,
    sensor_position = res_sensor_position,
    Vh_cm_hr_raw = res_Vh_cm_hr,  # Raw uncorrected values
    Vh_cm_hr = res_Vh_cm_hr,      # "Current" pointer (starts as copy of raw)
    Vs_cm_hr = res_Vh_cm_hr,      # Best available estimate (updated by each correction step)
    temp_ratio = res_temp_ratio,
    prepulse_temp_c = res_prepulse_temp,  # Representative pre-pulse temperature (Becker & Edwards)

    # Method-specific window columns (explicit naming eliminates ambiguity)
    hrm_window_start_sec = res_hrm_window_start,
    hrm_window_end_sec = res_hrm_window_end,

    mhr_upstream_peak_sec = res_mhr_upstream_peak,
    mhr_downstream_peak_sec = res_mhr_downstream_peak,

    tmax_peak_time_sec = res_tmax_peak_time,

    stringsAsFactors = FALSE
  )

  return(result_df)
}

# Method-specific calculation functions
# NOTE: These R-based functions are superseded by C++ implementations
# (calc_hrm_cpp, calc_mhr_cpp, calc_tmax_coh_cpp, calc_tmax_klu_cpp)
# They are kept for reference and as fallback if needed.

# ==============================================================================
# sDMA (Selectable Dual Method Approach) - REMOVED
#
# sDMA functionality has been temporarily extracted from the active workflow
# and parked in R/04j_sdma_methods.R for future implementation.
#
# FUTURE POSITION: Between wound correction (Step 4) and flux density (Step 5)
# WILL APPLY TO: Corrected velocities (Vc) after spacing and wound corrections
#
# The code is fully functional and preserved. It will be re-integrated after:
# - Quality control implementation
# - Wound correction implementation
# - Gap filling / interpolation
#
# See: R/04j_sdma_methods.R for the complete parked implementation
# See: SDMA_EXTRACTION_STATUS.md for extraction status and plan
# ==============================================================================

