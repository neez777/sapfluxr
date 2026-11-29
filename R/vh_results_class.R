# Shared construction and validation of vh_results objects.
#
# Every import path that produces velocities without running
# calc_heat_pulse_velocity() (logger-summary files today; Campbell and custom
# probe exports later) builds its result through new_vh_results(), so the
# columns and attributes downstream functions rely on are identical regardless
# of where the data came from.

#' Columns every vh_results object carries, in order
#'
#' @return Character vector of column names.
#' @keywords internal
#' @noRd
vh_results_columns <- function() {
  c("datetime", "pulse_id", "method", "sensor_position",
    "Vh_cm_hr_raw", "Vh_cm_hr", "Vs_cm_hr", "temp_ratio", "prepulse_temp_c",
    "hrm_window_start_sec", "hrm_window_end_sec",
    "mhr_upstream_peak_sec", "mhr_downstream_peak_sec", "tmax_peak_time_sec",
    "quality_flag")
}

#' Construct a vh_results object from pre-computed velocities
#'
#' @param data Data frame with the columns returned by `vh_results_columns()`,
#'   optionally followed by extra columns such as `deployment_id`.
#' @param diffusivity Thermal diffusivity (cm^2/s) that produced `Vh_cm_hr_raw`.
#' @param probe_spacing Probe spacing (cm) that produced `Vh_cm_hr_raw`.
#' @param baseline_method Label for how the pre-pulse baseline was obtained.
#' @param pre_pulse Pre-pulse window length in seconds, or `NA_real_`.
#' @param attrs Named list of extra attributes to attach.
#'
#' @return `data` with class `c("vh_results", "data.frame")` and the standard
#'   calculation attributes.
#' @keywords internal
#' @noRd
new_vh_results <- function(data,
                           diffusivity,
                           probe_spacing = 0.5,
                           baseline_method = NA_character_,
                           pre_pulse = NA_real_,
                           attrs = list()) {

  if (!is.data.frame(data)) stop("data must be a data frame")

  missing_cols <- setdiff(vh_results_columns(), names(data))
  if (length(missing_cols) > 0) {
    stop("vh_results is missing required column(s): ",
         paste(missing_cols, collapse = ", "))
  }
  if (!inherits(data$datetime, "POSIXct")) stop("datetime must be POSIXct")
  if (!all(data$sensor_position %in% c("outer", "inner"))) {
    stop("sensor_position must be 'outer' or 'inner'")
  }
  if (!is.numeric(diffusivity) || length(diffusivity) != 1 ||
      is.na(diffusivity) || diffusivity <= 0) {
    stop("diffusivity must be a single positive number")
  }

  data <- as.data.frame(data, stringsAsFactors = FALSE)
  rownames(data) <- NULL
  class(data) <- c("vh_results", "data.frame")

  attr(data, "diffusivity") <- diffusivity
  attr(data, "probe_spacing") <- probe_spacing
  attr(data, "baseline_method") <- baseline_method
  attr(data, "pre_pulse") <- pre_pulse
  attr(data, "current_vh_column") <- "Vh_cm_hr_raw"
  attr(data, "corrections_applied") <- character(0)

  for (nm in names(attrs)) attr(data, nm) <- attrs[[nm]]

  data
}

#' Copy non-structural attributes between vh_results objects
#'
#' Row subsetting a data frame drops custom attributes; this restores them.
#'
#' @param from Object whose attributes are copied.
#' @param to Object that receives them (its names and row names are kept).
#' @return `to`, with the attributes of `from` and the class of `from`.
#' @keywords internal
#' @noRd
copy_vh_attributes <- function(from, to) {
  keep <- setdiff(names(attributes(from)), c("names", "row.names", "class"))
  for (nm in keep) attr(to, nm) <- attr(from, nm)
  class(to) <- class(from)
  to
}
