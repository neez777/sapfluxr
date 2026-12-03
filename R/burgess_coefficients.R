# R/03b_burgess_correction.R
# Burgess Spacing Correction Implementation
# Implements Burgess et al. (2001) probe misalignment correction

#' Burgess Spacing Correction Functions
#'
#' Functions for calculating and applying Burgess correction coefficients.
#'
#' @name burgess_correction
#' @keywords internal
NULL

#' Calculate Burgess Correction Coefficients Using Original Equations
#'
#' Implements the Burgess et al. (2001) correction methodology to calculate
#' correction coefficients (a, b) for a range of zero offsets.
#'
#' @param zero_vh_range Numeric vector of zero offset values (cm/hr).
#'   Default: seq(-10, 10, by = 0.1)
#' @param k Thermal diffusivity (cm^2/s). Default: 0.0025
#' @param x Probe spacing (cm). Default: 0.5
#' @param t Measurement time (sec). Default: 80
#' @param zero_offset_range Alias for zero_vh_range (for backward compatibility).
#' @param resolution Step size for zero_vh_range if zero_offset_range is used.
#'
#' @return A data frame with columns:
#'   \item{zero_vh}{Zero offset value (cm/hr)}
#'   \item{coef_a}{Slope coefficient}
#'   \item{coef_b}{Intercept coefficient}
#'   \item{range_type}{"modeled" (|zero_vh| <= 5) or "extrapolated" (|zero_vh| > 5)}
#'
#' @details
#' **Correction Formula:**
#'
#' \code{Corrected_Vh = a * Vh + b}
#'
#' **Coefficient Calculation:**
#'
#' For |zero_vh| <= 5 cm/hr (modeled range):
#' \itemize{
#'   \item Uses Burgess equations to simulate probe misalignment
#'   \item Calculates corrected velocities for range of test values
#'   \item Fits linear model to derive coefficients
#' }
#'
#' For |zero_vh| > 5 cm/hr (extrapolated range):
#' \itemize{
#'   \item Uses simple 1:1 offset correction
#'   \item \code{a = 1, b = -zero_vh}
#'   \item Less reliable - major probe misalignment indicated
#' }
#'
#' **Default Parameters:**
#'
#' Based on ICT SFM1x standard configuration:
#' \itemize{
#'   \item Probe spacing: +/-0.5 cm
#'   \item Thermal diffusivity: 0.0025 cm^2/s (typical sapwood)
#'   \item Measurement time: 80 seconds (HRM analysis window)
#' }
#'
#' @references
#' Burgess S.S.O., Adams M.A., Turner N.C., Beverly C.R., Ong C.K., Khan A.A.H.
#'   & Bleby T.M. (2001) An improved heat pulse method to measure low and
#'   reverse rates of sap flow in woody plants. *Tree Physiology* 21, 589-598.
#'   \doi{10.1093/treephys/21.9.589}
#'
#' @family spacing correction functions
#' @keywords internal
#' @noRd
calculate_burgess_coefficients <- function(zero_vh_range = seq(-10, 10, by = 0.1),
                                           k = 0.0025,
                                           x = 0.5,
                                           t = 80,
                                           zero_offset_range = NULL,
                                           resolution = NULL) {

  # Handle alias arguments
  if (!is.null(zero_offset_range)) {
    if (is.null(resolution)) resolution <- 0.1
    zero_vh_range <- seq(zero_offset_range[1], zero_offset_range[2], by = resolution)
  }

  # Input validation
  if (!is.numeric(zero_vh_range) || length(zero_vh_range) == 0) {
    stop("zero_vh_range must be a non-empty numeric vector")
  }

  if (k <= 0) stop("k (thermal diffusivity) must be positive")
  if (x <= 0) stop("x (probe spacing) must be positive")
  if (t <= 0) stop("t (measurement time) must be positive")

  n <- length(zero_vh_range)
  coef_a <- numeric(n)
  coef_b <- numeric(n)

  for (i in seq_along(zero_vh_range)) {

    zero_vh <- zero_vh_range[i]

    if (abs(zero_vh) > 5) {
      # Extrapolated range: use 1:1 offset
      coef_a[i] <- 1
      coef_b[i] <- -zero_vh

    } else {
      # Modeled range: use Burgess equations with analytical coefficient calculation

      # Reverse engineer the temperature ratio that caused this zero offset
      # Using: V_raw = (k/x) * ln(ratio) * 3600
      # Therefore: ln(ratio) = (V * x) / (k * 3600)
      ln_ratio <- (zero_vh * x) / (k * 3600)

      # Check for extreme values
      if (abs(ln_ratio) > 100) {
        # Extreme value - use extrapolation instead
        coef_a[i] <- 1
        coef_b[i] <- -zero_vh
        next
      }

      # Solve for probe misalignment using Burgess quadratic
      # x1^2 - x2^2 = 4kt * ln(ratio)
      misalignment_term <- 4 * k * t * ln_ratio

      # Scenario 1: Assume x1 (downstream) is misaligned
      # x1^2 = 4kt*ln + x2^2
      x2_s1 <- x  # Assume upstream correctly placed
      term_s1 <- misalignment_term + x2_s1^2

      # Scenario 2: Assume x2 (upstream) is misaligned
      # x2^2 = x1^2 - 4kt*ln
      x1_s2 <- x  # Assume downstream correctly placed
      term_s2 <- x1_s2^2 - misalignment_term

      # Initialize calculations
      x1_s1 <- NA; valid_s1 <- FALSE
      x2_s2 <- NA; valid_s2 <- FALSE

      # Check if geometrically valid
      if (term_s1 > 0) {
        x1_s1 <- sqrt(term_s1)
        valid_s1 <- TRUE
      }

      if (term_s2 > 0) {
        x2_s2 <- sqrt(term_s2)
        valid_s2 <- TRUE
      }

      # If neither scenario is valid, use extrapolation
      if (!valid_s1 && !valid_s2) {
        coef_a[i] <- 1
        coef_b[i] <- -zero_vh
        next
      }

      # Calculate coefficients analytically (no regression needed!)
      # For a given misalignment, the relationship V_corr = a*V_raw + b is exact
      # where:
      #   a = (2*x_nominal) / (x1 + x2)  [sensitivity correction]
      #   b = -(x2^2 - x1^2) / (2*t*(x1+x2)) * 3600  [geometric offset - FIXED with 2*t]
      calc_coefficients <- function(x1, x2) {
        # Slope: ratio of nominal to actual probe spacing
        # Using 2*x because the full spacing is x_down + x_up
        slope <- (2 * x) / (x1 + x2)

        # Intercept: geometric correction term
        # FIXED: Now includes factor of 2 in denominator (2*t instead of t)
        intercept <- (x2^2 - x1^2) / (2 * t * (x1 + x2)) * 3600

        return(c(slope = slope, intercept = intercept))
      }

      # Calculate for both scenarios
      if (valid_s1) {
        coeffs_s1 <- calc_coefficients(x1_s1, x2_s1)
      } else {
        coeffs_s1 <- c(NA, NA)
      }

      if (valid_s2) {
        coeffs_s2 <- calc_coefficients(x1_s2, x2_s2)
      } else {
        coeffs_s2 <- c(NA, NA)
      }

      # Average coefficients from both scenarios (when both valid)
      # This acknowledges we don't know which probe is misaligned
      if (valid_s1 && valid_s2) {
        coef_a[i] <- mean(c(coeffs_s1[1], coeffs_s2[1]))
        coef_b[i] <- mean(c(coeffs_s1[2], coeffs_s2[2]))
      } else if (valid_s1) {
        coef_a[i] <- coeffs_s1[1]
        coef_b[i] <- coeffs_s1[2]
      } else if (valid_s2) {
        coef_a[i] <- coeffs_s2[1]
        coef_b[i] <- coeffs_s2[2]
      }
    }
  }

  lookup_table <- data.frame(
    zero_vh = zero_vh_range,
    coef_a = coef_a,
    coef_b = coef_b,
    range_type = ifelse(abs(zero_vh_range) > 5, "extrapolated", "modeled"),
    stringsAsFactors = FALSE
  )

  # Add metadata as attributes
  attr(lookup_table, "k_assumed") <- k
  attr(lookup_table, "x_nominal") <- x
  attr(lookup_table, "t_measurement") <- t
  attr(lookup_table, "method") <- "Burgess et al. (2001)"

  class(lookup_table) <- c("burgess_lookup", "data.frame")

  return(lookup_table)
}

#' Get Spacing Correction Coefficients for Zero Offset
#'
#' Looks up Burgess correction coefficients for a given zero offset value.
#' Provides warnings based on severity of probe misalignment.
#'
#' @param zero_vh Zero offset value (cm/hr)
#' @param lookup_table Burgess coefficient lookup table from
#'   \code{\link{calculate_burgess_coefficients}}
#' @param zero_offset Alias for zero_vh (for backward compatibility).
#' @param verbose Print warning messages (default: TRUE).
#'
#' @return A list containing:
#'   \item{coef_a}{Slope coefficient for correction}
#'   \item{coef_b}{Intercept coefficient for correction}
#'   \item{zero_vh}{Input zero offset}
#'   \item{range_type}{"modeled" or "extrapolated"}
#'   \item{severity}{"none", "minor", "moderate", or "severe"}
#'   \item{warning}{Warning message (if applicable)}
#'   \item{correction_formula}{Formula string for reference}
#'
#' @details
#' **Severity Assessment:**
#'
#' \describe{
#'   \item{|zero_vh| <= 1 cm/hr}{**None/Minor** - Typical for field installations}
#'   \item{|zero_vh| 1-3 cm/hr}{**Minor** - Acceptable, correction reliable}
#'   \item{|zero_vh| 3-5 cm/hr}{**Moderate** - Significant misalignment, elevated uncertainty}
#'   \item{|zero_vh| 5-10 cm/hr}{**Severe** - Major misalignment, correction uses extrapolation}
#'   \item{|zero_vh| > 10 cm/hr}{**Critical** - Data should be discarded, reinstall probes}
#' }
#'
#' @examples
#' \dontrun{
#' # Create lookup table
#' lookup <- calculate_burgess_coefficients()
#'
#' # Get coefficients for zero offset = 0.8 cm/hr
#' correction <- get_correction_coefficients(0.8, lookup)
#'
#' print(correction$correction_formula)
#' # "Vh_corrected = 1.0234 * Vh - 0.8192"
#' }
#'
#' @family spacing correction functions
#' @keywords internal
#' @noRd
get_correction_coefficients <- function(zero_vh, lookup_table, zero_offset = NULL, verbose = TRUE) {

  # Handle alias arguments
  if (!is.null(zero_offset)) {
    zero_vh <- zero_offset
  }

  # Input validation
  if (!is.numeric(zero_vh) || length(zero_vh) != 1) {
    stop("zero_vh must be a single numeric value")
  }

  if (!inherits(lookup_table, "burgess_lookup") && !is.data.frame(lookup_table)) {
    stop("lookup_table must be a burgess_lookup object or data frame")
  }

  required_cols <- c("zero_vh", "coef_a", "coef_b", "range_type")
  missing_cols <- setdiff(required_cols, names(lookup_table))
  if (length(missing_cols) > 0) {
    stop("lookup_table missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  # Validate zero offset range
  if (abs(zero_vh) > 10) {
    stop(
      "Zero offset ", zero_vh, " cm/hr exceeds maximum correctable range (+/-10 cm/hr).\n",
      "  Probe misalignment is too severe - data should be discarded.\n",
      "  Recommendation: Reinstall probes and recollect data."
    )
  }

  # Find matching row (allow small tolerance for floating point comparison)
  tolerance <- 0.05
  match_idx <- which(abs(lookup_table$zero_vh - zero_vh) < tolerance)

  if (length(match_idx) == 0) {
    stop("Zero offset ", zero_vh, " not found in lookup table.\n",
         "  Available range: ", min(lookup_table$zero_vh), " to ",
         max(lookup_table$zero_vh), " cm/hr")
  }

  # Use closest match
  match_row <- lookup_table[match_idx[1], ]

  # Extract coefficients
  coef_a <- match_row$coef_a
  coef_b <- match_row$coef_b
  range_type <- match_row$range_type

  # Generate warnings based on severity
  warning_msg <- NULL
  severity <- "none"

  if (abs(zero_vh) > 5) {
    severity <- "severe"
    warning_msg <- paste(
      "Zero offset", zero_vh, "cm/hr exceeds modeled range (+/-5 cm/hr).",
      "\n  Correction uses extrapolated 1:1 offset.",
      "\n  Treat results with caution - major probe misalignment indicated.",
      "\n  Recommendation: Verify installation and consider reinstalling probes."
    )
    warning(warning_msg, call. = FALSE)

  } else if (abs(zero_vh) > 3) {
    severity <- "moderate"
    warning_msg <- paste(
      "Zero offset", zero_vh, "cm/hr indicates significant probe misalignment.",
      "\n  Correction is within modeled range but uncertainty is elevated.",
      "\n  Recommendation: Verify installation quality and document in metadata."
    )
    warning(warning_msg, call. = FALSE)

  } else if (abs(zero_vh) > 1) {
    severity <- "minor"
    warning_msg <- paste(
      "Zero offset", zero_vh, "cm/hr indicates minor probe misalignment.",
      "\n  Correction is reliable - typical for field installations."
    )
    message(warning_msg)
  }

  return(list(
    coef_a = coef_a,
    coef_b = coef_b,
    zero_vh = zero_vh,
    range_type = range_type,
    severity = severity,
    warning = warning_msg,
    correction_formula = paste0(
      "Vh_corrected = ",
      round(coef_a, 4), " * Vh + ",
      round(coef_b, 4)
    )
  ))
}

#' Apply Spacing Correction Per Segment (Changepoint-Based)
#'
#' Applies spacing correction separately to each segment defined by changepoints,
#' calculating separate zero offsets and Burgess coefficients for each period.
#' This accounts for probe movement or alignment changes over time.
#'
#' @param vh_data Data frame containing velocity data
#' @param changepoints Vector of changepoint dates (Date class) dividing the time series
#' @param sensor_position Sensor position to correct ("outer" or "inner")
#' @param method Method to correct (default: "HRM")
#' @param method_col Name of method column (default: "method")
#' @param vh_col Name of velocity column (default: "Vh_cm_hr")
#' @param k_assumed Assumed thermal diffusivity (cm^2/s) (default: 0.0025)
#' @param probe_spacing Probe spacing (cm) (default: 0.5)
#' @param measurement_time Measurement time (sec) (default: 80)
#' @param lookup_table Optional pre-calculated Burgess lookup table
#' @param baseline_overrides Optional named list of manual baseline values per segment.
#'   List names should be segment IDs ("1", "2", etc.). If a segment ID is not in
#'   the list, baseline is auto-detected as minimum Vh in that segment.
#'   Example: \code{list("1" = 0.8, "3" = 1.2)} overrides segments 1 and 3,
#'   auto-detects segment 2. Default: NULL (all segments auto-detect).
#' @param create_new_col Logical, whether to create new corrected column (default: TRUE)
#' @param verbose Logical, whether to print progress messages (default: TRUE)
#'
#' @return A list containing:
#'   \item{vh_corrected}{Data frame with spacing corrections applied}
#'   \item{segment_results}{List of correction results per segment}
#'   \item{metadata}{List containing correction metadata}
#'
#' @details
#' **Changepoint-Based Correction:**
#'
#' This function divides the time series into segments at changepoints and applies
#' independent spacing corrections to each segment. This is necessary when:
#' \itemize{
#'   \item Tree swelling after rain causes probe misalignment
#'   \item Tree shrinkage during drought moves probes
#'   \item Physical disturbance shifts probe positions
#'   \item Seasonal changes affect probe contact
#' }
#'
#' **Workflow Per Segment:**
#' \enumerate{
#'   \item Identify data within segment boundaries
#'   \item Calculate baseline (minimum) velocity for that segment
#'   \item Look up Burgess correction coefficients
#'   \item Apply segment-specific correction
#' }
#'
#' @examples
#' \dontrun{
#' # Detect changepoints
#' daily_min <- calculate_daily_minima(vh_results)
#' cpt_result <- detect_changepoints(daily_min)
#'
#' # Apply segment-based correction
#' correction_result <- apply_spacing_correction_per_segment(
#'   vh_data = vh_results,
#'   changepoints = cpt_result$changepoints,
#'   sensor_position = "outer",
#'   method = "HRM"
#' )
#' }
#'
#' @family spacing correction functions
