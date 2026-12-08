# R/03b_wound_correction.R
# Wound correction functions for heat pulse velocity measurements
# Based on ICT International SFM1 User Manual and Burgess et al. (2001)

#' @importFrom dplyr %>% filter select mutate left_join case_when
NULL

# =============================================================================
# WOUND CORRECTION COEFFICIENT LOOKUP TABLES
# Based on ICT Manual Appendix 23.1, derived from Swanson & Whitfield (1981)
# Modified by Burgess et al. (2001) for symmetric probe configurations
# =============================================================================

#' Wound Correction Coefficients for 5mm Probe Spacing
#'
#' Lookup table for wound correction coefficients at standard 5mm probe spacing.
#' Linear coefficient (B) provides excellent fit (r^2 > 0.998) for most applications.
#'
#' @format Data frame with columns:
#'   \describe{
#'     \item{wound_diameter_cm}{Wound diameter in cm (drill bit size)}
#'     \item{b}{Polynomial coefficient b}
#'     \item{c}{Polynomial coefficient c}
#'     \item{d}{Polynomial coefficient d}
#'     \item{B_linear}{Linear correction coefficient (recommended)}
#'     \item{r_squared}{R^2 for linear approximation}
#'   }
#'
#' @details
#' Coefficients apply correction: Vc = B \* Vh (linear) or Vc = b\*Vh + c\*Vh^2 + d\*Vh^3 (polynomial)
#'
#' @references
#' Burgess S.S.O., Adams M.A., Turner N.C., Beverly C.R., Ong C.K., Khan A.A.H.
#'   & Bleby T.M. (2001) An improved heat pulse method to measure low and
#'   reverse rates of sap flow in woody plants. *Tree Physiology* 21, 589-598.
#'   \doi{10.1093/treephys/21.9.589}
#'
#' ICT International (2020) *SFM1 Sap Flow Meter User Manual*, version 5.2,
#'   appendix 23.1.
#'
#' @keywords internal
#' @noRd
wound_coefficients_5mm <- data.frame(
  wound_diameter_cm = c(0.17, 0.18, 0.19, 0.20, 0.21, 0.22, 0.23, 0.24, 0.25, 0.26, 0.27, 0.28, 0.29, 0.30),
  b = c(1.6821, 1.7304, 1.7961, 1.8558, 1.9181, 1.9831, 2.0509, 2.0973, 2.1681, 2.2231, 2.2980, 2.3760, 2.4401, 2.5232),
  c = c(-0.0015, -0.0013, -0.0016, -0.0018, -0.0021, -0.0024, -0.0028, -0.0030, -0.0034, -0.0037, -0.0041, -0.0046, -0.0050, -0.0055),
  d = c(0.0002, 0.0002, 0.0002, 0.0003, 0.0003, 0.0004, 0.0004, 0.0005, 0.0006, 0.0006, 0.0007, 0.0008, 0.0009, 0.0010),
  B_linear = c(1.7283, 1.7853, 1.8568, 1.9216, 1.9891, 2.0594, 2.1326, 2.1825, 2.2586, 2.3176, 2.3978, 2.4813, 2.5497, 2.6383),
  r_squared = c(0.9993, 0.9992, 0.9991, 0.9990, 0.9989, 0.9988, 0.9987, 0.9987, 0.9986, 0.9985, 0.9984, 0.9983, 0.9982, 0.9982),
  stringsAsFactors = FALSE
)

#' Wound Correction Coefficients for 6mm Probe Spacing
#'
#' Lookup table for wound correction coefficients at legacy 6mm probe spacing.
#'
#' @format Same structure as wound_coefficients_5mm
#' @keywords internal
#' @noRd
wound_coefficients_6mm <- data.frame(
  wound_diameter_cm = c(0.17, 0.18, 0.19, 0.20, 0.21, 0.22, 0.23, 0.24, 0.25, 0.26, 0.27, 0.28, 0.29, 0.30),
  b = c(1.6565, 1.7076, 1.7701, 1.8292, 1.8909, 1.9553, 2.0225, 2.0685, 2.1386, 2.1931, 2.2673, 2.3447, 2.4082, 2.4907),
  c = c(-0.0014, -0.0014, -0.0017, -0.0019, -0.0022, -0.0025, -0.0029, -0.0031, -0.0034, -0.0038, -0.0042, -0.0047, -0.0052, -0.0057),
  d = c(0.0002, 0.0002, 0.0002, 0.0003, 0.0003, 0.0004, 0.0004, 0.0005, 0.0005, 0.0006, 0.0007, 0.0008, 0.0008, 0.0010),
  B_linear = c(1.7023, 1.7585, 1.8265, 1.8905, 1.9572, 2.0267, 2.0991, 2.1482, 2.2259, 2.2817, 2.3639, 2.4467, 2.5144, 2.5985),
  r_squared = c(0.9993, 0.9992, 0.9991, 0.9990, 0.9989, 0.9988, 0.9987, 0.9987, 0.9986, 0.9985, 0.9984, 0.9984, 0.9983, 0.9983),
  stringsAsFactors = FALSE
)

# =============================================================================
# TEMPORAL WOUND DIAMETER CALCULATION
# =============================================================================

#' Calculate Time-Varying Wound Diameter
#'
#' Calculates wound diameter for given timestamps using linear interpolation
#' or segmented models. Accounts for wound expansion over time.
#'
#' @param timestamps POSIXct vector of measurement timestamps
#' @param wound_config List or WoodProperties object containing wound configuration.
#' @return Numeric vector of wound diameters (cm) for each timestamp
#' @keywords internal
#' @noRd
calc_wound_diameter <- function(timestamps, wound_config) {

  if (!inherits(timestamps, "POSIXct")) stop("timestamps must be POSIXct")
  if (inherits(wound_config, "WoodProperties")) wound_config <- wound_config$wound_correction
  if (!is.list(wound_config)) stop("wound_config must be a list or WoodProperties object")
  if (is.null(wound_config$drill_bit_diameter_mm)) stop("wound_config must contain drill_bit_diameter_mm")

  wound_addition <- if (is.null(wound_config$wound_addition_mm)) 0.3 else wound_config$wound_addition_mm
  base_diameter_mm <- wound_config$drill_bit_diameter_mm + 2 * wound_addition

  # =========================================================================
  # MODEL B: Measured Wound Sizes Per Period (Step Function)
  # =========================================================================
  if (!is.null(wound_config$wound_at_reinstall_mm)) {
    wound_at_reinstall_mm <- wound_config$wound_at_reinstall_mm

    if (!is.null(wound_config$reinstall_dates)) {
      reinstall_dates <- as.POSIXct(wound_config$reinstall_dates)

      # VALIDATION: Model B MUST have one more diameter than reinstall dates
      if (length(wound_at_reinstall_mm) != length(reinstall_dates) + 1) {
        stop(sprintf("wound_at_reinstall_mm must have length = length(reinstall_dates) + 1. Expected %d, got %d.",
                    length(reinstall_dates) + 1, length(wound_at_reinstall_mm)))
      }
      if (is.unsorted(reinstall_dates)) stop("reinstall_dates must be in chronological order")

      # Using findInterval with rightmost.closed = FALSE:
      # x < vec[1] -> 0 (Period 1)
      # vec[1] <= x < vec[2] -> 1 (Period 2)
      # Map to wound_at_reinstall_mm indices (1-based)
      period_indices <- findInterval(timestamps, reinstall_dates, rightmost.closed = FALSE) + 1
      wound_diameter_mm <- wound_at_reinstall_mm[period_indices]
    } else {
      if (length(wound_at_reinstall_mm) != 1) stop("wound_at_reinstall_mm must have length 1 when no reinstall_dates provided")
      wound_diameter_mm <- rep(wound_at_reinstall_mm[1], length(timestamps))
    }
    return(wound_diameter_mm / 10)
  }

  # =========================================================================
  # MODEL A: Constant Healing Rate (Sawtooth Pattern)
  # =========================================================================

  # Determine installation starts
  if (!is.null(wound_config$reinstall_dates)) {
    reinstall_dates <- as.POSIXct(wound_config$reinstall_dates)
    if (is.unsorted(reinstall_dates)) stop("reinstall_dates must be in chronological order")

    if (!is.null(wound_config$initial_date)) {
      initial_date <- as.POSIXct(wound_config$initial_date)
      installation_starts <- c(initial_date, reinstall_dates)
    } else {
      installation_starts <- reinstall_dates
    }
  } else {
    if (!is.null(wound_config$initial_date)) {
      installation_starts <- as.POSIXct(wound_config$initial_date)
    } else {
      # Static default
      return(rep(base_diameter_mm / 10, length(timestamps)))
    }
  }

  # Determine growth rates per period
  # We need a start date, end date, and final diameter for EACH period.
  n_periods <- length(installation_starts)
  period_rates <- rep(0, n_periods)
  
  # 1. Calculate rate for the LAST period (using experiment final measurement)
  if (!is.null(wound_config$final_diameter_mm) && !is.null(wound_config$final_date)) {
    final_date <- as.POSIXct(wound_config$final_date)
    last_start <- installation_starts[n_periods]
    if (final_date > last_start) {
      days <- as.numeric(difftime(final_date, last_start, units = "days"))
      if (days > 0) {
        period_rates[n_periods] <- (wound_config$final_diameter_mm - base_diameter_mm) / days
      }
    }
  }
  
  # 2. Calculate rates for EARLIER periods (using measured diameters at removal)
  if (n_periods > 1 && !is.null(wound_config$reinstall_measured_diameters)) {
    # reinstall_measured_diameters[1] corresponds to period 1 end (at reinstall_dates[1])
    for (i in 1:(n_periods - 1)) {
      start <- installation_starts[i]
      end <- installation_starts[i + 1] # The next reinstallation is the end of this period
      days <- as.numeric(difftime(end, start, units = "days"))
      if (days > 0 && i <= length(wound_config$reinstall_measured_diameters)) {
        diam <- wound_config$reinstall_measured_diameters[i]
        if (!is.na(diam)) {
          period_rates[i] <- (diam - base_diameter_mm) / days
        }
      }
    }
  } else if (n_periods > 1) {
    # If no intermediate diameters, extrapolate the last period's rate backwards
    # (Matches user's suggestion of "recalculating the gradient")
    period_rates[1:(n_periods - 1)] <- period_rates[n_periods]
  }

  # Map timestamps to periods and apply correct rates
  period_idx <- findInterval(timestamps, installation_starts, rightmost.closed = FALSE)
  period_idx[period_idx == 0] <- 1
  
  current_starts <- installation_starts[period_idx]
  current_rates <- period_rates[period_idx]

  # Growth rate is 0 before initial_date
  before_initial <- timestamps < installation_starts[1]
  if (any(before_initial)) current_rates[before_initial] <- 0

  days_elapsed <- as.numeric(difftime(timestamps, current_starts, units = "days"))
  # Cap negative days
  days_elapsed <- pmax(0, days_elapsed)

  wound_diameter_mm <- base_diameter_mm + (days_elapsed * current_rates)

  # Cap at final diameter for the VERY LAST period only
  if (!is.null(wound_config$final_date) && !is.null(wound_config$final_diameter_mm)) {
    final_date <- as.POSIXct(wound_config$final_date)
    last_period_mask <- period_idx == n_periods
    after_final <- timestamps > final_date & last_period_mask
    if (any(after_final)) wound_diameter_mm[after_final] <- wound_config$final_diameter_mm
  }

  return(wound_diameter_mm / 10)
}

# =============================================================================
# COEFFICIENT TABLES BY NEEDLE SPACING
# =============================================================================

#' Wound coefficient tables
#'
#' The published Burgess et al. (2001) tables for 5 mm and 6 mm spacing, plus
#' tables for other spacings made with the package's numerical wound model
#' (`data-raw/wound_coefficients.R`, stored in
#' `inst/extdata/wound_coefficients_modelled.csv`). Each table carries
#' attributes `source`, `spacing_mm` and, for modelled tables,
#' `needle_diameter_mm` and `pulse_s`.
#'
#' @return Named list of data frames, names such as `"5mm"` and `"7.5mm"`.
#' @keywords internal
#' @noRd
wound_coefficient_tables <- function() {
  if (is.null(.sapfluxr_cache$wound_tables)) {
    published <- list("5mm" = wound_coefficients_5mm, "6mm" = wound_coefficients_6mm)
    for (nm in names(published)) {
      attr(published[[nm]], "source") <- "Burgess et al. (2001)"
      attr(published[[nm]], "spacing_mm") <- as.numeric(sub("mm$", "", nm))
    }
    modelled <- list()
    path <- system.file("extdata", "wound_coefficients_modelled.csv",
                        package = "sapfluxr")
    if (nzchar(path)) {
      m <- utils::read.csv(path, stringsAsFactors = FALSE)
      for (nm in unique(m$table)) {
        rows <- m[m$table == nm, ]
        tbl <- rows[c("wound_diameter_cm", "b", "c", "d", "B_linear", "r_squared")]
        rownames(tbl) <- NULL
        attr(tbl, "source") <- "sapfluxr wound model"
        attr(tbl, "spacing_mm") <- rows$spacing_mm[1]
        attr(tbl, "needle_diameter_mm") <- rows$needle_diameter_mm[1]
        attr(tbl, "pulse_s") <- rows$pulse_s[1]
        modelled[[nm]] <- tbl
      }
    }
    .sapfluxr_cache$wound_tables <- c(published, modelled)
  }
  .sapfluxr_cache$wound_tables
}

#' Name of the wound coefficient table for a needle spacing
#'
#' @param spacing_cm Heater-to-sensor distance, cm.
#' @return Table name such as `"5mm"` or `"7.5mm"`.
#' @keywords internal
#' @noRd
wound_table_name <- function(spacing_cm) {
  paste0(round(spacing_cm * 10, 1), "mm")
}

# =============================================================================
# MAIN WOUND CORRECTION FUNCTION
# =============================================================================

#' @keywords internal
#' @noRd
get_wound_correction_coefficient <- function(wound_diameter, probe_spacing = "5mm") {
  coef_table <- wound_coefficient_tables()[[probe_spacing]]
  if (is.null(coef_table)) {
    stop("No wound coefficient table called \"", probe_spacing, "\".", call. = FALSE)
  }
  
  # Interpolate all coefficients
  # Using rule = 2 to extrapolate with the nearest value if outside range
  b_vec <- approx(x = coef_table$wound_diameter_cm, y = coef_table$b, xout = wound_diameter, rule = 2)$y
  c_vec <- approx(x = coef_table$wound_diameter_cm, y = coef_table$c, xout = wound_diameter, rule = 2)$y
  d_vec <- approx(x = coef_table$wound_diameter_cm, y = coef_table$d, xout = wound_diameter, rule = 2)$y
  B_vec <- approx(x = coef_table$wound_diameter_cm, y = coef_table$B_linear, xout = wound_diameter, rule = 2)$y

  if (any(wound_diameter < min(coef_table$wound_diameter_cm), na.rm = TRUE)) {
    warning("Some wound diameters below table minimum. Using minimum coefficients.")
  }
  if (any(wound_diameter > max(coef_table$wound_diameter_cm), na.rm = TRUE)) {
    warning("Some wound diameters above table maximum. Using maximum coefficients.")
  }
  
  return(list(
    b = b_vec,
    c = c_vec,
    d = d_vec,
    B = B_vec
  ))
}

