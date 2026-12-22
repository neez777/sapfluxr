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
  
  # 2. Calculate rates for EARLIER periods. A wound measured when the probe was
  # taken out (reinstall_measured_diameters[i], at the end of period i) sets
  # that period's rate; a period without one (NA, or no value given) grows at
  # the last period's rate.
  if (n_periods > 1) {
    measured <- wound_config$reinstall_measured_diameters
    for (i in seq_len(n_periods - 1L)) {
      period_rates[i] <- period_rates[n_periods]
      diam <- if (i <= length(measured)) measured[i] else NA_real_
      days <- as.numeric(difftime(installation_starts[i + 1L], installation_starts[i],
                                  units = "days"))
      if (!is.na(diam) && days > 0) {
        period_rates[i] <- (diam - base_diameter_mm) / days
      }
    }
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
# COEFFICIENT TABLES BY NEEDLE SPACING AND DIAMETER
# =============================================================================

#' Published wound coefficient tables
#'
#' The Burgess et al. (2001) tables for 5 mm and 6 mm needle spacing (1.3 mm
#' stainless steel needles). Each carries the attributes `source` and
#' `spacing_mm`.
#'
#' @return Named list of data frames, `"5mm"` and `"6mm"`.
#' @keywords internal
#' @noRd
wound_coefficient_tables <- function() {
  published <- list("5mm" = wound_coefficients_5mm, "6mm" = wound_coefficients_6mm)
  for (nm in names(published)) {
    attr(published[[nm]], "source") <- "Burgess et al. (2001)"
    attr(published[[nm]], "spacing_mm") <- as.numeric(sub("mm$", "", nm))
  }
  published
}

#' Modelled wound coefficient grid
#'
#' Coefficients from the sapfluxrwound package's numerical wound model for
#' needle spacings of 7.5 and 8 mm and needle diameters of 1.0 to 2.0 mm
#' (0.1 mm steps): stainless steel needles, a 2 s pulse, and wound widths from
#' the needle diameter to 0.40 cm. Copied by `data-raw/wound_coefficients.R`
#' to `inst/extdata/wound_coefficients_grid.csv`.
#'
#' @return Data frame with `spacing_mm`, `needle_diameter_mm`, `pulse_s`,
#'   `wound_diameter_cm`, `b`, `c`, `d`, `B_linear`, `r_squared` and `source`.
#' @keywords internal
#' @noRd
wound_coefficient_grid <- function() {
  if (is.null(.sapfluxr_cache$wound_grid)) {
    path <- system.file("extdata", "wound_coefficients_grid.csv", package = "sapfluxr")
    if (!nzchar(path)) {
      stop("The modelled wound coefficients are missing from the sapfluxr installation.",
           call. = FALSE)
    }
    .sapfluxr_cache$wound_grid <- utils::read.csv(path)
  }
  .sapfluxr_cache$wound_grid
}

#' Names accepted by correct_wound(coefficients = )
#'
#' @return Character vector: the published tables, then each modelled spacing.
#' @keywords internal
#' @noRd
wound_coefficient_choices <- function() {
  spacings <- sort(unique(wound_coefficient_grid()$spacing_mm))
  c(names(wound_coefficient_tables()), paste0(spacings, "mm"))
}

#' Coefficients at given wound widths from one table
#'
#' Linear interpolation between wound widths. Widths outside the table take
#' the nearest row's coefficients.
#'
#' @param tbl Data frame with `wound_diameter_cm`, `b`, `c`, `d`, `B_linear`.
#' @param wound_diameter Wound widths, cm.
#' @return List `b`, `c`, `d`, `B`, with logical attributes `below` and
#'   `above` marking widths outside the table.
#' @keywords internal
#' @noRd
table_coefficients <- function(tbl, wound_diameter) {
  at <- function(col) {
    stats::approx(tbl$wound_diameter_cm, tbl[[col]], xout = wound_diameter, rule = 2)$y
  }
  out <- list(b = at("b"), c = at("c"), d = at("d"), B = at("B_linear"))
  attr(out, "below") <- !is.na(wound_diameter) & wound_diameter < min(tbl$wound_diameter_cm)
  attr(out, "above") <- !is.na(wound_diameter) & wound_diameter > max(tbl$wound_diameter_cm)
  out
}

#' Warn when wound widths fall outside a coefficient table
#'
#' @param below,above Logical vectors from table_coefficients().
#' @param lo,hi Smallest and largest wound width in the table, cm.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
warn_wound_range <- function(below, above, lo, hi) {
  if (any(below)) {
    warning(sprintf(paste0("Some wound diameters below table minimum (%.2f cm). ",
                           "Using minimum coefficients."), lo), call. = FALSE)
  }
  if (any(above)) {
    warning(sprintf(paste0("Some wound diameters above table maximum (%.2f cm). ",
                           "Using maximum coefficients."), hi), call. = FALSE)
  }
  invisible(NULL)
}

#' Coefficients from a published table
#'
#' @param wound_diameter Wound widths, cm.
#' @param probe_spacing Table name, `"5mm"` or `"6mm"`.
#' @return List `b`, `c`, `d`, `B`.
#' @keywords internal
#' @noRd
get_wound_correction_coefficient <- function(wound_diameter, probe_spacing = "5mm") {
  coef_table <- wound_coefficient_tables()[[probe_spacing]]
  if (is.null(coef_table)) {
    stop("No wound coefficient table called \"", probe_spacing, "\".", call. = FALSE)
  }
  out <- table_coefficients(coef_table, wound_diameter)
  warn_wound_range(attr(out, "below"), attr(out, "above"),
                   min(coef_table$wound_diameter_cm), max(coef_table$wound_diameter_cm))
  attributes(out) <- list(names = names(out))
  out
}

#' Coefficients from the modelled grid
#'
#' Bilinear interpolation between the neighbouring needle spacings and needle
#' diameters, each corner interpolated linearly in wound width. Because the
#' corrected velocity is linear in the coefficients, this is the same as
#' interpolating the corrected velocities.
#'
#' @param wound_diameter Wound widths, cm.
#' @param spacing_mm Needle spacing, mm, within the grid.
#' @param needle_mm Needle diameter, mm, within the grid.
#' @return List `b`, `c`, `d`, `B`.
#' @keywords internal
#' @noRd
modelled_wound_coefficients <- function(wound_diameter, spacing_mm, needle_mm) {
  g <- wound_coefficient_grid()
  corners <- function(v, grid) {
    i <- findInterval(v, grid, rightmost.closed = TRUE)
    i <- min(max(i, 1L), length(grid) - 1L)
    w <- (v - grid[i]) / (grid[i + 1L] - grid[i])
    at <- grid[c(i, i + 1L)]
    wt <- c(1 - w, w)
    keep <- wt > 1e-9
    list(at = at[keep], w = wt[keep])
  }
  s <- corners(spacing_mm, sort(unique(g$spacing_mm)))
  n <- corners(needle_mm, sort(unique(g$needle_diameter_mm)))

  out <- list(b = 0, c = 0, d = 0, B = 0)
  below <- above <- rep(FALSE, length(wound_diameter))
  lo <- -Inf
  hi <- Inf
  for (i in seq_along(s$at)) {
    for (j in seq_along(n$at)) {
      tbl <- g[abs(g$spacing_mm - s$at[i]) < 1e-6 &
                 abs(g$needle_diameter_mm - n$at[j]) < 1e-6, , drop = FALSE]
      co <- table_coefficients(tbl, wound_diameter)
      w <- s$w[i] * n$w[j]
      for (k in names(out)) out[[k]] <- out[[k]] + w * co[[k]]
      below <- below | attr(co, "below")
      above <- above | attr(co, "above")
      lo <- max(lo, min(tbl$wound_diameter_cm))
      hi <- min(hi, max(tbl$wound_diameter_cm))
    }
  }
  warn_wound_range(below, above, lo, hi)
  out
}

#' Tolerances for matching coefficients to a probe
#'
#' @return List with `spacing_tolerance_mm` and `needle_tolerance_mm`.
#' @keywords internal
#' @noRd
wound_tolerances <- function() get_analysis_param("wound_coefficients")

#' Which wound coefficients a probe would use
#'
#' Tells you whether [correct_wound()] has coefficients for a needle spacing
#' and needle diameter. sapfluxr has the published tables for 5 and 6 mm
#' spacing (Burgess et al. 2001, 1.3 mm needles), and modelled coefficients
#' for 7.5 to 8 mm spacing with 1.0 to 2.0 mm needles. For any other
#' symmetrical probe, the companion package
#' [sapfluxrwound](https://github.com/neez777/sapfluxrwound) makes a
#' coefficient file, and `code` holds the commands to run.
#'
#' @param spacing Distance from the heater to each sensor needle, mm, or a
#'   `sapflow` object, to check the probe spacing its velocities use.
#' @param needle_diameter Needle diameter, mm. `NULL` takes the `sapflow`
#'   object's probe's, or 1.3 mm.
#'
#' @return A list:
#'   \describe{
#'     \item{status}{`"covered"`; `"nearest needle"` when the spacing is
#'       covered but only for needles of another diameter, which
#'       [correct_wound()] uses with a warning; or `"not covered"`, when it
#'       stops.}
#'     \item{message}{What that means for this probe.}
#'     \item{code}{R commands that make a coefficient file for the probe, or
#'       `NULL` when it is covered.}
#'   }
#' @seealso [correct_wound()], [read_wound_coefficients()]
#' @export
#'
#' @examples
#' wound_coverage(5)$status
#'
#' vine <- wound_coverage(7, needle_diameter = 1.3)
#' vine$message
#' cat(vine$code, sep = "\n")
wound_coverage <- function(spacing, needle_diameter = NULL) {
  tol <- wound_tolerances()
  if (inherits(spacing, "sapflow")) {
    x <- spacing
    tol <- config_value(x, "wound_coefficients", default = tol)
    needle_diameter <- needle_diameter %||% probe_needle_diameter(x$tree$probe)
    spacing_cm <- x$tree$velocity_parameters$probe_spacing %||%
      x$tree$probe$required_parameters$x
    if (is.null(spacing_cm)) {
      stop("Probe spacing is unknown: supply `probe` to sapflow().", call. = FALSE)
    }
    spacing <- spacing_cm * 10
  }
  spacing <- positive_number(spacing, "spacing")
  needle <- positive_number(needle_diameter %||% 1.3, "needle_diameter")
  match <- match_wound_coefficients(spacing, needle, tol)
  match[c("status", "message", "code")]
}

#' Match a probe geometry to the coefficients sapfluxr has
#'
#' @param spacing_mm,needle_mm Probe geometry, mm.
#' @param tol Tolerances, as from `wound_tolerances()`.
#' @return List with `status`, `message` and `code` (see [wound_coverage()]),
#'   `table` (a published table's name, or `NULL`), and the `spacing_mm` and
#'   `needle_mm` to read the coefficients at.
#' @keywords internal
#' @noRd
match_wound_coefficients <- function(spacing_mm, needle_mm, tol = wound_tolerances()) {
  code <- c(
    'remotes::install_github("neez777/sapfluxrwound")',
    sprintf("coefs <- sapfluxrwound::wound_coefficients(spacing = %s, needle_diameter = %s)",
            format(round(spacing_mm, 2)), format(round(needle_mm, 2))),
    sprintf('sapfluxrwound::save_wound_coefficients(coefs, "wound_%smm_needle_%smm.csv")',
            format(round(spacing_mm, 2)), format(round(needle_mm, 2)))
  )
  sp <- paste(format(round(spacing_mm, 2)), "mm")
  nd <- paste(format(round(needle_mm, 2)), "mm")
  near <- function(a, b, by) abs(a - b) <= by + 1e-9
  out <- function(status, message, table = NULL, spacing = spacing_mm, needle = needle_mm) {
    list(status = status, message = message,
         code = if (status == "covered") NULL else code,
         table = table, spacing_mm = spacing, needle_mm = needle)
  }

  published <- wound_coefficient_tables()
  at <- vapply(published, attr, numeric(1), "spacing_mm")
  hit <- which(near(spacing_mm, at, tol$spacing_tolerance_mm))
  if (length(hit) > 0L) {
    name <- names(published)[hit[1]]
    if (near(needle_mm, 1.3, tol$needle_tolerance_mm)) {
      return(out("covered", sprintf(
        "Needle spacing of %s uses the published coefficients (Burgess et al. 2001).", sp
      ), table = name, needle = 1.3))
    }
    return(out("nearest needle", sprintf(
      paste0("The published coefficients for %s needle spacing are for 1.3 mm needles, ",
             "and these are %s. The sapfluxrwound package makes coefficients for them."),
      sp, nd
    ), table = name, needle = 1.3))
  }

  g <- wound_coefficient_grid()
  spacings <- range(g$spacing_mm)
  needles <- range(g$needle_diameter_mm)
  if (spacing_mm < spacings[1] - tol$spacing_tolerance_mm - 1e-9 ||
      spacing_mm > spacings[2] + tol$spacing_tolerance_mm + 1e-9) {
    return(out("not covered", sprintf(
      paste0("There are no wound coefficients for %s needle spacing: sapfluxr has them ",
             "for 5, 6 and %g to %g mm. The sapfluxrwound package makes them for other ",
             "symmetrical probes."),
      sp, spacings[1], spacings[2]
    )))
  }
  at_spacing <- min(max(spacing_mm, spacings[1]), spacings[2])
  at_needle <- min(max(needle_mm, needles[1]), needles[2])
  if (abs(at_needle - needle_mm) > 1e-9) {
    return(out("nearest needle", sprintf(
      paste0("The coefficients for %s needle spacing are for %.1f to %.1f mm needles, and ",
             "these are %s, so those for %.1f mm are used. The sapfluxrwound package makes ",
             "coefficients for them."),
      sp, needles[1], needles[2], nd, at_needle
    ), spacing = at_spacing, needle = at_needle))
  }
  out("covered", sprintf(
    "Needle spacing of %s with %s needles uses modelled coefficients (sapfluxrwound).", sp, nd
  ), spacing = at_spacing)
}

#' Wound coefficients for a probe geometry
#'
#' Chooses the published Burgess et al. (2001) table for 5 mm and 6 mm needle
#' spacing, and the modelled grid, interpolated at the needle spacing and
#' diameter, for 7.5 to 8 mm.
#'
#' @param wound_diameter Wound widths, cm.
#' @param spacing_cm Heater-to-sensor distance, cm.
#' @param needle_mm Needle diameter, mm.
#' @param coefficients `NULL` to choose from `spacing_cm`, a name from
#'   wound_coefficient_choices() such as `"5mm"` or `"7.5mm"`, the path of a
#'   coefficient file, or a table.
#' @param tol Tolerances, as from `wound_tolerances()`.
#' @return List `b`, `c`, `d`, `B` and `info` (`coefficients`, `source`,
#'   `spacing_mm`, `needle_diameter_mm`).
#' @keywords internal
#' @noRd
wound_coefficients_for <- function(wound_diameter, spacing_cm, needle_mm,
                                   coefficients = NULL, tol = wound_tolerances()) {
  if (is.data.frame(coefficients)) {
    return(own_wound_coefficients(wound_diameter, spacing_cm, needle_mm, coefficients,
                                  tol = tol))
  }
  if (is_coefficient_file(coefficients)) {
    return(own_wound_coefficients(wound_diameter, spacing_cm, needle_mm,
                                  read_wound_coefficients(coefficients),
                                  name = basename(coefficients), tol = tol))
  }
  choices <- wound_coefficient_choices()
  if (is.null(coefficients)) {
    use <- match_wound_coefficients(spacing_cm * 10, needle_mm, tol)
    how <- paste0("\n  ", paste(use$code, collapse = "\n  "),
                  "\nthen give the file to correct_wound(coefficients = ).")
    if (use$status == "not covered") {
      stop(use$message, "\nTo use the nearest instead, give `coefficients` (one of ",
           paste0("\"", choices, "\"", collapse = ", "), "). To make them, run:", how,
           call. = FALSE)
    }
    if (use$status == "nearest needle") {
      warning(use$message, " Run:", how, call. = FALSE)
    }
  } else {
    if (!is.character(coefficients) || length(coefficients) != 1L ||
        is.na(coefficients) || !(coefficients %in% choices)) {
      stop("`coefficients` must be NULL, one of ",
           paste0("\"", choices, "\"", collapse = ", "),
           ", the path of a coefficient file (.csv) made by sapfluxrwound, or a table.",
           call. = FALSE)
    }
    spacing_mm <- as.numeric(sub("mm$", "", coefficients))
    if (coefficients %in% names(wound_coefficient_tables())) {
      # A published table asked for by name is used as it is, for any needle.
      use <- list(table = coefficients)
    } else {
      use <- match_wound_coefficients(spacing_mm, needle_mm, tol)
      if (use$status == "nearest needle") warning(use$message, call. = FALSE)
    }
  }

  if (!is.null(use$table)) {
    published <- wound_coefficient_tables()[[use$table]]
    out <- get_wound_correction_coefficient(wound_diameter, use$table)
    out$info <- list(coefficients = use$table, source = attr(published, "source"),
                     spacing_mm = attr(published, "spacing_mm"),
                     needle_diameter_mm = 1.3)
    return(out)
  }
  out <- modelled_wound_coefficients(wound_diameter, use$spacing_mm, use$needle_mm)
  out$info <- list(coefficients = paste0(round(use$spacing_mm, 2), "mm"),
                   source = wound_coefficient_grid()$source[1],
                   spacing_mm = use$spacing_mm, needle_diameter_mm = use$needle_mm)
  out
}

#' Whether `coefficients` names a file rather than a built-in table
#'
#' @param coefficients The argument of [correct_wound()].
#' @return `TRUE` or `FALSE`.
#' @keywords internal
#' @noRd
is_coefficient_file <- function(coefficients) {
  is.character(coefficients) && length(coefficients) == 1L && !is.na(coefficients) &&
    !coefficients %in% wound_coefficient_choices() &&
    (grepl("\\.csv$", coefficients, ignore.case = TRUE) || file.exists(coefficients))
}

#' Read a wound coefficient file
#'
#' Reads and checks a coefficient file saved by
#' `sapfluxrwound::save_wound_coefficients()`. [correct_wound()] reads the
#' file itself when given its path, so this is only needed to look at one.
#'
#' The file is a CSV text file with one row per wound width. It must have the
#' columns `spacing_mm`, `needle_diameter_mm`, `wound_diameter_cm`, `b`, `c`,
#' `d` and `B_linear`. Lines starting with `#` are comments. One file can hold
#' coefficients for several probes.
#'
#' @param file Path of the file.
#' @return A data frame.
#' @seealso [correct_wound()], [wound_coverage()]
#' @export
#'
#' @examples
#' # A small file, as sapfluxrwound writes it
#' file <- tempfile(fileext = ".csv")
#' writeLines(c(
#'   "# Wound correction coefficients for heat ratio method sap flow probes",
#'   "spacing_mm,needle_diameter_mm,wound_diameter_cm,b,c,d,B_linear",
#'   "12,2.4,0.24,1.92,-0.0011,0.00015,1.99",
#'   "12,2.4,0.30,2.21,-0.0020,0.00027,2.31"
#' ), file)
#' read_wound_coefficients(file)
read_wound_coefficients <- function(file) {
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    stop("`file` must be the path of a wound coefficient file.", call. = FALSE)
  }
  if (!file.exists(file)) {
    stop("Can't find the wound coefficient file \"", file, "\".", call. = FALSE)
  }
  tbl <- tryCatch(
    utils::read.csv(file, comment.char = "#", stringsAsFactors = FALSE),
    error = function(e) NULL
  )
  cols <- c("spacing_mm", "needle_diameter_mm", "wound_diameter_cm", "b", "c", "d", "B_linear")
  missing <- setdiff(cols, names(tbl))
  if (length(missing) > 0L) {
    stop("\"", basename(file), "\" is not a wound coefficient file: it has no ",
         paste(missing, collapse = ", "), ". Make one with ",
         "sapfluxrwound::save_wound_coefficients().", call. = FALSE)
  }
  ok <- vapply(tbl[cols], function(v) is.numeric(v) && all(is.finite(v)), logical(1))
  if (!all(ok) || nrow(tbl) == 0L) {
    stop("\"", basename(file), "\" has missing or unreadable numbers",
         if (!all(ok)) paste0(" in ", paste(cols[!ok], collapse = ", ")), ".", call. = FALSE)
  }
  tbl
}

#' Coefficients from the user's own table or file
#'
#' @param wound_diameter Wound widths, cm.
#' @param spacing_cm Probe needle spacing, cm.
#' @param needle_mm Probe needle diameter, mm.
#' @param tbl Data frame with `wound_diameter_cm`, `b`, `c`, `d` and
#'   `B_linear`, and optionally `spacing_mm` and `needle_diameter_mm`. With
#'   coefficients for several probes, the nearest to this one is used.
#' @param name Name recorded for the coefficients.
#' @param tol Tolerances, as from `wound_tolerances()`.
#' @return List `b`, `c`, `d`, `B` and `info`.
#' @keywords internal
#' @noRd
own_wound_coefficients <- function(wound_diameter, spacing_cm, needle_mm, tbl,
                                   name = "table", tol = wound_tolerances()) {
  what <- if (name == "table") "The `coefficients` table" else paste0("\"", name, "\"")
  cols <- c("wound_diameter_cm", "b", "c", "d", "B_linear")
  missing <- setdiff(cols, names(tbl))
  if (length(missing) > 0L) {
    stop(what, " needs the columns ", paste(cols, collapse = ", "),
         " (as made by sapfluxrwound::wound_coefficients()); it has no ",
         paste(missing, collapse = ", "), ".", call. = FALSE)
  }
  tbl <- as.data.frame(tbl)

  spacing_mm <- spacing_cm * 10
  geometry <- c("spacing_mm", "needle_diameter_mm")
  found <- list(spacing_mm = NA_real_, needle_diameter_mm = NA_real_)
  if (all(geometry %in% names(tbl))) {
    probes <- unique(tbl[geometry])
    nearest <- order(round(abs(probes$spacing_mm - spacing_mm), 6),
                     abs(probes$needle_diameter_mm - needle_mm))[1]
    found <- as.list(probes[nearest, ])
    tbl <- tbl[tbl$spacing_mm == found$spacing_mm &
                 tbl$needle_diameter_mm == found$needle_diameter_mm, , drop = FALSE]
    if (abs(found$spacing_mm - spacing_mm) > tol$spacing_tolerance_mm + 1e-9) {
      warning(sprintf("%s is for %g mm needle spacing, but the probe spacing is %g mm.",
                      what, found$spacing_mm, round(spacing_mm, 2)), call. = FALSE)
    }
    if (abs(found$needle_diameter_mm - needle_mm) > tol$needle_tolerance_mm + 1e-9) {
      warning(sprintf("%s is for %g mm needles, but the probe's are %g mm.",
                      what, found$needle_diameter_mm, round(needle_mm, 2)), call. = FALSE)
    }
  }

  ok <- vapply(tbl[cols], function(v) is.numeric(v) && !anyNA(v) && all(is.finite(v)),
               logical(1))
  if (!all(ok) || nrow(tbl) < 2L || anyDuplicated(tbl$wound_diameter_cm) > 0L) {
    stop(what, " needs at least two rows of numbers for a probe, one per wound width.",
         call. = FALSE)
  }
  plain <- tbl[order(tbl$wound_diameter_cm), cols]
  out <- table_coefficients(plain, wound_diameter)
  warn_wound_range(attr(out, "below"), attr(out, "above"),
                   min(plain$wound_diameter_cm), max(plain$wound_diameter_cm))
  attributes(out) <- list(names = names(out))
  out$info <- list(coefficients = name,
                   source = if (is.character(tbl$source)) {
                     paste(unique(tbl$source), collapse = ", ")
                   } else {
                     "user-supplied table"
                   },
                   spacing_mm = found$spacing_mm,
                   needle_diameter_mm = found$needle_diameter_mm)
  out
}
