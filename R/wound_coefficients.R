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
  wound_diameter_cm = c(0.17, 0.18, 0.19, 0.20, 0.21, 0.22, 0.23, 0.24, 0.26, 0.28, 0.30),
  b = c(1.6821, 1.7304, 1.7961, 1.8558, 1.9181, 1.9831, 2.0509, 2.0973, 2.2231, 2.3760, 2.5232),
  c = c(-0.0015, -0.0013, -0.0016, -0.0018, -0.0021, -0.0024, -0.0028, -0.0030, -0.0037, -0.0046, -0.0055),
  d = c(0.0002, 0.0002, 0.0002, 0.0003, 0.0003, 0.0004, 0.0004, 0.0005, 0.0006, 0.0008, 0.0010),
  B_linear = c(1.7283, 1.7853, 1.8568, 1.9216, 1.9891, 2.0594, 2.1326, 2.1825, 2.3176, 2.4813, 2.6383),
  r_squared = c(0.9993, 0.9992, 0.9991, 0.9990, 0.9989, 0.9988, 0.9987, 0.9987, 0.9985, 0.9983, 0.9982),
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
  wound_diameter_cm = c(0.17, 0.18, 0.19, 0.20, 0.21, 0.22, 0.23, 0.24, 0.26, 0.28, 0.30),
  b = c(1.6565, 1.7077, 1.7701, 1.8292, 1.8909, 1.9554, 2.0226, 2.0685, 2.1932, 2.3448, 2.4908),
  c = c(-0.0014, -0.0014, -0.0017, -0.0019, -0.0022, -0.0025, -0.0029, -0.0031, -0.0038, -0.0047, -0.0057),
  d = c(0.0002, 0.0002, 0.0002, 0.0003, 0.0003, 0.0004, 0.0004, 0.0005, 0.0006, 0.0008, 0.0010),
  B_linear = c(1.7023, 1.7585, 1.8265, 1.8905, 1.9572, 2.0267, 2.0991, 2.1482, 2.2817, 2.4467, 2.5985),
  r_squared = c(0.9993, 0.9992, 0.9991, 0.9990, 0.9989, 0.9988, 0.9987, 0.9987, 0.9985, 0.9984, 0.9983),
  stringsAsFactors = FALSE
)

# =============================================================================
# TEMPORAL WOUND DIAMETER CALCULATION
# =============================================================================

#' Wound diameter over time
#'
#' With a measured `wound_diameter_mm`, that width: one value, or one for each
#' period between reinstallations. Otherwise the wound starts each period at the
#' drill bit's width plus the wound addition on each side, and grows evenly to
#' the width measured at the end of it. The last period's growth rate, from
#' `removed` and `final_wound_diameter_mm`, is used for an earlier period with
#' no measurement. Before the first installation and after `removed` the width
#' does not change.
#'
#' @param timestamps `POSIXct` times.
#' @param installation The tree settings' `installation` section, with its dates
#'   as `POSIXct` and `wound_addition_mm` filled in.
#' @return Numeric vector of wound diameters (cm), one per time.
#' @keywords internal
#' @noRd
calc_wound_diameter <- function(timestamps, installation) {
  reinstalled <- installation$reinstalled
  if (is.unsorted(reinstalled)) {
    stop("The reinstallation dates must be in order, earliest first.", call. = FALSE)
  }

  measured <- installation$wound_diameter_mm
  if (!is.null(measured)) {
    expected <- length(reinstalled) + 1L
    if (length(measured) != expected || anyNA(measured)) {
      stop("wound_diameter_mm needs ", expected, " value", if (expected > 1L) "s",
           if (expected > 1L) ", one for each period between reinstallations",
           "; it has ", sum(!is.na(measured)), ".", call. = FALSE)
    }
    # A reading at the time of a reinstallation belongs to the new period.
    period <- if (expected > 1L) findInterval(timestamps, reinstalled) + 1L else 1L
    return(rep_len(measured[period], length(timestamps)) / 10)
  }

  start_mm <- installation$drill_bit_diameter_mm + 2 * installation$wound_addition_mm
  starts <- c(installation$installed, reinstalled)
  if (length(starts) == 0L) return(rep(start_mm / 10, length(timestamps)))

  n_periods <- length(starts)
  days_between <- function(from, to) as.numeric(difftime(to, from, units = "days"))
  final_mm <- installation$final_wound_diameter_mm
  removed <- installation$removed
  has_final <- !is.null(final_mm) && !is.null(removed)

  # mm per day in each period, the last one first.
  last_rate <- 0
  if (has_final && removed > starts[n_periods]) {
    last_rate <- (final_mm - start_mm) / days_between(starts[n_periods], removed)
  }
  rates <- rep(last_rate, n_periods)
  at_removal <- installation$wound_when_removed_mm
  for (i in seq_len(min(length(at_removal), n_periods - 1L))) {
    days <- days_between(starts[i], starts[i + 1L])
    if (!is.na(at_removal[i]) && days > 0) rates[i] <- (at_removal[i] - start_mm) / days
  }

  period <- pmax(1L, findInterval(timestamps, starts))
  days <- pmax(0, days_between(starts[period], timestamps))
  width_mm <- start_mm + days * rates[period]
  if (has_final) {
    width_mm[which(timestamps > removed & period == n_periods)] <- final_mm
  }
  width_mm / 10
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
#' @return List with `spacing_tolerance_mm`, `needle_tolerance_mm` and
#'   `diffusivity_tolerance_percent`.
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
#' coefficient file, and `code` holds the commands to run. For a `sapflow`
#' object, the commands ask for coefficients at the thermal diffusivity its
#' velocities were calculated with.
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
  k <- NULL
  if (inherits(spacing, "sapflow")) {
    x <- spacing
    k <- velocity_diffusivity(x)
    tol <- config_value(x, "wound_coefficients", default = tol)
    needle_diameter <- needle_diameter %||% x$tree$probe$needle_diameter_mm
    spacing_cm <- x$tree$velocity_parameters$probe_spacing %||%
      probe_spacing_cm(x$tree$probe)
    if (is.null(spacing_cm)) {
      stop("Probe spacing is unknown: supply `probe` to sapflow().", call. = FALSE)
    }
    spacing <- spacing_cm * 10
  }
  spacing <- positive_number(spacing, "spacing")
  needle <- positive_number(needle_diameter %||% 1.3, "needle_diameter")
  match <- match_wound_coefficients(spacing, needle, tol, k)
  match[c("status", "message", "code")]
}

#' Thermal diffusivity the velocities were calculated with
#'
#' @param x A `sapflow` object.
#' @return cm^2/s: the value [calc_velocity()] used; for imported velocities it
#'   hasn't recalculated, the logger's; before pulses have been calculated, the
#'   tree's. `NULL` when it isn't known.
#' @keywords internal
#' @noRd
velocity_diffusivity <- function(x) {
  k <- x$tree$velocity_parameters$k %||%
    if (identical(x$capabilities$input_type, "velocity")) {
      x$tree$device$k
    } else {
      x$tree$settings$derived$thermal_diffusivity_cm2_s
    }
  if (is.numeric(k) && length(k) == 1L && is.finite(k)) k else NULL
}

#' Format a thermal diffusivity for a message
#'
#' @param k Thermal diffusivity, cm^2/s.
#' @return String with up to 3 significant digits.
#' @keywords internal
#' @noRd
format_diffusivity <- function(k) format(signif(k, 3), scientific = FALSE)

#' Match a probe geometry to the coefficients sapfluxr has
#'
#' @param spacing_mm,needle_mm Probe geometry, mm.
#' @param tol Tolerances, as from `wound_tolerances()`.
#' @param k Thermal diffusivity of the velocities, cm^2/s, for `code`, or
#'   `NULL`.
#' @return List with `status`, `message` and `code` (see [wound_coverage()]),
#'   `table` (a published table's name, or `NULL`), and the `spacing_mm` and
#'   `needle_mm` to read the coefficients at.
#' @keywords internal
#' @noRd
match_wound_coefficients <- function(spacing_mm, needle_mm, tol = wound_tolerances(),
                                     k = NULL) {
  code <- c(
    'remotes::install_github("neez777/sapfluxrwound")',
    paste("coefs <-", make_coefficients_call(spacing_mm, needle_mm, k)),
    sprintf('sapfluxrwound::save_wound_coefficients(coefs, "wound_%smm_needle_%smm%s.csv")',
            format(round(spacing_mm, 2)), format(round(needle_mm, 2)),
            if (is.null(k)) "" else paste0("_k", format_diffusivity(k)))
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

#' The sapfluxrwound call that makes coefficients for a probe
#'
#' @param spacing_mm,needle_mm Probe geometry, mm.
#' @param k Thermal diffusivity, cm^2/s, or `NULL` to leave it out.
#' @return R code, a single string.
#' @keywords internal
#' @noRd
make_coefficients_call <- function(spacing_mm, needle_mm, k = NULL) {
  sprintf("sapfluxrwound::wound_coefficients(spacing = %s, needle_diameter = %s%s)",
          format(round(spacing_mm, 2)), format(round(needle_mm, 2)),
          if (is.null(k)) "" else paste0(", diffusivity = ", format_diffusivity(k)))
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
#' @param k Thermal diffusivity the velocities were calculated with, cm^2/s, or
#'   `NULL` when unknown. Only checked against the user's own coefficients.
#' @return List `b`, `c`, `d`, `B` and `info` (`coefficients`, `source`,
#'   `spacing_mm`, `needle_diameter_mm`).
#' @keywords internal
#' @noRd
wound_coefficients_for <- function(wound_diameter, spacing_cm, needle_mm,
                                   coefficients = NULL, tol = wound_tolerances(),
                                   k = NULL) {
  if (is.data.frame(coefficients)) {
    return(own_wound_coefficients(wound_diameter, spacing_cm, needle_mm, coefficients,
                                  tol = tol, k = k))
  }
  if (is_coefficient_file(coefficients)) {
    return(own_wound_coefficients(wound_diameter, spacing_cm, needle_mm,
                                  read_wound_coefficients(coefficients),
                                  name = basename(coefficients), tol = tol, k = k))
  }
  choices <- wound_coefficient_choices()
  if (is.null(coefficients)) {
    use <- match_wound_coefficients(spacing_cm * 10, needle_mm, tol, k)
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
#' coefficients for several probes. Files from sapfluxrwound also have a
#' `diffusivity_cm2_s` column, the thermal diffusivity of the wood they are
#' for, and [correct_wound()] gives a warning when the velocities were
#' calculated with a different one.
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
#'   `B_linear`, and optionally `spacing_mm`, `needle_diameter_mm` and
#'   `diffusivity_cm2_s`. With coefficients for several probes, the nearest to
#'   this one is used.
#' @param name Name recorded for the coefficients.
#' @param tol Tolerances, as from `wound_tolerances()`.
#' @param k Thermal diffusivity the velocities were calculated with, cm^2/s, or
#'   `NULL` when unknown.
#' @return List `b`, `c`, `d`, `B` and `info`.
#' @keywords internal
#' @noRd
own_wound_coefficients <- function(wound_diameter, spacing_cm, needle_mm, tbl,
                                   name = "table", tol = wound_tolerances(), k = NULL) {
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
  warn_wound_diffusivity(tbl$diffusivity_cm2_s, k, what, spacing_mm, needle_mm, tol)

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

#' Warn when coefficients are for a different thermal diffusivity
#'
#' Says nothing when either diffusivity is unknown.
#'
#' @param file_k The coefficients' `diffusivity_cm2_s` column, or `NULL` when
#'   they have none.
#' @param k Thermal diffusivity the velocities were calculated with, cm^2/s, or
#'   `NULL` when unknown.
#' @param what The coefficients, as named in messages.
#' @param spacing_mm,needle_mm Probe geometry, mm.
#' @param tol Tolerances, as from `wound_tolerances()`.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
warn_wound_diffusivity <- function(file_k, k, what, spacing_mm, needle_mm, tol) {
  if (is.null(k) || !is.numeric(file_k)) return(invisible(NULL))
  file_k <- unique(file_k[is.finite(file_k)])
  other <- file_k[abs(100 * (file_k / k - 1)) > tol$diffusivity_tolerance_percent + 1e-9]
  if (length(other) > 0L) {
    # The correction is smaller in wood that spreads heat faster.
    warning(what, " is for wood with a thermal diffusivity of ", format_diffusivity(other[1]),
            " cm^2/s, but the velocities were calculated with ", format_diffusivity(k),
            ", so the correction will be too ", if (other[1] > k) "small" else "large",
            ". Make coefficients that match with ",
            make_coefficients_call(spacing_mm, needle_mm, k), ".", call. = FALSE)
  }
  invisible(NULL)
}
