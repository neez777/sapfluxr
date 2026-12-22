# Wound correction of HRM velocities, and the Peclet number used by sDMA.
#
# Drafted by the Antigravity CLI from a spec, reviewed and tested against the
# legacy-0.9.3 golden fixtures. The coefficient tables and time-varying wound
# diameter are the legacy ones (wound_coefficients_5mm/6mm, calc_wound_diameter()).

#' Correct HRM velocities for wounding
#'
#' Drilling damages the sapwood around the probe needles and slows heat
#' transport, causing Heat Ratio Method (HRM) measurements to under-read. This
#' step scales heat pulse velocities using an empirical factor derived from the
#' wound diameter (Swanson & Whitfield 1981, as tabulated by Burgess et al.
#' 2001 for 5 mm and 6 mm needle spacing).
#'
#' Burgess et al. (2001) made their tables with a numerical model of a heat
#' pulse in wounded sapwood. The companion package
#' [sapfluxrwound](https://github.com/neez777/sapfluxrwound) has a version of
#' that model, calibrated so it reproduces both published tables. sapfluxr
#' includes its coefficients for needle spacings of 7.5 and 8 mm and needle
#' diameters of 1.0 to 2.0 mm (2 s pulse), interpolated in between. For other
#' symmetrical probes, sapfluxrwound saves a coefficient file to give as
#' `coefficients`; [wound_coverage()] says whether a probe needs one.
#' `x$tree$wound` records the coefficients used (`coefficients`,
#' `coefficients_source`), the spacing and the needle diameter.
#'
#' The dimensionless Peclet number (\eqn{Pe = V_h x / k}, with \eqn{V_h}
#' converted to cm/s) is calculated here from the reference-method velocity
#' immediately before wound correction and stored in `peclet` on every row of
#' the velocity table for downstream use by `apply_sdma()` (Forster 2020).
#'
#' Only rows belonging to the reference method (typically `"HRM"`) are
#' corrected for wounding; other methods are aligned to the reference method
#' during calibration.
#'
#' @param x A `sapflow` object.
#' @param wound_diameter Optional single positive numeric wound diameter in cm.
#'   When `NULL` (the default), wound diameters are obtained from
#'   `x$tree$wood$wound_correction`, either as a time-varying diameter from
#'   `drill_bit_diameter_mm` or as a fixed `wound_diameter_cm`. Units: cm.
#' @param math Character string specifying the wound correction equation:
#'   `"linear"` (default, `B * vh`) or `"polynomial"`
#'   (`b * vh + c * vh^2 + d * vh^3`, Burgess et al. 2001, Eq. 6, with `vh` in
#'   cm/hr). The polynomial's cubic term grows quickly at high velocities;
#'   `B` is the paper's linear approximation of it.
#' @param coefficients Optional wound coefficients. When `NULL` (the default),
#'   they are chosen from the probe's needle spacing: the published table at 5
#'   or 6 mm, the modelled coefficients from 7.5 to 8 mm, otherwise an error
#'   that says how to make them. Or give the path of a coefficient file made by
#'   sapfluxrwound (`"wound_7mm.csv"`), which is checked against the probe; a
#'   spacing to use whatever the probe's (`"5mm"`, `"6mm"`, `"7.5mm"` or
#'   `"8mm"`); or a data frame with the columns `wound_diameter_cm`, `b`, `c`,
#'   `d` and `B_linear`.
#' @param needle_diameter Optional needle diameter (mm). When `NULL` (the
#'   default), the probe configuration's needle diameter is used, or 1.3 mm
#'   when it has none. The modelled coefficients are interpolated to it;
#'   outside 1.0 to 2.0 mm the nearest end is used, with a warning. The
#'   published 5 and 6 mm tables are for 1.3 mm needles, and are used with a
#'   warning when the probe's are clearly different.
#' @param reinstall_dates Optional times the probe was taken out and put in a
#'   fresh hole (`POSIXct`, or text such as `"2025-03-14 10:30"` in site
#'   standard time). The wound goes back to its starting size (drill bit plus
#'   the wound addition on each side) at each one. Replaces any
#'   `reinstall_dates` in the wood properties (an empty vector removes
#'   them). Needs the wood properties'
#'   time-varying wound (`drill_bit_diameter_mm`); not used with a fixed
#'   `wound_diameter`.
#' @param reinstall_diameters Optional wound diameters (mm) measured when the
#'   probe was taken out, one per `reinstall_dates` (`NA` when not measured).
#'   Each sets how fast the wound grew before that reinstallation, from the
#'   wood properties' `initial_date` (or the first reading when there is
#'   none); without one the growth rate of the last installation is used.
#'
#' @return The updated `sapflow` object `x` with `vh_wound_cm_hr`, `wound_b`,
#'   and `wound_diameter_cm` written on the reference-method (HRM) rows (`NA`
#'   on all other rows), `peclet` written on every row, `vh_cm_hr` recomputed,
#'   and wound correction parameters stored in `x$tree$wound`.
#'
#' @section Prerequisites:
#' Heat pulse velocities must already be present on `x`, together with either
#' `wound_diameter` or wound settings supplied via `wood` in [sapflow()].
#'
#' @references
#' Burgess S.S.O., Adams M.A., Turner N.C., Beverly C.R., Ong C.K., Khan A.A.H.
#'   & Bleby T.M. (2001) An improved heat pulse method to measure low and
#'   reverse rates of sap flow in woody plants. *Tree Physiology* 21, 589-598.
#'   \doi{10.1093/treephys/21.9.589}
#'
#' Forster M.A. (2020) The importance of conduction versus convection in heat
#'   pulse sap flow methods. *Tree Physiology* 40, 683-694.
#'   \doi{10.1093/treephys/tpaa009}
#'
#' Swanson R.H. & Whitfield D.W.A. (1981) A numerical analysis of heat pulse
#'   velocity theory and practice. *Journal of Experimental Botany* 32, 221-239.
#'   \doi{10.1093/jxb/32.1.221}
#'
#' @seealso [correct_spacing()], [wound_coverage()], [read_wound_coefficients()]
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:3 * 1800,
#'   pulse_id = 1:4, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = c(0.5, 2, 6, 10)
#' )
#' x <- sapflow(
#'   velocity = vh,
#'   probe = "symmetrical",
#'   wood = "eucalyptus",
#'   site = list(tz = "UTC")
#' )
#' x <- correct_wound(x, wound_diameter = 0.2)
#' velocity(x)[c("vh_raw_cm_hr", "vh_wound_cm_hr", "peclet")]
#'
#' @export
correct_wound <- function(x,
                          wound_diameter = NULL,
                          math = c("linear", "polynomial"),
                          coefficients = NULL,
                          needle_diameter = NULL,
                          reinstall_dates = NULL,
                          reinstall_diameters = NULL) {
  math <- match.arg(math)
  if (!is.null(needle_diameter) &&
      (!is.numeric(needle_diameter) || length(needle_diameter) != 1L ||
       !is.finite(needle_diameter) || needle_diameter <= 0)) {
    stop("`needle_diameter` must be a single positive number (in mm).", call. = FALSE)
  }
  x <- begin_step(x, "correct_wound")
  # The full path, so a script finds the file from any folder.
  if (is_coefficient_file(coefficients)) {
    coefficients <- normalizePath(coefficients, winslash = "/", mustWork = FALSE)
  }
  args <- list(
    wound_diameter = wound_diameter,
    math = math,
    coefficients = coefficients,
    needle_diameter = needle_diameter,
    reinstall_dates = reinstall_dates,
    reinstall_diameters = reinstall_diameters
  )

  v <- x$velocity
  method <- x$zero_flow$reference$method %||%
    config_value(x, "zero_flow.reference_method")
  is_ref <- !is.na(v$method) & v$method == method
  if (!any(is_ref)) {
    stop("There are no ", method, " velocities to correct.", call. = FALSE)
  }

  vp <- x$tree$velocity_parameters %||% velocity_parameters(x)

  ref_vh <- v$vh_cm_hr[is_ref]
  pe_ref <- (ref_vh / 3600) * vp$probe_spacing / vp$k
  ref_key <- paste(v$pulse_id[is_ref], v$sensor_position[is_ref], sep = "\r")
  all_key <- paste(v$pulse_id, v$sensor_position, sep = "\r")
  v$peclet <- pe_ref[match(all_key, ref_key)]

  diameter <- wound_diameters(x, v$datetime[is_ref], wound_diameter,
                              reinstall_dates, reinstall_diameters)

  needle_mm <- needle_diameter %||% probe_needle_diameter(x$tree$probe) %||% 1.3
  coefs <- wound_coefficients_for(
    diameter, vp$probe_spacing, needle_mm, coefficients,
    tol = config_value(x, "wound_coefficients", default = wound_tolerances())
  )
  if (math == "linear") {
    corrected <- coefs$B * ref_vh
    wound_b_val <- coefs$B
  } else {
    # Burgess et al. (2001) Eq. 6: the powers apply to Vh only. Legacy code
    # squared and cubed the products, (c * Vh)^2 + (d * Vh)^3, which loses the
    # sign of c and does not match the linear B the paper fits to Eq. 6.
    corrected <- coefs$b * ref_vh +
      coefs$c * ref_vh^2 +
      coefs$d * ref_vh^3
    wound_b_val <- coefs$b
  }

  n_rows <- nrow(v)
  v$vh_wound_cm_hr <- rep(NA_real_, n_rows)
  v$wound_b <- rep(NA_real_, n_rows)
  v$wound_diameter_cm <- rep(NA_real_, n_rows)

  v$vh_wound_cm_hr[is_ref] <- corrected
  v$wound_b[is_ref] <- wound_b_val
  v$wound_diameter_cm[is_ref] <- diameter

  v <- refresh_vh_current(v)
  v <- v[intersect(velocity_schema()$column, names(v))]
  x$velocity <- v

  x$tree$wound <- list(
    math = math,
    coefficients = coefs$info$coefficients,
    coefficients_source = coefs$info$source,
    spacing_mm = coefs$info$spacing_mm,
    needle_diameter_mm = coefs$info$needle_diameter_mm,
    k = vp$k,
    probe_spacing = vp$probe_spacing
  )

  x <- record_step(x, "correct_wound", args = args)
  validate_sapflow(x)
}

#' Needle diameter of a probe configuration
#'
#' @param probe A `ProbeConfiguration`, or `NULL`.
#' @return Needle diameter (mm), or `NULL` when the configuration has none.
#' @keywords internal
#' @noRd
probe_needle_diameter <- function(probe) {
  if (is.null(probe)) return(NULL)
  d <- probe$yaml_data$probe$needle_diameter %||% probe$probe_diameter
  if (is.numeric(d) && length(d) == 1L && is.finite(d) && d > 0) as.numeric(d) else NULL
}

#' Wound diameter at given times
#'
#' A fixed `wound_diameter`, else the wood properties' wound: a time-varying
#' diameter from `drill_bit_diameter_mm` (with any reinstallations), or a fixed
#' `wound_diameter_cm`.
#'
#' @param x A `sapflow` object.
#' @param times `POSIXct` times.
#' @param wound_diameter,reinstall_dates,reinstall_diameters As in
#'   [correct_wound()].
#' @return Numeric wound diameters (cm), one per time.
#' @keywords internal
#' @noRd
wound_diameters <- function(x, times, wound_diameter = NULL, reinstall_dates = NULL,
                            reinstall_diameters = NULL) {
  # NULL keeps the wood properties' reinstallations; an empty vector removes them.
  has_reinstall <- !is.null(reinstall_dates)
  if (!is.null(wound_diameter)) {
    if (!is.numeric(wound_diameter) || length(wound_diameter) != 1L ||
        is.na(wound_diameter) || !is.finite(wound_diameter) || wound_diameter <= 0) {
      stop("`wound_diameter` must be a single positive number (in cm).", call. = FALSE)
    }
    if (length(reinstall_dates) > 0L) {
      stop("`reinstall_dates` apply to the wood properties' wound, not a fixed ",
           "`wound_diameter`.", call. = FALSE)
    }
    return(rep(as.numeric(wound_diameter), length(times)))
  }
  missing_msg <- paste0(
    "Give `wound_diameter` (cm) or supply `wood` with wound settings ",
    "to sapflow()."
  )
  wood <- x$tree$wood
  if (is.null(wood)) stop(missing_msg, call. = FALSE)
  wc <- wood$wound_correction
  tz <- x$tree$site$tz %||% attr(times, "tzone") %||% ""
  if (!is.null(wc$drill_bit_diameter_mm)) {
    if (has_reinstall) {
      wc <- wound_reinstalls(wc, reinstall_dates, reinstall_diameters, tz)
    } else if (!is.null(reinstall_diameters)) {
      stop("Give `reinstall_dates` with `reinstall_diameters`.", call. = FALSE)
    }
    # With reinstallations but no installation date, the first probes went in
    # at the start of the record, so the first period can grow too.
    if (length(wc$reinstall_dates) > 0L && is.null(wc$initial_date) && length(times) > 0L) {
      wc$initial_date <- min(times, na.rm = TRUE)
    }
    return(calc_wound_diameter(times, wound_config_in_tz(wc, tz)))
  }
  if (length(reinstall_dates) > 0L) {
    stop("`reinstall_dates` need the wood properties' drill bit diameter ",
         "(wound_correction: drill_bit_diameter_mm).", call. = FALSE)
  }
  if (!is.null(wc$wound_diameter_cm)) {
    if (!is.numeric(wc$wound_diameter_cm) || length(wc$wound_diameter_cm) != 1L ||
        is.na(wc$wound_diameter_cm) || !is.finite(wc$wound_diameter_cm) ||
        wc$wound_diameter_cm <= 0) {
      stop("`wood$wound_correction$wound_diameter_cm` must be a single ",
           "positive number (in cm).", call. = FALSE)
    }
    return(rep(as.numeric(wc$wound_diameter_cm), length(times)))
  }
  stop(missing_msg, call. = FALSE)
}

#' Put reinstallations into a wound configuration
#'
#' @param wc The wood properties' `wound_correction` list.
#' @param dates,diameters As `reinstall_dates` and `reinstall_diameters` in
#'   [correct_wound()].
#' @param tz Site time zone.
#' @return `wc` with `reinstall_dates` and `reinstall_measured_diameters`.
#' @keywords internal
#' @noRd
wound_reinstalls <- function(wc, dates, diameters, tz) {
  wc$reinstall_measured_diameters <- NULL
  if (length(dates) == 0L) {
    wc$reinstall_dates <- NULL
    return(wc)
  }
  when <- if (inherits(dates, "POSIXct")) {
    dates
  } else {
    tryCatch(as.POSIXct(as.character(dates), tz = tz),
             error = function(e) as.POSIXct(rep(NA_character_, length(dates)), tz = tz))
  }
  if (anyNA(when)) {
    stop("Some `reinstall_dates` could not be read as times (YYYY-MM-DD HH:MM).",
         call. = FALSE)
  }
  ord <- order(when)
  wc$reinstall_dates <- when[ord]
  wc$reinstall_measured_diameters <- NULL
  if (!is.null(diameters)) {
    if (!is.numeric(diameters) || length(diameters) != length(when)) {
      stop("`reinstall_diameters` must be numbers (mm), one per reinstall date.",
           call. = FALSE)
    }
    if (any(diameters <= 0, na.rm = TRUE)) {
      stop("`reinstall_diameters` must be positive (mm).", call. = FALSE)
    }
    wc$reinstall_measured_diameters <- as.numeric(diameters)[ord]
  }
  wc
}

#' Convert wound configuration date fields to POSIXct in site time zone
#'
#' @param config A `wound_correction` list from a `WoodProperties` object.
#' @param tz Character site time zone string.
#' @return A copy of `config` with `initial_date`, `final_date`, and
#'   `reinstall_dates` converted to `POSIXct` in `tz` when they are character
#'   or `Date` (`Date` values become midnight in `tz`); other fields are left
#'   unchanged.
#' @keywords internal
#' @noRd
wound_config_in_tz <- function(config, tz) {
  if (is.null(config)) {
    return(config)
  }
  tz <- tz %||% ""
  date_fields <- c("initial_date", "final_date", "reinstall_dates")
  for (field in date_fields) {
    val <- config[[field]]
    if (is.null(val)) {
      next
    }
    if (is.character(val)) {
      config[[field]] <- as.POSIXct(val, tz = tz)
    } else if (inherits(val, "Date")) {
      config[[field]] <- as.POSIXct(
        as.character(val),
        format = "%Y-%m-%d",
        tz = tz
      )
    }
  }
  config
}
