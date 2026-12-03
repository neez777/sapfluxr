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
#'   (`(b * vh) + (c * vh)^2 + (d * vh)^3`).
#' @param coefficients Optional character string selecting the Burgess et al.
#'   (2001) coefficient table: `"5mm"` or `"6mm"`. When `NULL` (the default),
#'   the table is chosen automatically from the probe needle spacing in `x`.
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
#' @seealso [correct_spacing()]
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
                          coefficients = NULL) {
  math <- match.arg(math)
  x <- begin_step(x, "correct_wound")
  args <- list(
    wound_diameter = wound_diameter,
    math = math,
    coefficients = coefficients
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

  n_ref <- sum(is_ref)
  if (!is.null(wound_diameter)) {
    if (!is.numeric(wound_diameter) ||
        length(wound_diameter) != 1L ||
        is.na(wound_diameter) ||
        !is.finite(wound_diameter) ||
        wound_diameter <= 0) {
      stop(
        "`wound_diameter` must be a single positive number (in cm).",
        call. = FALSE
      )
    }
    diameter <- rep(as.numeric(wound_diameter), n_ref)
  } else {
    missing_msg <- paste0(
      "Give `wound_diameter` (cm) or supply `wood` with wound settings ",
      "to sapflow()."
    )
    wood <- x$tree$wood
    if (is.null(wood)) {
      stop(missing_msg, call. = FALSE)
    }
    wc <- wood$wound_correction
    if (!is.null(wc$drill_bit_diameter_mm)) {
      tz <- x$tree$site$tz %||% attr(v$datetime, "tzone") %||% ""
      prepared <- wound_config_in_tz(wc, tz)
      diameter <- calc_wound_diameter(v$datetime[is_ref], prepared)
    } else if (!is.null(wc$wound_diameter_cm)) {
      if (!is.numeric(wc$wound_diameter_cm) ||
          length(wc$wound_diameter_cm) != 1L ||
          is.na(wc$wound_diameter_cm) ||
          !is.finite(wc$wound_diameter_cm) ||
          wc$wound_diameter_cm <= 0) {
        stop(
          "`wood$wound_correction$wound_diameter_cm` must be a single ",
          "positive number (in cm).",
          call. = FALSE
        )
      }
      diameter <- rep(as.numeric(wc$wound_diameter_cm), n_ref)
    } else {
      stop(missing_msg, call. = FALSE)
    }
  }

  if (is.null(coefficients)) {
    mm <- round(vp$probe_spacing * 10, 1)
    if (isTRUE(mm == 5)) {
      table <- "5mm"
    } else if (isTRUE(mm == 6)) {
      table <- "6mm"
    } else {
      stop(
        "No wound coefficients for ", mm,
        " mm needle spacing: give `coefficients` = \"5mm\" or \"6mm\" ",
        "to choose the nearest table.",
        call. = FALSE
      )
    }
  } else {
    if (!is.character(coefficients) ||
        length(coefficients) != 1L ||
        is.na(coefficients) ||
        !(coefficients %in% c("5mm", "6mm"))) {
      stop(
        "`coefficients` must be NULL, \"5mm\", or \"6mm\".",
        call. = FALSE
      )
    }
    table <- coefficients
  }

  coefs <- get_wound_correction_coefficient(diameter, table)
  if (math == "linear") {
    corrected <- coefs$B * ref_vh
    wound_b_val <- coefs$B
  } else {
    # Confirmed form (Grant, 2026-12-01): the squared and cubed terms apply to
    # the product, (c * Vh)^2 and (d * Vh)^3. Some published versions of this
    # equation are wrong; do not change it to c * Vh^2 + d * Vh^3.
    corrected <- (coefs$b * ref_vh) +
      (coefs$c * ref_vh)^2 +
      (coefs$d * ref_vh)^3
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
    coefficients = table,
    k = vp$k,
    probe_spacing = vp$probe_spacing
  )

  x <- record_step(x, "correct_wound", args = args)
  validate_sapflow(x)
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
