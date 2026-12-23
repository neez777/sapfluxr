# The selectable dual method approach: HRM below a Peclet threshold, a
# calibrated secondary method above it.
#
# Drafted by the Antigravity CLI from a spec and reviewed. Unlike legacy
# apply_sdma_processing(), the result is written on the HRM rows
# (vh_sdma_cm_hr, sdma_source) rather than appended as sDMA: rows, and the
# Peclet number comes from correct_wound() (before wound correction).

#' Combine HRM and a secondary method by Peclet number
#'
#' Applies the selectable dual method approach (sDMA; Forster 2019, 2020; Ma et
#' al. 2023): HRM is used while flow is slow enough for it to be reliable, and
#' a calibrated secondary method, such as MHR or Tmax, once flow is faster. The
#' Peclet number decides which, pulse by pulse.
#'
#' @details
#' **The Peclet number.** `Pe = Vh x / k` compares the heat carried by the sap
#' with the heat conducted through the wood (Wang et al. 2002; Forster 2020);
#' at `Pe = 1` the two are equal. Below `threshold` HRM is kept; at or above
#' it, where HRM reads low, the secondary method is used. Forster (2020)
#' proposed 1 as the threshold, and Ma et al. (2023) confirmed it as the
#' switching point for three dual-method combinations, including HRM with Tmax.
#'
#' The number comes from the `peclet` column written by [correct_wound()]. When
#' that step was not run, it is calculated here from the current HRM velocity
#' and the thermal diffusivity and probe spacing in `x`.
#'
#' **Where the result goes.** The combined velocity is written to
#' `vh_sdma_cm_hr` on the HRM rows and becomes their `vh_cm_hr`. `sdma_source`
#' says which method each pulse used. The secondary method's own rows do not
#' change.
#'
#' **When HRM is kept regardless:**
#' * The pulse has no Peclet number.
#' * The sensor's secondary method was not calibrated (see
#'   [calibrate_methods()]).
#' * The secondary method has no velocity for that pulse. The row is flagged
#'   `WARNING` (`sdma_secondary_missing`).
#'
#' If no Peclet number reaches `threshold`, the result equals HRM, with no
#' warning.
#'
#' @param x A `sapflow` object processed with [calibrate_methods()].
#' @param secondary The calibrated method to use for fast flow, for example
#'   `"MHR"` or `"Tmax_Klu"`. It can be left out when only one method has been
#'   calibrated.
#' @param threshold Peclet number at or above which the secondary method is
#'   used. Default from the `sdma.peclet_threshold` setting (1).
#'
#' @return A validated `sapflow` object with `vh_sdma_cm_hr` (cm/hr) and
#'   `sdma_source` added to `x$velocity` on HRM rows (`NA` elsewhere), `peclet`
#'   populated if missing, `vh_cm_hr` refreshed, and sDMA summary counts stored in
#'   `x$tree$sdma`.
#'
#' @section Prerequisites:
#' Requires [calibrate_methods()] to have been run first with at least one
#' successfully calibrated secondary method; datasets holding only HRM should skip
#' this step. Running [correct_wound()] beforehand ensures `peclet` is calculated
#' from the pre-wound-correction HRM velocity.
#'
#' @references
#' Forster M.A. (2019) The dual method approach (DMA) resolves measurement range
#'   limitations of heat pulse velocity sap flow sensors. *Forests* 10, 46.
#'   \doi{10.3390/f10010046}
#'
#' Forster M.A. (2020) The importance of conduction versus convection in heat
#'   pulse sap flow methods. *Tree Physiology* 40, 683-694.
#'   \doi{10.1093/treephys/tpaa009}
#'
#' Ma Y., Ren R., Fu H., Si B., Kinar N.J., Liu G. & Steppe K. (2023)
#'   Comparing dual heat pulse methods with Peclet's number as universal switch
#'   to measure sap flow across a wide range. *Tree Physiology* 43, 1691-1703.
#'   \doi{10.1093/treephys/tpad071}
#'
#' Wang Q., Ochsner T.E. & Horton R. (2002) Mathematical analysis of heat pulse
#'   signals for soil water flux determination. *Water Resources Research* 38(6).
#'   \doi{10.1029/2001WR001089}
#'
#' @seealso [calibrate_methods()], [correct_wound()]
#'
#' @export
#'
#' @examples
#' set.seed(1)
#' n <- 200L
#' times <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC") +
#'   seq(0, by = 1800, length.out = n)
#' mhr <- seq(0, 40, length.out = n)
#' hrm <- pmin(0.2 + 0.9 * mhr, 25) + stats::rnorm(n, sd = 0.1)
#' vh <- tibble::tibble(
#'   datetime = rep(times, 2L),
#'   pulse_id = rep(seq_len(n), 2L),
#'   method = rep(c("HRM", "MHR"), each = n),
#'   sensor_position = "outer",
#'   vh_raw_cm_hr = c(hrm, mhr)
#' )
#' x <- sapflow(
#'   velocity = vh,
#'   probe = "symmetrical",
#'   tree = "generic",
#'   site = list(tz = "UTC")
#' )
#' x <- calibrate_methods(x, breakpoint = 20, min_points = 20)
#' x <- apply_sdma(x)
#' table(velocity(x)$sdma_source)
apply_sdma <- function(x, secondary = NULL, threshold = NULL) {
  x <- begin_step(x, "apply_sdma")
  args <- list(secondary = secondary, threshold = threshold)

  primary <- config_value(x, "calibration.primary_method")
  threshold <- resolve_arg(threshold, x, "sdma.peclet_threshold")
  if (!is.numeric(threshold) || length(threshold) != 1L ||
      !is.finite(threshold) || threshold <= 0) {
    stop("`threshold` must be a single positive finite number.", call. = FALSE)
  }

  secondary <- resolve_sdma_secondary(x, secondary)

  v <- x$velocity
  keys <- paste(v$pulse_id, v$sensor_position, sep = "\r")
  v$peclet <- pulse_peclet(v, x, primary)

  primary_idx <- which(!is.na(v$method) & v$method == primary)
  secondary_idx <- which(!is.na(v$method) & v$method == secondary)

  pe <- v$peclet[primary_idx]
  primary_vh <- v$vh_cm_hr[primary_idx]
  sec_match <- match(keys[primary_idx], keys[secondary_idx])
  secondary_vh <- v$vh_cm_hr[secondary_idx[sec_match]]

  # Sensors whose secondary method was not calibrated keep the primary method.
  fits <- x$calibration$fits
  calibrated_sensors <- fits$sensor_position[fits$method == secondary &
                                               fits$calibrated %in% TRUE]
  uncalibrated <- !v$sensor_position[primary_idx] %in% calibrated_sensors

  use_primary <- is.na(pe) | pe < threshold | uncalibrated
  missing_secondary <- !use_primary & is.na(secondary_vh)
  use_secondary <- !use_primary & !is.na(secondary_vh)

  chosen_vh <- primary_vh
  chosen_vh[use_secondary] <- secondary_vh[use_secondary]

  chosen_source <- rep(primary, length(primary_idx))
  chosen_source[use_secondary] <- secondary

  flag_keys <- NULL
  if (any(missing_secondary)) {
    flag_rows <- primary_idx[missing_secondary]
    flag_keys <- data.frame(
      pulse_id = v$pulse_id[flag_rows],
      method = v$method[flag_rows],
      sensor_position = v$sensor_position[flag_rows],
      stringsAsFactors = FALSE
    )
  }

  v$vh_sdma_cm_hr <- rep(NA_real_, nrow(v))
  v$vh_sdma_cm_hr[primary_idx] <- chosen_vh

  v$sdma_source <- rep(NA_character_, nrow(v))
  v$sdma_source[primary_idx] <- chosen_source

  v <- refresh_vh_current(v)
  v <- v[, intersect(velocity_schema()$column, names(v)), drop = FALSE]
  x$velocity <- v

  if (!is.null(flag_keys)) {
    x <- add_flags(
      x,
      keys = flag_keys,
      flag = "WARNING",
      reason = "sdma_secondary_missing",
      step = "apply_sdma"
    )
  }

  x$tree$sdma <- list(
    secondary = secondary,
    threshold = threshold,
    n_secondary = sum(use_secondary),
    n_primary = sum(!use_secondary)
  )

  x <- record_step(x, "apply_sdma", args = args)
  validate_sapflow(x)
}

#' Resolve the calibrated secondary method for sDMA
#'
#' @keywords internal
#' @noRd
resolve_sdma_secondary <- function(x, secondary) {
  fits <- x$calibration$fits
  calibrated <- unique(fits$method[!is.na(fits$calibrated) & fits$calibrated])

  if (length(calibrated) == 0L) {
    stop(
      "No calibrated secondary methods found; run `calibrate_methods()` first.",
      call. = FALSE
    )
  }

  if (is.null(secondary)) {
    if (length(calibrated) == 1L) {
      return(calibrated)
    }
    stop(
      paste0(
        "Multiple calibrated secondary methods are available (",
        paste(calibrated, collapse = ", "),
        "); choose one with `secondary`."
      ),
      call. = FALSE
    )
  }

  if (!is.character(secondary) || length(secondary) != 1L ||
      is.na(secondary) || !(secondary %in% calibrated)) {
    stop(
      paste0(
        "`secondary` must be a single calibrated method (",
        paste(calibrated, collapse = ", "),
        ")."
      ),
      call. = FALSE
    )
  }

  secondary
}
