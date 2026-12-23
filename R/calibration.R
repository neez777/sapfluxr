# Calibration of secondary velocity methods (MHR, Tmax) onto corrected HRM.
#
# Drafted by the Antigravity CLI from a spec, reviewed and tested against the
# legacy-0.9.3 golden fixtures. The regression and fitting maths are the legacy
# compare_methods_segmented(), compare_methods_enhanced() and
# calibrate_method_to_primary().

#' Calibrate secondary methods to HRM
#'
#' HRM measures slow and reverse flow well but reads low once flow is fast. MHR
#' and the Tmax methods keep responding to fast flow, but on a slightly
#' different scale. This step puts them on the scale of corrected HRM, so that
#' [apply_sdma()] can use HRM for slow flow and one of them for fast flow. If
#' you calculated or imported only HRM, skip this step.
#'
#' @details
#' **What it does.** For each sensor and each secondary method:
#' 1. Finds the breakpoint: the HRM velocity above which HRM stops keeping up
#'    with the other method. It comes from a segmented regression of that
#'    method on HRM (Muggeo 2003), unless you give your own with `breakpoint`.
#'    If none can be found, 10 cm/hr is used (the
#'    `calibration.fallback_breakpoint_cm_hr` setting).
#' 2. Fits corrected HRM against the method, using only the readings inside
#'    the calibration window.
#' 3. Applies the fit to all of the method's readings. The result goes in
#'    `vh_cal_cm_hr` and becomes their `vh_cm_hr`. HRM itself does not change.
#'
#' Because the fit is made to HRM after its spacing and wound corrections, the
#' other methods take on those corrections too.
#'
#' **The calibration window** keeps the fit to readings where HRM and the other
#' method both respond to flow. It is set in Peclet numbers (`Pe = Vh x / k`,
#' explained in [correct_wound()]) rather than velocities, so it means the same
#' for every tree and probe. The defaults (`calibration.window` settings) are:
#' * MHR: from 0.3 up to the breakpoint, because MHR hardly changes at low flow.
#' * Tmax: from 0.7 to 1, because Tmax meets HRM only from about 0.7.
#' * Any other method: from 0 up to the breakpoint.
#'
#' Readings below those points would make the fit too steep, and the calibrated
#' method would read too high at fast flow. The Peclet numbers are those
#' [apply_sdma()] uses, from HRM after the spacing correction and before the
#' wound correction.
#'
#' **Sensors that show no flow.** A sensor whose HRM velocities have no daily
#' cycle, while another sensor's do, is probably in heartwood, and a fit there
#' would describe noise. With `check_flow = TRUE` it is not calibrated: its
#' secondary velocities stay as they are, flagged `WARNING`
#' (`not_calibrated`), and [apply_sdma()] keeps HRM for that sensor. The test
#' is the one in [check_sensor_position()], with the `sensor_check` settings.
#'
#' **Where the approach comes from.** It formalises a spreadsheet method
#' developed by T.M. Bleby (unpublished), in which HRM and MHR velocities were
#' sorted and HRM was aligned to MHR below the point where the two diverge.
#' Here that point is found by regression; Forster (2019) also used breakpoint
#' analysis to find where HRM stops keeping up. Ma et al. (2023) found a jump
#' in velocity where a dual method switches from HRM to the other method. They
#' put it down to the methods' different sensitivity to probe spacing, probe
#' geometry and wounding, and left it for further research. Calibrating before
#' the switch is intended to reduce that jump.
#'
#' **The method calibrated to** is the `calibration.primary_method` setting,
#' `"HRM"` by default. It is called the primary method in the results.
#'
#' @param x A `sapflow` object with velocities from HRM and at least one other
#'   method.
#' @param secondary Methods to calibrate, for example `"MHR"`. Default `NULL`:
#'   every method in `x$velocity` except HRM.
#' @param breakpoint HRM velocity (cm/hr, after wound correction) above which
#'   HRM is not reliable. A window that ends at `"breakpoint"` ends here. `NULL`
#'   (the default) finds it by regression for each sensor and method. Or give
#'   one number for all of them, or a named vector: a method (`c(MHR = 20)`) or
#'   a sensor and method (`c(outer_MHR = 20)`), which takes priority. Any left
#'   out are found by regression.
#' @param regression How to find the breakpoint: `"segmented"`, or
#'   `"enhanced"`, which also tests whether the relation above it is curved and
#'   keeps the curve in `comparisons` when it fits clearly better. Both give
#'   the same breakpoint and calibration. Default from the
#'   `calibration.regression` setting (`"segmented"`).
#' @param window Calibration window, as `c(lower, upper)` Peclet numbers.
#'   `upper` can be `"breakpoint"`. Give one window for every method, for
#'   example `c(0.3, "breakpoint")`, or a list named by method (`"MHR"`) or by
#'   sensor and method (`"outer_MHR"`), for example
#'   `list(MHR = c(0.3, "breakpoint"), Tmax_Coh = c(0.7, 1))`. Methods left out
#'   use the defaults (see Details).
#' @param fit `"linear"`, `"quadratic"` or `"auto"`, which uses a straight line
#'   unless a quadratic raises R-squared by more than 0.02. Default from the
#'   `calibration.fit` setting (`"auto"`).
#' @param min_points Fewest readings needed inside the window to make a fit.
#'   Default from the `calibration.min_points` setting (50).
#' @param check_flow Whether to leave out a sensor that shows no daily cycle
#'   while another does (`TRUE`, the default). `FALSE` calibrates every sensor.
#'
#' @return `x` with `vh_cal_cm_hr` added to the velocity table, `vh_cm_hr`
#'   updated, sensors and methods that could not be calibrated flagged, and
#'   `x$calibration` holding:
#'   - `primary`: the method calibrated to (`"HRM"`).
#'   - `regression`: the regression used to find the breakpoints.
#'   - `fits`: a tibble with one row per sensor and method: `sensor_position`,
#'     `method`, `breakpoint`, `breakpoint_source`, `fit_type`, `intercept`,
#'     `slope`, `quadratic`, `r_squared`, `rmse`, `n_points`,
#'     `window_lower_pe` and `window_upper_pe` (`NA` when the window ends at
#'     the breakpoint), `window_lower_cm_hr` and `window_upper_cm_hr` (the range
#'     of corrected HRM fitted), `calibrated`, and `reason`, which says why a
#'     pair was not calibrated.
#'   - `comparisons`: the breakpoint regressions, a list named
#'     `"<sensor>_<method>"` (`NULL` where there was none).
#'   - `data`: the readings each fit used, a list named the same way (`NULL`
#'     where the fit failed).
#'
#' @section Prerequisites:
#' Velocities from HRM and at least one other method, at the same sensor. Run
#' [correct_spacing()] and [correct_wound()] first, so that the other methods
#' are put on the scale of corrected HRM. The Peclet numbers come from
#' [correct_wound()]; without it they are calculated from the current HRM
#' velocity.
#'
#' @references
#' Forster M.A. (2019) The dual method approach (DMA) resolves measurement range
#'   limitations of heat pulse velocity sap flow sensors. *Forests* 10, 46.
#'   \doi{10.3390/f10010046}
#'
#' Ma Y., Ren R., Fu H., Si B., Kinar N.J., Liu G. & Steppe K. (2023)
#'   Comparing dual heat pulse methods with Peclet's number as universal switch
#'   to measure sap flow across a wide range. *Tree Physiology* 43, 1691-1703.
#'   \doi{10.1093/treephys/tpad071}
#'
#' Muggeo V.M.R. (2003) Estimating regression models with unknown break-points.
#'   *Statistics in Medicine* 22, 3055-3071. \doi{10.1002/sim.1545}
#'
#' @seealso [correct_wound()], [check_sensor_position()]
#'
#' @export
#'
#' @examples
#' set.seed(1)
#' n <- 200L
#' times <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC") +
#'   seq(0L, by = 1800L, length.out = n)
#' pulses <- seq_len(n)
#' mhr <- seq(0, 30, length.out = n)
#' hrm <- 0.2 + 0.9 * mhr + stats::rnorm(n, sd = 0.2)
#'
#' vh <- tibble::tibble(
#'   datetime = c(times, times),
#'   pulse_id = c(pulses, pulses),
#'   method = c(rep("HRM", n), rep("MHR", n)),
#'   sensor_position = rep("outer", 2L * n),
#'   vh_raw_cm_hr = c(hrm, mhr)
#' )
#'
#' # The probe and tree give the spacing and k for the Peclet number.
#' x <- sapflow(velocity = vh, probe = "symmetrical", tree = "generic",
#'              site = list(tz = "UTC"))
#' x <- calibrate_methods(x, breakpoint = 20, min_points = 20)
#' x$calibration$fits
#'
#' # MHR fitted only from Pe 0.1 up to the breakpoint
#' x <- calibrate_methods(x, breakpoint = 20, window = c(0.1, "breakpoint"),
#'                        min_points = 20)
calibrate_methods <- function(x,
                              secondary = NULL,
                              breakpoint = NULL,
                              regression = NULL,
                              window = NULL,
                              fit = NULL,
                              min_points = NULL,
                              check_flow = TRUE) {
  x <- begin_step(x, "calibrate_methods")
  args <- list(
    secondary = secondary,
    breakpoint = breakpoint,
    regression = regression,
    window = window,
    fit = fit,
    min_points = min_points,
    check_flow = check_flow
  )
  if (!is.logical(check_flow) || length(check_flow) != 1L || is.na(check_flow)) {
    stop("`check_flow` must be TRUE or FALSE.", call. = FALSE)
  }

  primary <- resolve_arg(NULL, x, "calibration.primary_method")
  regression <- resolve_arg(regression, x, "calibration.regression")
  # Objects built before the window setting existed use the package default.
  window_config <- config_value(
    x, "calibration.window",
    default = config_value(config_defaults(), "calibration.window")
  )
  fit <- resolve_arg(fit, x, "calibration.fit")
  min_points <- resolve_arg(min_points, x, "calibration.min_points")
  fallback_breakpoint <- resolve_arg(
    NULL, x, "calibration.fallback_breakpoint_cm_hr"
  )

  check_calibration_args(
    regression = regression,
    fit = fit,
    min_points = min_points
  )
  check_breakpoint_arg(breakpoint)
  check_window_arg(window)

  v <- x$velocity
  methods_present <- unique(v$method)
  secondary <- check_secondary_methods(
    secondary = secondary,
    primary = primary,
    methods_present = methods_present
  )

  vh_cal <- rep(NA_real_, nrow(v))
  fit_rows <- list()
  comparisons <- list()
  cal_data <- list()
  failed_idx <- integer(0L)
  failure_reasons <- character(0L)
  daily_flow <- if (check_flow) primary_daily_flow(x, v, primary) else list()
  # Peclet numbers for the window, kept to this step (apply_sdma() reads the
  # stored ones, or works them out the same way).
  v_window <- v
  v_window$peclet <- pulse_peclet(v, x, primary)

  sensors <- c("outer", "inner")
  for (sensor in sensors) {
    has_primary <- any(
      v$sensor_position == sensor & v$method == primary,
      na.rm = TRUE
    )
    if (!has_primary) {
      next
    }

    for (method in secondary) {
      row_idx <- which(v$sensor_position == sensor & v$method == method)
      if (length(row_idx) == 0L) {
        next
      }

      pair_key <- paste0(sensor, "_", method)

      if (identical(daily_flow[[sensor]], FALSE)) {
        reason <- sprintf(
          "the %s sensor's %s trace shows no clear daily cycle", sensor, primary
        )
        message(sprintf("%s (%s) was not calibrated: %s.", method, sensor, reason))
        failed_idx <- c(failed_idx, row_idx)
        failure_reasons <- c(failure_reasons,
                             sprintf("%s (%s): %s", method, sensor, reason))
        comparisons[pair_key] <- list(NULL)
        cal_data[pair_key] <- list(NULL)
        fit_rows[[length(fit_rows) + 1L]] <- uncalibrated_fit_row(
          sensor, method, NA_real_, NA_character_, "no_daily_flow"
        )
        next
      }

      win <- pair_window(window, window_config, sensor, method)
      bp_info <- pair_breakpoint(
        v = v,
        primary = primary,
        method = method,
        sensor = sensor,
        breakpoint = breakpoint,
        regression = regression,
        fallback_breakpoint = fallback_breakpoint,
        warn = is.na(win$upper)
      )
      comparisons[pair_key] <- list(bp_info$comparison)

      cal_out <- tryCatch(
        list(
          result = suppressMessages(
            calibrate_method_to_primary(
              vh_corrected = v_window,
              primary_method = primary,
              secondary_method = method,
              sensor_position = sensor,
              threshold_velocity = bp_info$breakpoint,
              window = win,
              fit_type = fit,
              min_points = min_points,
              verbose = FALSE,
              velocity_col = "vh_cm_hr"
            )
          ),
          error = NULL
        ),
        error = function(e) {
          list(result = NULL, error = conditionMessage(e))
        }
      )

      if (!is.null(cal_out$error)) {
        warning(
          sprintf(
            "%s (%s) was not calibrated: %s",
            method, sensor, cal_out$error
          ),
          call. = FALSE
        )
        failed_idx <- c(failed_idx, row_idx)
        failure_reasons <- c(
          failure_reasons,
          sprintf("%s (%s): %s", method, sensor, cal_out$error)
        )
        cal_data[pair_key] <- list(NULL)
        fit_rows[[length(fit_rows) + 1L]] <- uncalibrated_fit_row(
          sensor, method, scalar_num(bp_info$breakpoint), bp_info$source,
          cal_out$error, win
        )
        next
      }

      cal_res <- cal_out$result
      coefs <- unname(as.numeric(cal_res$coefficients))
      fit_type_res <- as.character(cal_res$fit_type)[1L]
      intercept <- if (length(coefs) >= 1L) coefs[1L] else NA_real_
      slope <- if (length(coefs) >= 2L) coefs[2L] else NA_real_
      is_quad <- identical(fit_type_res, "quadratic")
      quadratic <- if (is_quad && length(coefs) >= 3L) {
        coefs[3L]
      } else {
        NA_real_
      }

      raw_vh <- v$vh_cm_hr[row_idx]
      vh_cal[row_idx] <- if (is_quad) {
        intercept + slope * raw_vh + quadratic * raw_vh^2
      } else {
        intercept + slope * raw_vh
      }

      hw <- cal_res$window_cm_hr
      hw_lower <- if (length(hw) >= 1L) as.numeric(hw[1L]) else NA_real_
      hw_upper <- if (length(hw) >= 2L) as.numeric(hw[2L]) else NA_real_

      res_bp <- if (
        !is.null(cal_res$threshold) && length(cal_res$threshold) == 1L
      ) {
        as.numeric(cal_res$threshold)
      } else {
        scalar_num(bp_info$breakpoint)
      }

      cal_data[pair_key] <- list(cal_res$calibration_data)
      fit_rows[[length(fit_rows) + 1L]] <- list(
        sensor_position = sensor,
        method = method,
        breakpoint = res_bp,
        breakpoint_source = bp_info$source,
        fit_type = fit_type_res,
        intercept = intercept,
        slope = slope,
        quadratic = quadratic,
        r_squared = scalar_num(cal_res$r_squared),
        rmse = scalar_num(cal_res$rmse),
        n_points = scalar_int(cal_res$n_points),
        window_lower_pe = win$lower,
        window_upper_pe = win$upper,
        window_lower_cm_hr = hw_lower,
        window_upper_cm_hr = hw_upper,
        calibrated = TRUE,
        reason = NA_character_
      )
    }
  }

  fits <- fits_tibble(fit_rows)

  if (nrow(fits) == 0L) {
    stop(
      sprintf(
        "No method could be calibrated: no sensor contains both %s and %s.",
        primary, paste(secondary, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  if (!any(fits$calibrated)) {
    stop(
      sprintf(
        "No method could be calibrated: %s",
        paste(failure_reasons, collapse = "; ")
      ),
      call. = FALSE
    )
  }

  v$vh_cal_cm_hr <- vh_cal
  v <- refresh_vh_current(v)
  keep_cols <- intersect(velocity_schema()$column, names(v))
  x$velocity <- v[, keep_cols, drop = FALSE]

  if (length(failed_idx) > 0L) {
    flag_keys <- data.frame(
      pulse_id = v$pulse_id[failed_idx],
      method = v$method[failed_idx],
      sensor_position = v$sensor_position[failed_idx],
      stringsAsFactors = FALSE
    )
    x <- add_flags(
      x,
      keys = flag_keys,
      flag = "WARNING",
      reason = "not_calibrated",
      step = "calibrate_methods"
    )
  }

  x$calibration <- list(
    primary = primary,
    regression = regression,
    fits = fits,
    comparisons = comparisons,
    data = cal_data
  )

  x <- record_step(x, "calibrate_methods", args = args)
  validate_sapflow(x)
}

#' Validate resolved scalar calibration arguments
#'
#' @keywords internal
#' @noRd
check_calibration_args <- function(regression,
                                   fit,
                                   min_points) {
  if (
    !is.character(regression) ||
      length(regression) != 1L ||
      is.na(regression) ||
      !(regression %in% c("segmented", "enhanced"))
  ) {
    stop(
      "'regression' must be either \"segmented\" or \"enhanced\".",
      call. = FALSE
    )
  }

  if (
    !is.character(fit) ||
      length(fit) != 1L ||
      is.na(fit) ||
      !(fit %in% c("auto", "linear", "quadratic"))
  ) {
    stop(
      "'fit' must be \"auto\", \"linear\", or \"quadratic\".",
      call. = FALSE
    )
  }

  if (
    !is.numeric(min_points) ||
      length(min_points) != 1L ||
      !is.finite(min_points) ||
      min_points < 1
  ) {
    stop(
      "'min_points' must be a single finite number >= 1.",
      call. = FALSE
    )
  }

  invisible(TRUE)
}

#' Validate primary and secondary method selections
#'
#' @keywords internal
#' @noRd
check_secondary_methods <- function(secondary, primary, methods_present) {
  if (!(primary %in% methods_present)) {
    stop(
      sprintf(
        "Primary method '%s' is not present in velocity data.",
        primary
      ),
      call. = FALSE
    )
  }

  if (is.null(secondary)) {
    secondary <- setdiff(methods_present, primary)
    if (length(secondary) == 0L) {
      stop(
        sprintf(
          "Only %s is present, so there is nothing to calibrate.",
          primary
        ),
        call. = FALSE
      )
    }
    return(secondary)
  }

  if (!is.character(secondary) || length(secondary) == 0L || anyNA(secondary)) {
    stop(
      "'secondary' must be NULL or a non-empty character vector of method names.",
      call. = FALSE
    )
  }

  secondary <- unique(secondary)

  if (primary %in% secondary) {
    stop(
      sprintf(
        "Secondary methods cannot include the primary method '%s'.",
        primary
      ),
      call. = FALSE
    )
  }

  missing_methods <- setdiff(secondary, methods_present)
  if (length(missing_methods) > 0L) {
    stop(
      sprintf(
        "Requested secondary method(s) not present in data: %s.",
        paste(missing_methods, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  secondary
}

#' Validate the breakpoint argument
#'
#' @keywords internal
#' @noRd
check_breakpoint_arg <- function(breakpoint) {
  if (is.null(breakpoint)) {
    return(invisible(TRUE))
  }

  if (!is.numeric(breakpoint) || length(breakpoint) == 0L) {
    stop(
      "'breakpoint' must be NULL, a positive number, or a named numeric vector.",
      call. = FALSE
    )
  }

  if (any(!is.finite(breakpoint)) || any(breakpoint <= 0)) {
    stop(
      "All 'breakpoint' values must be finite positive numbers.",
      call. = FALSE
    )
  }

  nms <- names(breakpoint)
  if (is.null(nms)) {
    if (length(breakpoint) != 1L) {
      stop(
        "An unnamed 'breakpoint' must be a single positive number.",
        call. = FALSE
      )
    }
  } else {
    if (anyNA(nms) || any(!nzchar(nms))) {
      stop(
        "All entries in a named 'breakpoint' vector must have non-empty names.",
        call. = FALSE
      )
    }
    if (anyDuplicated(nms) > 0L) {
      stop(
        "Names in 'breakpoint' must be unique.",
        call. = FALSE
      )
    }
  }

  invisible(TRUE)
}

#' Look up a manual breakpoint for a sensor and method pair
#'
#' @keywords internal
#' @noRd
manual_breakpoint_for <- function(breakpoint, sensor, method) {
  if (is.null(breakpoint)) {
    return(NULL)
  }

  nms <- names(breakpoint)
  if (is.null(nms)) {
    return(unname(as.numeric(breakpoint[1L])))
  }

  pair_key <- paste0(sensor, "_", method)
  if (pair_key %in% nms) {
    return(unname(as.numeric(breakpoint[[pair_key]])))
  }
  if (method %in% nms) {
    return(unname(as.numeric(breakpoint[[method]])))
  }

  NULL
}

#' Read one calibration window
#'
#' @param w A length-2 vector or list: a lower Peclet number and an upper
#'   Peclet number or `"breakpoint"`.
#' @param what Where the window came from, for error messages.
#' @return `list(lower, upper)`, with `upper` `NA` for "up to the breakpoint".
#' @keywords internal
#' @noRd
normalise_window <- function(w, what = "window") {
  parts <- unlist(w, use.names = FALSE)
  if (length(parts) != 2L) {
    stop(sprintf("%s must have two values: a lower and an upper Peclet number.",
                 what), call. = FALSE)
  }
  lower <- suppressWarnings(as.numeric(parts[[1L]]))
  if (length(lower) != 1L || !is.finite(lower) || lower < 0) {
    stop(sprintf("The lower end of %s must be a Peclet number of 0 or more.",
                 what), call. = FALSE)
  }
  up <- parts[[2L]]
  if (is.character(up) && identical(tolower(trimws(up)), "breakpoint")) {
    return(list(lower = lower, upper = NA_real_))
  }
  upper <- suppressWarnings(as.numeric(up))
  if (length(upper) != 1L || !is.finite(upper) || upper <= lower) {
    stop(sprintf(
      "The upper end of %s must be \"breakpoint\" or a Peclet number above its lower end.",
      what), call. = FALSE)
  }
  list(lower = lower, upper = upper)
}

#' Validate the window argument
#'
#' @keywords internal
#' @noRd
check_window_arg <- function(window) {
  if (is.null(window)) return(invisible(TRUE))
  nms <- names(window)
  if (is.list(window) && !is.null(nms)) {
    if (anyNA(nms) || any(!nzchar(nms)) || anyDuplicated(nms) > 0L) {
      stop("A named `window` list needs unique, non-empty names.", call. = FALSE)
    }
    for (nm in nms) normalise_window(window[[nm]], sprintf("`window$%s`", nm))
  } else {
    normalise_window(window, "`window`")
  }
  invisible(TRUE)
}

#' The calibration window for one sensor and method pair
#'
#' A window given for the pair (`"outer_MHR"`) wins over one for the method,
#' which wins over a single window for every method; then the configured
#' window for the method, for the method without its `_SG` suffix, and the
#' configured default.
#'
#' @param window The `window` argument of [calibrate_methods()].
#' @param config The `calibration.window` settings.
#' @param sensor,method Sensor position and secondary method.
#' @return `list(lower, upper)` from `normalise_window()`.
#' @keywords internal
#' @noRd
pair_window <- function(window, config, sensor, method) {
  if (!is.null(window)) {
    if (is.list(window) && !is.null(names(window))) {
      for (key in c(paste0(sensor, "_", method), method)) {
        if (key %in% names(window)) {
          return(normalise_window(window[[key]], sprintf("`window$%s`", key)))
        }
      }
    } else {
      return(normalise_window(window, "`window`"))
    }
  }
  base <- sub("_SG$", "", method)
  for (key in unique(c(method, base, "default"))) {
    if (key %in% names(config)) {
      return(normalise_window(config[[key]],
                              sprintf("the calibration.window.%s setting", key)))
    }
  }
  list(lower = 0, upper = NA_real_)
}

#' Peclet number of every velocity row
#'
#' The Peclet number stored by [correct_wound()] on the primary method's
#' rows, or, where none is stored, `Pe = Vh x / k` from the primary method's
#' current velocity. Every method's row gets the value of the primary row with
#' the same pulse and sensor.
#'
#' @param v Velocity table.
#' @param x A `sapflow` object, for the probe spacing and thermal diffusivity.
#' @param primary Primary method name.
#' @return Numeric vector, one value per row of `v`.
#' @keywords internal
#' @noRd
pulse_peclet <- function(v, x, primary) {
  is_primary <- !is.na(v$method) & v$method == primary
  keys <- paste(v$pulse_id, v$sensor_position, sep = "\r")
  if ("peclet" %in% names(v) && any(!is.na(v$peclet[is_primary]))) {
    pe <- v$peclet[is_primary]
  } else {
    vp <- x$tree$velocity_parameters %||% velocity_parameters(x)
    pe <- (v$vh_cm_hr[is_primary] / 3600) * vp$probe_spacing / vp$k
  }
  pe[match(keys, keys[is_primary])]
}

#' Resolve the breakpoint for one sensor and method pair
#'
#' @keywords internal
#' @noRd
pair_breakpoint <- function(v,
                            primary,
                            method,
                            sensor,
                            breakpoint,
                            regression,
                            fallback_breakpoint,
                            warn = TRUE) {
  manual_bp <- manual_breakpoint_for(breakpoint, sensor, method)
  if (!is.null(manual_bp)) {
    return(list(
      breakpoint = manual_bp,
      source = "manual",
      comparison = NULL
    ))
  }

  comp_out <- tryCatch(
    list(
      result = suppressMessages(
        if (identical(regression, "segmented")) {
          compare_methods_segmented(
            vh_corrected = v,
            primary_method = primary,
            secondary_method = method,
            sensor_position = sensor,
            verbose = FALSE,
            velocity_col = "vh_cm_hr"
          )
        } else {
          compare_methods_enhanced(
            vh_corrected = v,
            primary_method = primary,
            secondary_method = method,
            sensor_position = sensor,
            try_quadratic = TRUE,
            velocity_col = "vh_cm_hr",
            verbose = FALSE
          )
        }
      ),
      error = NULL
    ),
    error = function(e) {
      list(result = NULL, error = conditionMessage(e))
    }
  )

  bp <- if (!is.null(comp_out$result)) comp_out$result$breakpoint else NA_real_
  if (is.numeric(bp) && length(bp) == 1L && is.finite(bp)) {
    return(list(
      breakpoint = unname(as.numeric(bp)),
      source = regression,
      comparison = comp_out$result
    ))
  }

  # A window that ends at a Peclet number does not use the breakpoint, so a
  # missing one only matters when the window ends at it.
  if (warn) {
    warning(
      sprintf(
        paste0(
          "Could not estimate breakpoint for %s (%s); ",
          "using the fallback breakpoint of %g cm hr^-1."
        ),
        method, sensor, fallback_breakpoint
      ),
      call. = FALSE
    )
  }

  list(
    breakpoint = unname(as.numeric(fallback_breakpoint)),
    source = "fallback",
    comparison = comp_out$result
  )
}

#' Assemble the calibration fits tibble
#'
#' @keywords internal
#' @noRd
fits_tibble <- function(rows) {
  tibble::tibble(
    sensor_position = vapply(rows, `[[`, character(1L), "sensor_position"),
    method = vapply(rows, `[[`, character(1L), "method"),
    breakpoint = vapply(rows, `[[`, numeric(1L), "breakpoint"),
    breakpoint_source = vapply(rows, `[[`, character(1L), "breakpoint_source"),
    fit_type = vapply(rows, `[[`, character(1L), "fit_type"),
    intercept = vapply(rows, `[[`, numeric(1L), "intercept"),
    slope = vapply(rows, `[[`, numeric(1L), "slope"),
    quadratic = vapply(rows, `[[`, numeric(1L), "quadratic"),
    r_squared = vapply(rows, `[[`, numeric(1L), "r_squared"),
    rmse = vapply(rows, `[[`, numeric(1L), "rmse"),
    n_points = vapply(rows, `[[`, integer(1L), "n_points"),
    window_lower_pe = vapply(rows, `[[`, numeric(1L), "window_lower_pe"),
    window_upper_pe = vapply(rows, `[[`, numeric(1L), "window_upper_pe"),
    window_lower_cm_hr = vapply(rows, `[[`, numeric(1L), "window_lower_cm_hr"),
    window_upper_cm_hr = vapply(rows, `[[`, numeric(1L), "window_upper_cm_hr"),
    calibrated = vapply(rows, `[[`, logical(1L), "calibrated"),
    reason = vapply(rows, `[[`, character(1L), "reason")
  )
}

#' A fits row for a pair that was not calibrated
#'
#' @param sensor,method Sensor position and secondary method.
#' @param breakpoint,breakpoint_source Threshold found, if any, and its source.
#' @param reason Why the pair was not calibrated.
#' @param window The pair's calibration window from `pair_window()`, if known.
#' @return Named list in the layout `fits_tibble()` expects.
#' @keywords internal
#' @noRd
uncalibrated_fit_row <- function(sensor, method, breakpoint, breakpoint_source,
                                 reason, window = NULL) {
  list(
    sensor_position = sensor, method = method, breakpoint = breakpoint,
    breakpoint_source = breakpoint_source, fit_type = NA_character_,
    intercept = NA_real_, slope = NA_real_, quadratic = NA_real_,
    r_squared = NA_real_, rmse = NA_real_, n_points = NA_integer_,
    window_lower_pe = window$lower %||% NA_real_,
    window_upper_pe = window$upper %||% NA_real_,
    window_lower_cm_hr = NA_real_, window_upper_cm_hr = NA_real_,
    calibrated = FALSE, reason = reason
  )
}

#' Does each sensor's primary-method trace show a daily cycle?
#'
#' @param x A `sapflow` object.
#' @param v Its velocity table.
#' @param primary Primary method name.
#' @return Named list of logicals by sensor position; `NA` where too few days
#'   were available to judge, or where no sensor shows a daily cycle.
#' @keywords internal
#' @noRd
primary_daily_flow <- function(x, v, primary) {
  hours <- function(key) as.numeric(unlist(config_value(x, key)))
  sig <- sensor_signal(
    v = v, method = primary,
    min_days = config_value(x, "sensor_check.min_days"),
    shape_r2_min = config_value(x, "sensor_check.shape_r2_min"),
    amplitude_min = config_value(x, "sensor_check.amplitude_min_cm_hr"),
    amplitude_rel_min = config_value(x, "sensor_check.amplitude_rel_min"),
    midday_hours = hours("sensor_check.midday_hours"),
    predawn_hours = hours("sensor_check.predawn_hours")
  )
  flow <- sig$daily_flow
  # With no sensor showing a daily cycle there is nothing to compare against
  # (a short or synthetic record, say), so no sensor is held back.
  if (!any(flow %in% TRUE)) flow[] <- NA
  stats::setNames(as.list(flow), sig$sensor_position)
}

#' Coerce a value to a length-one numeric scalar
#'
#' @keywords internal
#' @noRd
scalar_num <- function(val) {
  if (is.null(val) || length(val) == 0L) {
    return(NA_real_)
  }
  unname(as.numeric(val)[1L])
}

#' Coerce a value to a length-one integer scalar
#'
#' @keywords internal
#' @noRd
scalar_int <- function(val) {
  if (is.null(val) || length(val) == 0L) {
    return(NA_integer_)
  }
  unname(as.integer(val)[1L])
}
