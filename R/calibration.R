# Calibration of secondary velocity methods (MHR, Tmax) onto corrected HRM.
#
# Drafted by the Antigravity CLI from a spec, reviewed and tested against the
# legacy-0.9.3 golden fixtures. The regression and fitting maths are the legacy
# compare_methods_segmented(), compare_methods_enhanced() and
# calibrate_method_to_primary().

#' Calibrate secondary methods to HRM
#'
#' Maps secondary heat-pulse velocity methods onto the corrected Heat Ratio
#' Method (HRM) scale so that velocities from different methods can be
#' combined seamlessly across the full flow range.
#'
#' HRM is accurate at low and reverse sap flows, where thermal diffusion
#' dominates, but saturates at high velocities when the downstream temperature
#' ratio loses sensitivity. Secondary methods such as Maximum Heat Ratio (MHR)
#' and Tmax (Cohen or Kluitenberg) remain responsive at high flow, yet read on
#' a slightly different scale to HRM because of probe geometry and thermal
#' assumptions.
#'
#' For each sensor position (`"outer"` and `"inner"`) and secondary method,
#' this step fits a regression of corrected HRM velocity against the secondary
#' method within a calibration window. By default, a threshold is estimated
#' separately for each sensor and method as the breakpoint of a segmented
#' regression of HRM on the secondary method, where HRM begins to saturate
#' (Muggeo 2003). The fitted equation is then applied to every observation of
#' that secondary method and sensor, storing the result in `vh_cal_cm_hr`,
#' which becomes the current velocity (`vh_cm_hr`) for those rows. HRM rows
#' are left unchanged.
#'
#' The calibration window is set in Peclet numbers (`Pe = Vh x / k`, from the
#' spacing-corrected HRM velocity before wound correction, the same value
#' [apply_sdma()] switches on), so that it means the same on every tree,
#' probe and tree settings. Each method is fitted only where both it and HRM respond to
#' flow: MHR changes little at low flow, and Tmax meets HRM only from about
#' `Pe = 0.7`, so readings below those points would steepen the fit and make
#' the calibrated method overshoot where it is used. The window's upper end is
#' either a Peclet number or the threshold (`"threshold"`). Defaults for each
#' method are in the `calibration.window` settings. The fit itself is still
#' made against wound-corrected HRM, so the calibration carries the HRM wound
#' correction over to the secondary method.
#'
#' This formalises a spreadsheet method developed by T.M. Bleby
#' (unpublished), in which HRM and MHR velocities were sorted and HRM was
#' aligned to MHR below the point where the two diverge. Here that point is
#' found objectively as the regression breakpoint. Forster (2019) also used
#' breakpoint analysis to locate where HRM saturates.
#'
#' Ma et al. (2023) found a discontinuity at the point where a dual method
#' switches from HRM to the secondary method, which they attributed to the
#' methods' different sensitivity to probe spacing, probe geometry and wound
#' correction, and left for further research. Calibrating the secondary method
#' onto the corrected HRM scale before [apply_sdma()] switches between them is
#' intended to reduce that step.
#'
#' This step requires at least two methods in `x$velocity`. Datasets containing
#' only HRM (whether calculated or imported) do not need cross-method
#' calibration and should skip this step and continue straight to subsequent
#' processing.
#'
#' With `check_flow = TRUE`, a sensor whose primary-method trace shows no
#' clear daily cycle while another sensor's does, such as an inner sensor in
#' heartwood, is not calibrated: a fit there would describe
#' noise, not flow. Its secondary values are left as they are, flagged
#' `WARNING` (`not_calibrated`), and [apply_sdma()] keeps the primary method
#' for that sensor. The daily-cycle test is the one used by
#' [check_sensor_position()], with its thresholds from the `sensor_check`
#' settings.
#'
#' @param x A `sapflow` object containing velocity estimates for the primary
#'   method and at least one secondary method.
#' @param secondary Character vector of secondary method names to calibrate
#'   against the primary method. Defaults to `NULL`, which calibrates every
#'   method present in `x$velocity` other than the primary method.
#' @param threshold Optional threshold velocity in cm hr^-1^ (wound-corrected
#'   HRM) where HRM stops being reliable; the calibration window ends there when
#'   its upper end is `"threshold"`. May be `NULL` (default, estimate each
#'   sensor-by-method threshold by regression), a single unnamed positive
#'   number (applied to all sensors and methods), or a named numeric vector
#'   whose names are either a method (e.g., `"MHR"`) or `"sensor_method"`
#'   (e.g., `"outer_MHR"`). More specific `"sensor_method"` entries override
#'   method-level entries; any pair without a matching entry falls back to
#'   regression.
#' @param regression Character scalar specifying the breakpoint regression used
#'   when `threshold` is not supplied for a pair: `"segmented"` or `"enhanced"`.
#'   Defaults to `NULL`, which resolves from configuration
#'   (`"calibration.regression"`).
#' @param window Calibration window as `c(lower, upper)` Peclet numbers
#'   (dimensionless). `lower` is a number of zero or more; `upper` is a larger
#'   number or `"threshold"`, for up to the threshold. Either one window for
#'   every method, e.g. `c(0.3, "threshold")`, or a named list whose names are a
#'   method (`"MHR"`) or `"sensor_method"` (`"outer_MHR"`), e.g.
#'   `list(MHR = c(0.3, "threshold"), Tmax_Coh = c(0.7, 1))`. Methods not named
#'   use the configured window. Defaults to `NULL`, resolving from
#'   configuration (`"calibration.window"`).
#' @param fit Character scalar specifying the calibration model form: `"auto"`,
#'   `"linear"`, or `"quadratic"`. Defaults to `NULL`, resolving from
#'   configuration (`"calibration.fit"`).
#' @param min_points Numeric scalar giving the minimum number of paired
#'   observations (count) required inside the calibration window to fit a
#'   calibration. Defaults to `NULL`, resolving from configuration
#'   (`"calibration.min_points"`).
#' @param check_flow Logical. When `TRUE` (default), leave uncalibrated any
#'   sensor whose primary-method trace shows no daily cycle while another
#'   sensor's does. Set `FALSE` to calibrate every sensor regardless.
#'
#' @return The updated `sapflow` object `x` with `vh_cal_cm_hr` added to
#'   `x$velocity`, `vh_cm_hr` refreshed, any uncalibrated pairs flagged, and
#'   `x$calibration` populated with a list containing:
#'   - `primary`: character name of the primary method.
#'   - `regression`: character name of the breakpoint regression method.
#'   - `fits`: tibble with one row per attempted sensor-by-method pair
#'     (`sensor_position`, `method`, `threshold`, `threshold_source`,
#'     `fit_type`, `intercept`, `slope`, `quadratic`, `r_squared`, `rmse`,
#'     `n_points`, `window_lower_pe`, `window_upper_pe` (`NA` when the window
#'     ends at the threshold), `window_lower_cm_hr` and `window_upper_cm_hr`
#'     (the range of corrected HRM fitted), `calibrated`, and `reason`, which
#'     says why a pair was not calibrated).
#'   - `comparisons`: named list (`"<sensor>_<method>"`) of breakpoint
#'     regression objects (or `NULL`).
#'   - `data`: named list (`"<sensor>_<method>"`) of paired calibration data
#'     frames (or `NULL` for failed pairs).
#'
#' @section Prerequisites:
#' Requires `x$velocity` to contain the primary method (by default `"HRM"`)
#' alongside at least one secondary method on at least one shared sensor
#' position. In a standard workflow, spacing and wound corrections should be
#' applied beforehand so that secondary methods are calibrated onto the
#' corrected HRM scale. The Peclet numbers come from [correct_wound()]; without
#' it they are calculated from the current HRM velocity.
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
#' x <- calibrate_methods(x, threshold = 20, min_points = 20)
#' x$calibration$fits
#'
#' # MHR fitted only from Pe 0.1 up to the threshold
#' x <- calibrate_methods(x, threshold = 20, window = c(0.1, "threshold"),
#'                        min_points = 20)
calibrate_methods <- function(x,
                              secondary = NULL,
                              threshold = NULL,
                              regression = NULL,
                              window = NULL,
                              fit = NULL,
                              min_points = NULL,
                              check_flow = TRUE) {
  x <- begin_step(x, "calibrate_methods")
  args <- list(
    secondary = secondary,
    threshold = threshold,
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
  fallback_threshold <- resolve_arg(
    NULL, x, "calibration.fallback_threshold_cm_hr"
  )

  check_calibration_args(
    regression = regression,
    fit = fit,
    min_points = min_points
  )
  check_threshold_arg(threshold)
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
      thr_info <- pair_threshold(
        v = v,
        primary = primary,
        method = method,
        sensor = sensor,
        threshold = threshold,
        regression = regression,
        fallback_threshold = fallback_threshold,
        warn = is.na(win$upper)
      )
      comparisons[pair_key] <- list(thr_info$comparison)

      cal_out <- tryCatch(
        list(
          result = suppressMessages(
            calibrate_method_to_primary(
              vh_corrected = v_window,
              primary_method = primary,
              secondary_method = method,
              sensor_position = sensor,
              threshold_velocity = thr_info$threshold,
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
          sensor, method, scalar_num(thr_info$threshold), thr_info$source,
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

      res_thr <- if (
        !is.null(cal_res$threshold) && length(cal_res$threshold) == 1L
      ) {
        as.numeric(cal_res$threshold)
      } else {
        scalar_num(thr_info$threshold)
      }

      cal_data[pair_key] <- list(cal_res$calibration_data)
      fit_rows[[length(fit_rows) + 1L]] <- list(
        sensor_position = sensor,
        method = method,
        threshold = res_thr,
        threshold_source = thr_info$source,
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

#' Validate the threshold argument
#'
#' @keywords internal
#' @noRd
check_threshold_arg <- function(threshold) {
  if (is.null(threshold)) {
    return(invisible(TRUE))
  }

  if (!is.numeric(threshold) || length(threshold) == 0L) {
    stop(
      "'threshold' must be NULL, a positive number, or a named numeric vector.",
      call. = FALSE
    )
  }

  if (any(!is.finite(threshold)) || any(threshold <= 0)) {
    stop(
      "All 'threshold' values must be finite positive numbers.",
      call. = FALSE
    )
  }

  nms <- names(threshold)
  if (is.null(nms)) {
    if (length(threshold) != 1L) {
      stop(
        "An unnamed 'threshold' must be a single positive number.",
        call. = FALSE
      )
    }
  } else {
    if (anyNA(nms) || any(!nzchar(nms))) {
      stop(
        "All entries in a named 'threshold' vector must have non-empty names.",
        call. = FALSE
      )
    }
    if (anyDuplicated(nms) > 0L) {
      stop(
        "Names in 'threshold' must be unique.",
        call. = FALSE
      )
    }
  }

  invisible(TRUE)
}

#' Look up a manual threshold for a sensor and method pair
#'
#' @keywords internal
#' @noRd
manual_threshold_for <- function(threshold, sensor, method) {
  if (is.null(threshold)) {
    return(NULL)
  }

  nms <- names(threshold)
  if (is.null(nms)) {
    return(unname(as.numeric(threshold[1L])))
  }

  pair_key <- paste0(sensor, "_", method)
  if (pair_key %in% nms) {
    return(unname(as.numeric(threshold[[pair_key]])))
  }
  if (method %in% nms) {
    return(unname(as.numeric(threshold[[method]])))
  }

  NULL
}

#' Read one calibration window
#'
#' @param w A length-2 vector or list: a lower Peclet number and an upper
#'   Peclet number or `"threshold"`.
#' @param what Where the window came from, for error messages.
#' @return `list(lower, upper)`, with `upper` `NA` for "up to the threshold".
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
  if (is.character(up) && identical(tolower(trimws(up)), "threshold")) {
    return(list(lower = lower, upper = NA_real_))
  }
  upper <- suppressWarnings(as.numeric(up))
  if (length(upper) != 1L || !is.finite(upper) || upper <= lower) {
    stop(sprintf(
      "The upper end of %s must be \"threshold\" or a Peclet number above its lower end.",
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

#' Resolve threshold for one sensor and method pair
#'
#' @keywords internal
#' @noRd
pair_threshold <- function(v,
                                    primary,
                                    method,
                                    sensor,
                                    threshold,
                                    regression,
                                    fallback_threshold,
                                    warn = TRUE) {
  manual_thr <- manual_threshold_for(threshold, sensor, method)
  if (!is.null(manual_thr)) {
    return(list(
      threshold = manual_thr,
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
      threshold = unname(as.numeric(bp)),
      source = regression,
      comparison = comp_out$result
    ))
  }

  # A window that ends at a Peclet number does not use the threshold, so a
  # missing breakpoint only matters when the window ends at it.
  if (warn) {
    warning(
      sprintf(
        paste0(
          "Could not estimate breakpoint for %s (%s); ",
          "using fallback threshold of %g cm hr^-1."
        ),
        method, sensor, fallback_threshold
      ),
      call. = FALSE
    )
  }

  list(
    threshold = unname(as.numeric(fallback_threshold)),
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
    threshold = vapply(rows, `[[`, numeric(1L), "threshold"),
    threshold_source = vapply(rows, `[[`, character(1L), "threshold_source"),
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
#' @param threshold,threshold_source Threshold found, if any, and its source.
#' @param reason Why the pair was not calibrated.
#' @param window The pair's calibration window from `pair_window()`, if known.
#' @return Named list in the layout `fits_tibble()` expects.
#' @keywords internal
#' @noRd
uncalibrated_fit_row <- function(sensor, method, threshold, threshold_source,
                                 reason, window = NULL) {
  list(
    sensor_position = sensor, method = method, threshold = threshold,
    threshold_source = threshold_source, fit_type = NA_character_,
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
