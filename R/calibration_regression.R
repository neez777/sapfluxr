# R/04a_method_calibration.R
# Method Calibration and Transformation
# Aligns secondary methods (e.g., MHR) to primary method scale (e.g., HRM)

#' Method Calibration Functions
#'
#' Functions for calibrating secondary heat pulse velocity methods to a primary
#' method scale. Implements the workflow used in Excel-based processing where
#' methods are aligned using regression in their overlap region.
#'
#' @name method_calibration
#' @keywords internal
NULL

#' Find Optimal Calibration Threshold
#'
#' Automatically determines the best velocity threshold for calibrating a
#' secondary method to a primary method by testing multiple thresholds and
#' comparing R-squared values.
#'
#' @param vh_corrected Data frame of corrected velocity data (after spacing
#'   correction). Must contain columns: pulse_id, method, sensor_position, Vh_cm_hr.
#' @param primary_method Primary method name (default: "HRM"). This is the
#'   "source of truth" method, typically HRM for low flows.
#' @param secondary_method Secondary method name to calibrate (e.g., "MHR").
#' @param sensor_position Sensor position to analyse ("outer" or "inner").
#' @param threshold_start Minimum velocity threshold to test (cm/hr) (default: 0).
#' @param threshold_max Maximum velocity threshold to test (cm/hr) (default: 20).
#' @param threshold_step Increment between thresholds (cm/hr) (default: 0.5).
#' @param fit_type Type of fit: "linear", "quadratic", or "auto" (default: "auto").
#'   "auto" tries both and selects based on R^2 improvement.
#' @param min_points Minimum number of points required for valid calibration (default: 50).
#' @param verbose Logical indicating whether to print progress (default: FALSE).
#' @param manual_threshold Numeric value to manually specify threshold (cm/hr).
#'   If provided, skips automatic optimization and uses this threshold directly.
#'   Useful when you want to use a specific threshold based on domain knowledge
#'   or visual inspection of R^2 vs threshold plot. Default: NULL (automatic).
#' @param velocity_col Name of velocity column to use (default: "Vh_cm_hr").
#'
#' @return A list with components \code{optimal_threshold} (velocity threshold
#'   with highest R^2), \code{optimal_r_squared} (R^2 value at optimal threshold),
#'   \code{optimal_calibration} (full calibration object), \code{threshold_results}
#'   (data frame of tested thresholds with R^2, RMSE, n_points), \code{plots}
#'   (diagnostic plots if \code{create_plots = TRUE}), \code{primary_method},
#'   \code{secondary_method}, and \code{sensor_position}
#'
#' @details
#' **Threshold Selection Process:**
#'
#' This function automates the process of finding the optimal velocity threshold
#' for method calibration:
#'
#' 1. Tests thresholds from \code{threshold_start} to \code{threshold_max} by
#'    \code{threshold_step} (e.g., 0, 0.5, 1.0, 1.5, ..., 20 cm/hr)
#' 2. At each threshold, filters data to points where primary method <= threshold
#' 3. Fits relationship between primary and secondary methods on this valid region
#' 4. Records R^2, RMSE, and number of points
#' 5. Identifies the maximum threshold that maintains high R^2 (where methods still agree)
#'
#' **Interpretation:**
#'
#' The optimal threshold represents the maximum velocity up to which both methods
#' are valid and show strong correlation. This is the "divergence point" where
#' the primary method (typically HRM) begins to fail. Data below the threshold
#' is used for calibration (where both methods are reliable). The resulting
#' calibration coefficients are then applied to transform the secondary method
#' values above the threshold (where the primary fails but secondary continues).
#'
#' **Diagnostic Plots:**
#'
#' When \code{create_plots = TRUE}, generates:
#' \itemize{
#'   \item **R^2 vs Threshold**: Shows how correlation changes with threshold
#'   \item **Calibration Scatter**: HRM vs MHR with line of best fit at optimal threshold
#' }
#'
#' @examples
#' \dontrun{
#' # Find optimal threshold for MHR calibration
#' threshold_result <- find_optimal_calibration_threshold(
#'   vh_corrected = vh_corrected,
#'   primary_method = "HRM",
#'   secondary_method = "MHR",
#'   sensor_position = "outer",
#'   threshold_max = 20,
#'   threshold_step = 0.5
#' )
#'
#' # View results
#' print(threshold_result$optimal_threshold)
#' print(threshold_result$optimal_r_squared)
#' print(threshold_result$threshold_results)
#'
#' # View plots
#' print(threshold_result$plots$r_squared_plot)
#' print(threshold_result$plots$calibration_plot)
#' }
#'
#' @family method calibration functions
#' @keywords internal
#' @noRd
find_optimal_calibration_threshold <- function(vh_corrected,
                                                primary_method = "HRM",
                                                secondary_method,
                                                sensor_position = "outer",
                                                threshold_start = 0,
                                                threshold_max = 20,
                                                threshold_step = 0.5,
                                                fit_type = "auto",
                                                min_points = 50,
                                                verbose = FALSE,
                                                manual_threshold = NULL,
                                                velocity_col = "Vh_cm_hr") {

  # Input validation
  if (!is.data.frame(vh_corrected)) {
    stop("vh_corrected must be a data frame")
  }

  required_cols <- c("pulse_id", "method", "sensor_position", velocity_col)
  missing_cols <- setdiff(required_cols, names(vh_corrected))
  if (length(missing_cols) > 0) {
    stop("vh_corrected missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  if (!primary_method %in% vh_corrected$method) {
    stop("primary_method '", primary_method, "' not found in data")
  }

  if (!secondary_method %in% vh_corrected$method) {
    stop("secondary_method '", secondary_method, "' not found in data")
  }

  if (threshold_start < 0) {
    stop("threshold_start must be >= 0")
  }

  if (threshold_max <= threshold_start) {
    stop("threshold_max must be greater than threshold_start")
  }

  if (threshold_step <= 0) {
    stop("threshold_step must be > 0")
  }

  # Generate threshold sequence
  thresholds <- seq(threshold_start, threshold_max, by = threshold_step)

  if (verbose) {
    cat("\n")
    cat(strrep("=", 72), "\n")
    cat("OPTIMAL CALIBRATION THRESHOLD SEARCH\n")
    cat(strrep("=", 72), "\n")
    cat("\n")
    cat("Primary method:", primary_method, "\n")
    cat("Secondary method:", secondary_method, "\n")
    cat("Sensor position:", toupper(sensor_position), "\n")
    cat("Threshold range:", threshold_start, "-", threshold_max, "cm/hr\n")
    cat("Step size:", threshold_step, "cm/hr\n")
    cat("Testing", length(thresholds), "thresholds...\n")
    cat("\n")
  }

  # Extract data for both methods
  primary_data <- vh_corrected[
    vh_corrected$method == primary_method &
    vh_corrected$sensor_position == sensor_position,
  ]

  secondary_data <- vh_corrected[
    vh_corrected$method == secondary_method &
    vh_corrected$sensor_position == sensor_position,
  ]

  if (nrow(primary_data) == 0 || nrow(secondary_data) == 0) {
    stop("No data found for one or both methods at sensor position: ", sensor_position)
  }

  # Merge by pulse_id
  merged_data <- merge(
    primary_data[, c("pulse_id", velocity_col)],
    secondary_data[, c("pulse_id", velocity_col)],
    by = "pulse_id",
    suffixes = c("_primary", "_secondary")
  )

  # Rename columns to standard names so the rest of the script works
  primary_col <- paste0(velocity_col, "_primary")
  secondary_col <- paste0(velocity_col, "_secondary")
  names(merged_data)[names(merged_data) == primary_col] <- "Vh_cm_hr_primary"
  names(merged_data)[names(merged_data) == secondary_col] <- "Vh_cm_hr_secondary"

  # Force columns to be plain numeric vectors (destroys any nested data.frames or tibble structures)
  merged_data$Vh_cm_hr_primary <- as.numeric(unlist(merged_data$Vh_cm_hr_primary))
  merged_data$Vh_cm_hr_secondary <- as.numeric(unlist(merged_data$Vh_cm_hr_secondary))

  primary_col <- "Vh_cm_hr_primary"
  secondary_col <- "Vh_cm_hr_secondary"

  if (nrow(merged_data) == 0) {
    stop("No matching pulse_ids between methods")
  }

  # ============================================================================
  # MANUAL THRESHOLD MODE: Skip optimization if manual threshold provided
  # ============================================================================
  if (!is.null(manual_threshold)) {
    if (verbose) {
      cat("\n")
      cat(strrep("=", 72), "\n")
      cat("MANUAL CALIBRATION THRESHOLD\n")
      cat(strrep("=", 72), "\n")
      cat("\n")
      cat("Primary method:", primary_method, "\n")
      cat("Secondary method:", secondary_method, "\n")
      cat("Sensor position:", toupper(sensor_position), "\n")
      cat("Manual threshold:", manual_threshold, "cm/hr\n")
      cat("\n")
    }

    # Perform calibration at manual threshold
    manual_calibration <- calibrate_method_to_primary(
      vh_corrected = vh_corrected,
      primary_method = primary_method,
      secondary_method = secondary_method,
      sensor_position = sensor_position,
      threshold_velocity = manual_threshold,
      fit_type = fit_type,
      min_points = min_points,
      verbose = verbose,
      velocity_col = velocity_col
    )

    # Create minimal threshold_results with just the manual threshold
    threshold_results <- data.frame(
      threshold = manual_threshold,
      r_squared = manual_calibration$r_squared,
      rmse = manual_calibration$rmse,
      n_points = manual_calibration$n_points,
      fit_type_used = manual_calibration$fit_type,
      stringsAsFactors = FALSE
    )

    # Create result object
    result <- list(
      optimal_threshold = manual_threshold,
      optimal_r_squared = manual_calibration$r_squared,
      optimal_calibration = manual_calibration,
      threshold_results = threshold_results,
      primary_method = primary_method,
      secondary_method = secondary_method,
      sensor_position = sensor_position,
      manual_mode = TRUE
    )

    if (verbose) {
      cat(strrep("=", 72), "\n")
      cat("\n")
    }

    class(result) <- c("threshold_optimization_result", "list")
    return(result)
  }

  # ============================================================================
  # AUTOMATIC THRESHOLD OPTIMIZATION MODE
  # ============================================================================

  # Initialize results storage
  results <- data.frame(
    threshold = numeric(length(thresholds)),
    r_squared = numeric(length(thresholds)),
    rmse = numeric(length(thresholds)),
    n_points = integer(length(thresholds)),
    fit_type_used = character(length(thresholds)),
    stringsAsFactors = FALSE
  )

  # Test each threshold
  for (i in seq_along(thresholds)) {
    threshold <- thresholds[i]

    # Filter to VALID calibration range (data BELOW threshold where both methods agree)
    calib_data <- merged_data[merged_data$Vh_cm_hr_primary <= threshold, ]

    # Check minimum points
    if (nrow(calib_data) < min_points) {
      results$threshold[i] <- threshold
      results$r_squared[i] <- NA_real_
      results$rmse[i] <- NA_real_
      results$n_points[i] <- nrow(calib_data)
      results$fit_type_used[i] <- NA_character_
      next
    }

    # Determine fit type for this threshold
    if (fit_type == "auto") {
      # Try both fits
      tryCatch({
        linear_fit <- lm(Vh_cm_hr_primary ~ Vh_cm_hr_secondary, data = calib_data)
        quad_fit <- lm(Vh_cm_hr_primary ~ Vh_cm_hr_secondary + I(Vh_cm_hr_secondary^2),
                       data = calib_data)

        r2_linear <- summary(linear_fit)$r.squared
        r2_quad <- summary(quad_fit)$r.squared

        # Use quadratic only when it improves R^2 by > 0.02 AND is concave-up.
        # Concave-down (coef[3] < 0) creates a vertex ceiling on extrapolation.
        quad_concave_down <- coef(quad_fit)[3] < 0
        if (r2_quad - r2_linear > 0.02 && !quad_concave_down) {
          final_fit <- quad_fit
          fit_used <- "quadratic"
          r2 <- r2_quad
        } else {
          final_fit <- linear_fit
          fit_used <- "linear"
          r2 <- r2_linear
        }
      }, error = function(e) {
        # If fitting fails, return NAs
        results$threshold[i] <<- threshold
        results$r_squared[i] <<- NA_real_
        results$rmse[i] <<- NA_real_
        results$n_points[i] <<- nrow(calib_data)
        results$fit_type_used[i] <<- "error"
        return(NULL)
      })

      if (results$fit_type_used[i] == "error") next

    } else if (fit_type == "linear") {
      tryCatch({
        final_fit <- lm(Vh_cm_hr_primary ~ Vh_cm_hr_secondary, data = calib_data)
        r2 <- summary(final_fit)$r.squared
        fit_used <- "linear"
      }, error = function(e) {
        results$threshold[i] <<- threshold
        results$r_squared[i] <<- NA_real_
        results$rmse[i] <<- NA_real_
        results$n_points[i] <<- nrow(calib_data)
        results$fit_type_used[i] <<- "error"
        return(NULL)
      })

      if (results$fit_type_used[i] == "error") next

    } else if (fit_type == "quadratic") {
      tryCatch({
        final_fit <- lm(Vh_cm_hr_primary ~ Vh_cm_hr_secondary + I(Vh_cm_hr_secondary^2),
                        data = calib_data)
        r2 <- summary(final_fit)$r.squared
        fit_used <- "quadratic"
      }, error = function(e) {
        results$threshold[i] <<- threshold
        results$r_squared[i] <<- NA_real_
        results$rmse[i] <<- NA_real_
        results$n_points[i] <<- nrow(calib_data)
        results$fit_type_used[i] <<- "error"
        return(NULL)
      })

      if (results$fit_type_used[i] == "error") next
    }

    # Calculate RMSE
    predictions <- predict(final_fit, calib_data)
    rmse <- sqrt(mean((predictions - calib_data$Vh_cm_hr_primary)^2))

    # Store results
    results$threshold[i] <- threshold
    results$r_squared[i] <- r2
    results$rmse[i] <- rmse
    results$n_points[i] <- nrow(calib_data)
    results$fit_type_used[i] <- fit_used
  }

  # Remove rows with NA R^2
  valid_results <- results[!is.na(results$r_squared), ]

  if (nrow(valid_results) == 0) {
    stop("No valid calibrations found. Try:\n",
         "  - Reducing threshold_max\n",
         "  - Reducing min_points\n",
         "  - Checking data quality")
  }

  # Find optimal threshold (maximum R^2)
  optimal_idx <- which.max(valid_results$r_squared)
  optimal_threshold <- valid_results$threshold[optimal_idx]
  optimal_r_squared <- valid_results$r_squared[optimal_idx]
  optimal_fit_type <- valid_results$fit_type_used[optimal_idx]

  if (verbose) {
    cat(strrep("-", 72), "\n")
    cat("\n")
    cat("RESULTS\n")
    cat("  Optimal threshold:", optimal_threshold, "cm/hr\n")
    cat("  R^2 at optimal:", round(optimal_r_squared, 4), "\n")
    cat("  Fit type:", optimal_fit_type, "\n")
    cat("  Points used:", valid_results$n_points[optimal_idx], "\n")
    cat("\n")
  }

  # Perform full calibration at optimal threshold
  optimal_calibration <- calibrate_method_to_primary(
    vh_corrected = vh_corrected,
    primary_method = primary_method,
    secondary_method = secondary_method,
    sensor_position = sensor_position,
    threshold_velocity = optimal_threshold,
    fit_type = optimal_fit_type,
    min_points = min_points,
    verbose = FALSE,
    velocity_col = velocity_col
  )

  # Create result object
  result <- list(
    optimal_threshold = optimal_threshold,
    optimal_r_squared = optimal_r_squared,
    optimal_calibration = optimal_calibration,
    threshold_results = results,
    primary_method = primary_method,
    secondary_method = secondary_method,
    sensor_position = sensor_position
  )

  if (verbose) {
    cat(strrep("=", 72), "\n")
    cat("\n")
  }

  class(result) <- c("threshold_optimization_result", "list")

  return(result)
}

#' Calibrate Secondary Method to Primary Method
#'
#' Fits relationship between primary and secondary methods in their overlap
#' region, creating a transformation function to align the secondary method
#' to the primary method scale.
#'
#' @param vh_corrected Corrected velocity data (after spacing correction).
#' @param primary_method Primary method name (default: "HRM").
#' @param secondary_method Secondary method name (e.g., "MHR").
#' @param sensor_position Sensor position ("outer" or "inner").
#' @param threshold_velocity Minimum velocity for calibration (cm/hr).
#'   This is the breakpoint where method switching occurs.
#' @param velocity_col Name of velocity column to use (default: "Vh_cm_hr").
#' @param window Calibration window, `list(lower, upper)` in Peclet numbers;
#'   `upper = NA` ends it at \code{threshold_velocity}. Needs a `peclet` column
#'   on the primary method's rows unless the window is the default,
#'   `list(lower = 0, upper = NA)`, which uses every reading from zero flow up
#'   to the threshold.
#' @param fit_type Type of fit: "linear", "quadratic", or "auto" (default: "auto").
#' @param min_points Minimum points required for calibration (default: 50).
#' @param verbose Logical indicating whether to print summary (default: FALSE).
#'
#' @return A list (class "method_calibration") with components \code{coefficients}
#'   (fit coefficients), \code{fit_type} ("linear" or "quadratic"), \code{r_squared}
#'   (R-squared of fit), \code{rmse} (root mean squared error), \code{n_points}
#'   (number of calibration points), \code{threshold} (velocity threshold used),
#'   \code{window} (the Peclet window), \code{window_cm_hr} (range of primary
#'   velocities fitted),
#'   \code{transformation_function} (function to transform secondary method values),
#'   \code{primary_method}, \code{secondary_method}, \code{sensor_position}, and
#'   \code{calibration_data} (data frame for plotting)
#'
#' @details
#' **Calibration Process:**
#'
#' 1. Merges primary and secondary method data by pulse_id
#' 2. Filters to the **calibration window**: pulses whose Peclet number is at
#'    least \code{window$lower} and at most \code{window$upper}, or whose
#'    primary velocity is at most \code{threshold_velocity} when the window
#'    ends at the threshold
#' 3. Fits regression: primary ~ secondary (or primary ~ secondary + secondary^2)
#' 4. Creates transformation function to convert secondary values to primary scale
#' 5. This transformation is then applied to ALL secondary data, especially above
#'    the threshold where the primary method becomes unreliable
#'
#' **Fit Type Selection:**
#'
#' If \code{fit_type = "auto"}:
#' \itemize{
#'   \item Tries both linear and quadratic fits
#'   \item Uses quadratic if R^2 improves by more than 0.02
#'   \item Otherwise uses simpler linear fit
#' }
#'
#' **Transformation:**
#'
#' The returned transformation function can be used to transform the entire
#' secondary method dataset to the primary scale using
#' `calibrate_methods()`.
#'
#' @examples
#' \dontrun{
#' # Calibrate MHR to HRM from Pe 0.3 up to a 10 cm/hr threshold
#' calibration <- calibrate_method_to_primary(
#'   vh_corrected = vh_corrected,
#'   primary_method = "HRM",
#'   secondary_method = "MHR",
#'   sensor_position = "outer",
#'   threshold_velocity = 10,
#'   window = list(lower = 0.3, upper = NA)
#' )
#'
#' print(calibration$r_squared)
#' print(calibration$coefficients)
#' print(calibration$window_cm_hr)
#' }
#'
#' @family method calibration functions
#' @keywords internal
#' @noRd
calibrate_method_to_primary <- function(vh_corrected,
                                         primary_method = "HRM",
                                         secondary_method,
                                         sensor_position = "outer",
                                         threshold_velocity,
                                         window = list(lower = 0, upper = NA_real_),
                                         fit_type = "auto",
                                         min_points = 50,
                                         verbose = FALSE,
                                         velocity_col = "Vh_cm_hr") {

  # Input validation
  if (!is.data.frame(vh_corrected)) {
    stop("vh_corrected must be a data frame")
  }

  required_cols <- c("pulse_id", "method", "sensor_position", velocity_col)
  missing_cols <- setdiff(required_cols, names(vh_corrected))
  if (length(missing_cols) > 0) {
    stop("vh_corrected missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  # Extract data for both methods
  primary_data <- vh_corrected[
    vh_corrected$method == primary_method &
    vh_corrected$sensor_position == sensor_position,
  ]

  secondary_data <- vh_corrected[
    vh_corrected$method == secondary_method &
    vh_corrected$sensor_position == sensor_position,
  ]

  if (nrow(primary_data) == 0 || nrow(secondary_data) == 0) {
    stop("No data found for one or both methods")
  }

  # Merge by pulse_id, keeping the primary method's Peclet number
  use_pe <- window$lower > 0 || !is.na(window$upper)
  if (use_pe && !"peclet" %in% names(primary_data)) {
    stop("A Peclet window needs a `peclet` column on the primary method's rows")
  }
  primary_cols <- c("pulse_id", velocity_col,
                    if ("peclet" %in% names(primary_data)) "peclet")
  calib_data <- merge(
    primary_data[, primary_cols],
    secondary_data[, c("pulse_id", velocity_col)],
    by = "pulse_id",
    suffixes = c("_primary", "_secondary")
  )

  # Rename columns to standard names so the rest of the script works
  primary_col <- paste0(velocity_col, "_primary")
  secondary_col <- paste0(velocity_col, "_secondary")
  names(calib_data)[names(calib_data) == primary_col] <- "Vh_cm_hr_primary"
  names(calib_data)[names(calib_data) == secondary_col] <- "Vh_cm_hr_secondary"
  
  # For downstream compatibility, we redefine primary_col and secondary_col
  primary_col <- "Vh_cm_hr_primary"
  secondary_col <- "Vh_cm_hr_secondary"

  # Filter to the calibration window: from the lower Peclet number up to the
  # upper Peclet number, or up to the threshold velocity when upper is NA.
  # A window from zero to the threshold keeps the legacy rule (primary
  # velocity from 0 to the threshold) and needs no Peclet numbers.
  primary_vh <- calib_data[[primary_col]]
  if (use_pe) {
    pe <- calib_data$peclet
    below_upper <- if (is.na(window$upper)) {
      primary_vh <= threshold_velocity
    } else {
      pe <= window$upper
    }
    in_window <- !is.na(pe) & pe >= window$lower & below_upper
  } else {
    in_window <- primary_vh >= 0 & primary_vh <= threshold_velocity
  }
  calib_data <- calib_data[which(in_window), , drop = FALSE]

  # Remove NAs after filtering to ensure lm() doesn't fail
  calib_data <- calib_data[
    !is.na(calib_data[[primary_col]]) &
    !is.na(calib_data[[secondary_col]]),
  ]

  window_text <- sprintf(
    "Pe %g to %s", window$lower,
    if (is.na(window$upper)) {
      sprintf("the threshold (%.1f cm/hr)", threshold_velocity)
    } else {
      format(window$upper)
    }
  )
  if (nrow(calib_data) < min_points) {
    stop(sprintf(
      paste0("too few readings in the calibration window (%d, need %d): %s. ",
             "Widen the window or lower min_points."),
      nrow(calib_data), min_points, window_text
    ))
  }
  window_cm_hr <- range(calib_data[[primary_col]])

  # Determine fit type
  if (fit_type == "auto") {
    # Try both, pick best R^2 (using dynamic column names)
    formula_linear <- as.formula(paste(primary_col, "~", secondary_col))
    formula_quad <- as.formula(paste(primary_col, "~", secondary_col, "+ I(", secondary_col, "^2)"))

    linear_fit <- lm(formula_linear, data = calib_data)
    quad_fit <- lm(formula_quad, data = calib_data)

    r2_linear <- summary(linear_fit)$r.squared
    r2_quad <- summary(quad_fit)$r.squared

    # Use quadratic if it improves R^2 by more than 0.02 AND is concave-up.
    # A concave-down quadratic (coef[3] < 0) has a vertex maximum: applying it to
    # secondary values beyond the training range would DECREASE the output, creating
    # an artificial ceiling in the calibrated velocity. Always fall back to linear.
    quad_concave_down <- coef(quad_fit)[3] < 0
    if (r2_quad - r2_linear > 0.02 && !quad_concave_down) {
      fit_type <- "quadratic"
      final_fit <- quad_fit
      r_squared <- r2_quad
    } else {
      fit_type <- "linear"
      final_fit <- linear_fit
      r_squared <- r2_linear
      if (verbose && r2_quad - r2_linear > 0.02 && quad_concave_down) {
        cat("  Note: quadratic fit rejected (concave-down) -- using linear to avoid extrapolation ceiling.\n")
      }
    }
  } else if (fit_type == "linear") {
    formula_linear <- as.formula(paste(primary_col, "~", secondary_col))
    final_fit <- lm(formula_linear, data = calib_data)
    r_squared <- summary(final_fit)$r.squared
  } else if (fit_type == "quadratic") {
    formula_quad <- as.formula(paste(primary_col, "~", secondary_col, "+ I(", secondary_col, "^2)"))
    final_fit <- lm(formula_quad, data = calib_data)
    r_squared <- summary(final_fit)$r.squared
  } else {
    stop("fit_type must be 'linear', 'quadratic', or 'auto'")
  }

  coeffs <- coef(final_fit)

  # Calculate RMSE
  predictions <- predict(final_fit, calib_data)
  rmse <- sqrt(mean((predictions - calib_data[[primary_col]])^2))

  # Create transformation function
  if (fit_type == "linear") {
    # y = a + b*x
    transform_fn <- function(x) {
      coeffs[1] + coeffs[2] * x
    }
  } else {
    # y = a + b*x + c*x^2
    transform_fn <- function(x) {
      coeffs[1] + coeffs[2] * x + coeffs[3] * x^2
    }
  }

  # Report
  if (verbose) {
    cat("\n", strrep("=", 70), "\n")
    cat("METHOD CALIBRATION:", toupper(secondary_method), "->", toupper(primary_method), "\n")
    cat(strrep("=", 70), "\n\n")
    cat("Sensor:", toupper(sensor_position), "\n")
    cat("Threshold:", threshold_velocity, "cm/hr\n")
    cat("Calibration window:", window_text, "\n")
    cat("Primary velocities fitted:", round(window_cm_hr[1], 2), "-",
        round(window_cm_hr[2], 2), "cm/hr\n")
    cat("Calibration points:", nrow(calib_data), "\n")
    cat("Fit type:", fit_type, "\n")
    cat("R^2:", round(r_squared, 4), "\n")
    cat("RMSE:", round(rmse, 3), "cm/hr\n\n")

    if (fit_type == "linear") {
      cat(sprintf("Transformation: %s = %.4f + %.4f * %s\n",
                  primary_method, coeffs[1], coeffs[2], secondary_method))
    } else {
      cat(sprintf("Transformation: %s = %.4f + %.4f * %s + %.6f * %s^2\n",
                  primary_method, coeffs[1], coeffs[2], secondary_method,
                  coeffs[3], secondary_method))
    }
    cat(strrep("=", 70), "\n\n")
  }

  # Create result
  result <- list(
    coefficients = coeffs,
    fit_type = fit_type,
    r_squared = r_squared,
    rmse = rmse,
    n_points = nrow(calib_data),
    threshold = threshold_velocity,
    window = window,
    window_cm_hr = window_cm_hr,
    transformation_function = transform_fn,
    transform_func = transform_fn,  # Alias for compatibility with apply_sdma_switching
    primary_method = primary_method,
    secondary_method = secondary_method,
    sensor_position = sensor_position,
    calibration_data = calib_data  # Store for plotting
  )

  class(result) <- c("method_calibration", "list")
  return(result)
}

#' Print Method for Method Calibration Results
#'
#' @param x A method_calibration object
#' @param ... Additional arguments (ignored)
#' @export
#' @keywords internal
print.method_calibration <- function(x, ...) {

  cat("\n")
  cat(strrep("=", 70), "\n")
  cat("METHOD CALIBRATION:", toupper(x$secondary_method), "->", toupper(x$primary_method), "\n")
  cat(strrep("=", 70), "\n")
  cat("\n")

  cat("Sensor:", toupper(x$sensor_position), "\n")
  cat("Threshold:", x$threshold, "cm/hr\n")
  cat("Points:", x$n_points, "\n")
  cat("Fit type:", x$fit_type, "\n")
  cat("R^2:", round(x$r_squared, 4), "\n")
  cat("RMSE:", round(x$rmse, 3), "cm/hr\n")
  cat("\n")

  cat("TRANSFORMATION EQUATION\n")
  cat(strrep("-", 70), "\n")
  if (x$fit_type == "linear") {
    cat(sprintf("  %s = %.4f + %.4f * %s\n",
                x$primary_method, x$coefficients[1], x$coefficients[2],
                x$secondary_method))
  } else {
    cat(sprintf("  %s = %.4f + %.4f * %s + %.6f * %s^2\n",
                x$primary_method, x$coefficients[1], x$coefficients[2],
                x$secondary_method, x$coefficients[3], x$secondary_method))
  }
  cat("\n")
  cat(strrep("=", 70), "\n")
  cat("\n")

  invisible(x)
}

#' Seed the Starting Value for a Segmented Breakpoint Search
#'
#' Internal helper. Derives a starting value for \code{segmented::segmented()}
#' by running the R^2 threshold sweep of
#' \code{\link{find_optimal_calibration_threshold}} over the observed range of
#' the primary method.
#'
#' The sweep grid is derived from the data rather than fixed, so the seed adapts
#' to species, tree, sensor position and units instead of assuming a particular
#' velocity ceiling. Any failure falls back to the median primary velocity,
#' which reproduces the previous behaviour.
#'
#' @param vh_corrected Data frame of corrected velocity data.
#' @param primary_method,secondary_method,sensor_position,velocity_col Passed
#'   through to \code{find_optimal_calibration_threshold()}.
#' @param primary_values Numeric vector of paired primary-method velocities,
#'   used to derive the sweep grid and the fallback.
#' @param min_points Minimum points required for a valid sweep step.
#' @param n_grid Number of sweep steps across the observed range (default: 40).
#'
#' @return A single numeric starting value in the units of \code{velocity_col}.
#'
#' @keywords internal
#' @noRd
seed_segmented_breakpoint <- function(vh_corrected,
                                      primary_method,
                                      secondary_method,
                                      sensor_position,
                                      velocity_col,
                                      primary_values,
                                      min_points = 50,
                                      n_grid = 40) {

  fallback <- stats::median(primary_values, na.rm = TRUE)

  finite_values <- primary_values[is.finite(primary_values)]
  if (length(finite_values) < min_points) {
    return(fallback)
  }

  # Upper bound of the sweep comes from the data itself. The 99th percentile
  # trims outliers without truncating the genuine high-flow tail where the
  # handover sits.
  search_max <- as.numeric(stats::quantile(finite_values, 0.99, na.rm = TRUE))

  if (!is.finite(search_max) || search_max <= 0) {
    return(fallback)
  }

  seed <- tryCatch({
    find_optimal_calibration_threshold(
      vh_corrected = vh_corrected,
      primary_method = primary_method,
      secondary_method = secondary_method,
      sensor_position = sensor_position,
      threshold_start = 0,
      threshold_max = search_max,
      threshold_step = search_max / n_grid,
      min_points = min_points,
      verbose = FALSE,
      velocity_col = velocity_col
    )$optimal_threshold
  }, error = function(e) NULL)

  if (is.null(seed) || length(seed) != 1L || !is.finite(seed)) {
    return(fallback)
  }

  seed
}

#' Compare Methods Using Segmented Regression
#'
#' Identifies the velocity breakpoint where two methods diverge using segmented
#' (piecewise) linear regression. This statistically determines where one method
#' (typically HRM) begins to plateau while the other (e.g., MHR) continues to
#' measure higher velocities - the classic "hockey stick" pattern.
#'
#' @param vh_corrected Data frame of corrected velocity data (after spacing
#'   correction). Must contain columns: pulse_id, method, sensor_position, Vh_cm_hr.
#' @param primary_method Primary method name (default: "HRM"). This is typically
#'   the method that plateaus at higher velocities.
#' @param secondary_method Secondary method name to compare (e.g., "MHR").
#' @param sensor_position Sensor position to analyse ("outer" or "inner").
#' @param initial_breakpoint Initial guess for breakpoint location (cm/hr).
#'   If NULL (default), the starting value is seeded automatically by an R^2
#'   threshold sweep over the observed primary-method range (see Details).
#'   Supply a value to override the automatic seed.
#' @param min_points Minimum number of points required for valid analysis (default: 50).
#' @param verbose Logical indicating whether to print progress (default: FALSE).
#' @param ok_only Logical. If TRUE (default), only rows where quality_flag == "OK" are used
#'   for regression fitting. Set to FALSE to include all non-NA rows.
#' @param velocity_col Name of velocity column to use (default: "Vh_cm_hr").
#'
#' @return A list with components \code{breakpoint} (estimated breakpoint
#'   velocity in cm/hr), \code{breakpoint_ci} (95\% confidence interval),
#'   \code{breakpoint_se} (standard error), \code{slope_before} (slope before
#'   breakpoint), \code{slope_after} (slope after breakpoint), \code{r_squared}
#'   (overall R^2 of segmented model), \code{davies_test} (p-value from Davies
#'   test), \code{n_points} (number of points), \code{segmented_model} (full
#'   model object), \code{merged_data} (paired measurements data frame),
#'   \code{plots} (list of diagnostic plots if \code{create_plots = TRUE}),
#'   \code{primary_method}, \code{secondary_method}, and \code{sensor_position}
#'
#' @details
#' **Scientific Background:**
#'
#' Segmented regression (piecewise linear regression) is the gold standard
#' approach for identifying method validity ranges in sap flow research. Unlike
#' testing arbitrary thresholds, this approach:
#'
#' \itemize{
#'   \item Statistically estimates THE breakpoint where methods diverge
#'   \item Provides confidence intervals for the breakpoint location
#'   \item Tests whether the breakpoint is statistically significant (Davies test)
#'   \item Quantifies how slopes change before and after the breakpoint
#' }
#'
#' **Interpretation:**
#'
#' The breakpoint represents the maximum velocity where both methods maintain
#' a linear relationship. Above this point, the primary method (typically HRM)
#' begins to underestimate compared to the secondary method. This identifies:
#'
#' \itemize{
#'   \item The valid measurement range for the primary method
#'   \item The velocity where method switching (sDMA) should occur
#'   \item The calibration region for aligning methods
#' }
#'
#' **Breakpoint Seeding:**
#'
#' \code{segmented::segmented()} refines the breakpoint by a local search around
#' its starting value, so a poor start converges to a local optimum rather than
#' the true divergence point. In a high-frequency record most pulses are
#' low-flow, so any start drawn from the centre of the velocity distribution
#' lands inside the low-flow cloud and settles there.
#'
#' When \code{initial_breakpoint} is NULL, the start is therefore seeded with the
#' optimal threshold from \code{\link{find_optimal_calibration_threshold}}, swept
#' across a grid derived from the observed primary-method range. The seed only
#' has to place the search in the correct basin; \code{segmented()} then refines
#' it, and the returned breakpoint is free to fall above or below the seed. If
#' the sweep cannot run, the median primary velocity is used as a fallback.
#'
#' **Advantages over R^2 Optimization:**
#'
#' \itemize{
#'   \item \strong{Statistical rigor}: Confidence intervals and significance testing
#'   \item \strong{Objective}: No arbitrary threshold selection
#'   \item \strong{Defensible}: Widely accepted in method comparison studies
#'   \item \strong{Precise}: Identifies the actual divergence point, not maximum correlation
#' }
#'
#' **Diagnostic Plots:**
#'
#' When \code{create_plots = TRUE}, generates:
#' \itemize{
#'   \item **Segmented regression plot**: Shows data, fitted segments, breakpoint,
#'         and confidence interval shading
#'   \item **Residuals plot**: Helps assess model assumptions
#' }
#'
#' @examples
#' \dontrun{
#' # Compare MHR to HRM using segmented regression
#' comparison <- compare_methods_segmented(
#'   vh_corrected = vh_corrected,
#'   primary_method = "HRM",
#'   secondary_method = "MHR",
#'   sensor_position = "outer"
#' )
#'
#' # View results
#' print(comparison$breakpoint)  # e.g., 12.3 cm/hr
#' print(comparison$breakpoint_ci)  # e.g., [10.8, 13.8]
#' print(comparison$davies_test)  # p-value for significance
#'
#' # View plot
#' print(comparison$plots$segmented_plot)
#' }
#'
#' @references
#' Burgess S.S.O., Adams M.A., Turner N.C., Beverly C.R., Ong C.K., Khan A.A.H.
#'   & Bleby T.M. (2001) An improved heat pulse method to measure low and
#'   reverse rates of sap flow in woody plants. *Tree Physiology* 21, 589-598.
#'   \doi{10.1093/treephys/21.9.589}
#'
#' Muggeo V.M.R. (2003) Estimating regression models with unknown break-points.
#'   *Statistics in Medicine* 22, 3055-3071. \doi{10.1002/sim.1545}
#'
#' @family method calibration functions
#' @keywords internal
#' @noRd
compare_methods_segmented <- function(vh_corrected,
                                      primary_method = "HRM",
                                      secondary_method,
                                      sensor_position = "outer",
                                      initial_breakpoint = NULL,
                                      min_points = 50,
                                      verbose = FALSE,
                                      ok_only = TRUE,
                                      velocity_col = "Vh_cm_hr") {

  # Check for segmented package
  if (!requireNamespace("segmented", quietly = TRUE)) {
    stop("Package 'segmented' is required for this function. Install with: install.packages('segmented')")
  }

  # Input validation
  if (!is.data.frame(vh_corrected)) {
    stop("vh_corrected must be a data frame")
  }

  required_cols <- c("pulse_id", "method", "sensor_position", velocity_col)
  missing_cols <- setdiff(required_cols, names(vh_corrected))
  if (length(missing_cols) > 0) {
    stop("vh_corrected missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  if (!primary_method %in% vh_corrected$method) {
    stop("primary_method '", primary_method, "' not found in data")
  }

  if (!secondary_method %in% vh_corrected$method) {
    stop("secondary_method '", secondary_method, "' not found in data")
  }

  if (verbose) {
    cat("\n")
    cat(strrep("=", 72), "\n")
    cat("SEGMENTED REGRESSION METHOD COMPARISON\n")
    cat(strrep("=", 72), "\n")
    cat("\n")
    cat("Primary method:", primary_method, "\n")
    cat("Secondary method:", secondary_method, "\n")
    cat("Sensor position:", toupper(sensor_position), "\n")
    cat("Approach: Piecewise linear regression (breakpoint detection)\n")
    cat("\n")
  }

  # Extract data for both methods
  vh_corrected <- as.data.frame(vh_corrected)

  primary_data <- vh_corrected[
    vh_corrected$method == primary_method &
    vh_corrected$sensor_position == sensor_position,
  ]

  secondary_data <- vh_corrected[
    vh_corrected$method == secondary_method &
    vh_corrected$sensor_position == sensor_position,
  ]

  if (ok_only && "quality_flag" %in% names(primary_data)) {
    primary_data <- primary_data[primary_data$quality_flag == "OK", ]
  }
  if (ok_only && "quality_flag" %in% names(secondary_data)) {
    secondary_data <- secondary_data[secondary_data$quality_flag == "OK", ]
  }

  if (verbose && ok_only && "quality_flag" %in% names(vh_corrected)) {
    cat(sprintf("  Filtered to OK-only: %d primary, %d secondary rows\n",
                nrow(primary_data), nrow(secondary_data)))
  }

  if (nrow(primary_data) == 0 || nrow(secondary_data) == 0) {
    stop("No data found for one or both methods at sensor position: ", sensor_position)
  }

  # Merge by pulse_id
  merged_data <- merge(
    primary_data[, c("pulse_id", velocity_col)],
    secondary_data[, c("pulse_id", velocity_col)],
    by = "pulse_id",
    suffixes = c("_primary", "_secondary")
  )

  # GUARANTEED POSITIONAL RENAME
  # Col 1: pulse_id, Col 2: primary, Col 3: secondary
  names(merged_data) <- c("pulse_id", "Vh_cm_hr_primary", "Vh_cm_hr_secondary")

  # Force columns to be plain numeric vectors (destroys any nested data.frames or tibble structures)
  merged_data$Vh_cm_hr_primary <- as.numeric(unlist(merged_data$Vh_cm_hr_primary))
  merged_data$Vh_cm_hr_secondary <- as.numeric(unlist(merged_data$Vh_cm_hr_secondary))

  # Lock internal names for code clarity
  primary_col <- "Vh_cm_hr_primary"
  secondary_col <- "Vh_cm_hr_secondary"

  # Remove NA values
  merged_data <- merged_data[
    !is.na(merged_data$Vh_cm_hr_primary) &
    !is.na(merged_data$Vh_cm_hr_secondary),
  ]

  if (nrow(merged_data) < min_points) {
    stop(sprintf(
      "Insufficient data for comparison (n=%d, need %d).",
      nrow(merged_data), min_points
    ))
  }
  # PERFORMANCE OPTIMIZATION: Downsample if dataset is very large
  # Segmented regression is computationally expensive with >50k points
  # Systematic sampling preserves the overall relationship while speeding up fitting
  max_points_for_segmented <- 50000
  if (nrow(merged_data) > max_points_for_segmented) {
    sample_idx <- seq(1, nrow(merged_data), length.out = max_points_for_segmented)
    merged_data_full <- merged_data  # Keep original for reference
    merged_data <- merged_data[sample_idx, ]

    if (verbose) {
      cat("Note: Downsampled from", nrow(merged_data_full), "to",
          nrow(merged_data), "points for faster segmented regression\n")
    }
  }

  if (verbose) {
    cat("Merged data points:", nrow(merged_data), "\n")
    cat("Primary velocity range:", round(min(merged_data[[primary_col]]), 2),
        "to", round(max(merged_data[[primary_col]]), 2), "cm/hr\n")
    cat("Secondary velocity range:", round(min(merged_data[[secondary_col]]), 2),
        "to", round(max(merged_data[[secondary_col]]), 2), "cm/hr\n")
    cat("\n")
  }

  # Fit initial linear model (secondary ~ primary)
  if (verbose) {
    cat("Fitting initial linear model...\n")
  }

  formula_linear <- as.formula(paste(secondary_col, "~", primary_col))
  lm_fit <- lm(formula_linear, data = merged_data)
  initial_r2 <- summary(lm_fit)$r.squared

  if (verbose) {
    cat("Initial linear R^2:", round(initial_r2, 4), "\n")
  }

  # Determine initial breakpoint guess
  #
  # segmented() performs a local search around the starting value, so the seed
  # decides which optimum it converges to. The former default -- the median
  # primary velocity -- sits inside the low-flow cloud that dominates a
  # high-frequency record, which parked the fit on a spurious local minimum well
  # below the true method-handover point. Seeding from the R^2 threshold sweep
  # places the start in the correct basin instead.
  seeded_breakpoint <- is.null(initial_breakpoint)

  if (seeded_breakpoint) {
    initial_breakpoint <- seed_segmented_breakpoint(
      vh_corrected = vh_corrected,
      primary_method = primary_method,
      secondary_method = secondary_method,
      sensor_position = sensor_position,
      velocity_col = velocity_col,
      primary_values = merged_data[[primary_col]],
      min_points = min_points
    )
  }

  if (verbose) {
    cat("Initial breakpoint guess:", round(initial_breakpoint, 2), "cm/hr",
        if (seeded_breakpoint) "(seeded from threshold sweep)" else "(user supplied)", "\n")
    cat("\n")
    cat("Fitting segmented regression model...\n")
  }

  # CRITICAL FIX: Create formula for segmented regression using dynamic column name
  seg_formula <- as.formula(paste("~", primary_col))

  # Fit segmented regression
  seg_fit <- tryCatch({
    segmented::segmented(
      lm_fit,
      seg.Z = seg_formula,
      psi = initial_breakpoint,
      control = segmented::seg.control(
        display = FALSE,
        it.max = 50,
        n.boot = 0
      )
    )
  }, error = function(e) {
    # If segmented fit fails, try different initial values
    if (verbose) {
      cat("Initial fit failed. Trying alternative starting values...\n")
    }

    # Try quartiles as alternative starting points
    quartiles <- quantile(merged_data[[primary_col]], probs = c(0.25, 0.5, 0.75))

    for (q in quartiles) {
      result <- tryCatch({
        segmented::segmented(
          lm_fit,
          seg.Z = seg_formula,
          psi = q,
          control = segmented::seg.control(
            display = FALSE,
            it.max = 50,
            n.boot = 0
          )
        )
      }, error = function(e2) NULL)

      if (!is.null(result)) {
        return(result)
      }
    }

    # If all attempts fail, return NULL
    return(NULL)
  })

  if (is.null(seg_fit)) {
    warning("Segmented regression failed to converge. This may indicate:\n",
            "  - No clear breakpoint exists (relationship is linear)\n",
            "  - Insufficient data range\n",
            "  - Too much noise in the relationship\n",
            "Returning linear model results with breakpoint = NA")

    result <- list(
      breakpoint = NA_real_,
      breakpoint_ci = c(NA_real_, NA_real_),
      breakpoint_se = NA_real_,
      slope_before = coef(lm_fit)[2],
      slope_after = coef(lm_fit)[2],
      r_squared = initial_r2,
      davies_test = NA_real_,
      n_points = nrow(merged_data),
      segmented_model = NULL,
      linear_model = lm_fit,
      merged_data = merged_data,
      primary_method = primary_method,
      secondary_method = secondary_method,
      sensor_position = sensor_position,
      converged = FALSE
    )

    class(result) <- c("segmented_comparison", "list")
    return(result)
  }

  if (verbose) {
    cat("Segmented regression converged successfully!\n")
    cat("\n")
  }

  # Extract breakpoint information
  breakpoint_summary <- summary(seg_fit)$psi
  breakpoint_est <- as.numeric(breakpoint_summary[, "Est."])
  breakpoint_se <- as.numeric(breakpoint_summary[, "St.Err"])

  # Calculate 95% confidence interval (+/-1.96 SE)
  breakpoint_ci <- c(
    breakpoint_est - 1.96 * breakpoint_se,
    breakpoint_est + 1.96 * breakpoint_se
  )

  # Extract slopes before and after breakpoint
  slopes <- segmented::slope(seg_fit)
  
  # Robustly find the slope element for the primary column
  slope_name <- names(slopes)[grepl(primary_col, names(slopes))][1]
  slope_before <- as.numeric(slopes[[slope_name]][1, 1])  # First segment slope
  slope_after <- as.numeric(slopes[[slope_name]][2, 1])   # Second segment slope

  # Calculate R^2 for segmented model
  # Use exact standardized names to avoid errors
  ss_res <- sum(residuals(seg_fit)^2, na.rm = TRUE)
  ss_tot <- sum((merged_data$Vh_cm_hr_secondary - mean(merged_data$Vh_cm_hr_secondary, na.rm = TRUE))^2, na.rm = TRUE)
  seg_r2 <- 1 - (ss_res / ss_tot)

  # Davies test for significant breakpoint
  davies_test <- tryCatch({
    davies_result <- segmented::davies.test(lm_fit, seg_formula)
    as.numeric(davies_result$p.value)
  }, error = function(e) {
    if (verbose) {
      cat("Warning: Davies test failed\n")
    }
    NA_real_
  })

  # Report results
  if (verbose) {
    cat(strrep("-", 72), "\n")
    cat("\n")
    cat("RESULTS\n")
    cat("  Breakpoint:", round(breakpoint_est, 2), "cm/hr\n")
    cat("  95% CI: [", round(breakpoint_ci[1], 2), ",", round(breakpoint_ci[2], 2), "] cm/hr\n")
    cat("  Standard error:", round(breakpoint_se, 2), "cm/hr\n")
    cat("\n")
    cat("  Slope before breakpoint:", round(slope_before, 4), "\n")
    cat("  Slope after breakpoint:", round(slope_after, 4), "\n")
    cat("  Slope change:", round(slope_after - slope_before, 4), "\n")
    cat("\n")
    cat("  Segmented R^2:", round(seg_r2, 4), "\n")
    cat("  Linear R^2 (for comparison):", round(initial_r2, 4), "\n")
    cat("  Improvement:", round(seg_r2 - initial_r2, 4), "\n")
    cat("\n")

    if (!is.na(davies_test)) {
      cat("  Davies test p-value:", format.pval(davies_test, digits = 4), "\n")
      if (davies_test < 0.05) {
        cat("  Breakpoint is STATISTICALLY SIGNIFICANT (p < 0.05)\n")
      } else {
        cat("  Breakpoint is NOT statistically significant (p >= 0.05)\n")
      }
      cat("\n")
    }

    cat("INTERPRETATION\n")
    cat("  Below", round(breakpoint_est, 1), "cm/hr: Both methods maintain linear relationship\n")
    cat("  Above", round(breakpoint_est, 1), "cm/hr: Methods begin to diverge\n")
    cat("  Recommended calibration range: 0 -", round(breakpoint_est, 1), "cm/hr\n")
    cat("\n")
  }

  # Create result object
  result <- list(
    breakpoint = breakpoint_est,
    breakpoint_ci = breakpoint_ci,
    breakpoint_se = breakpoint_se,
    slope_before = slope_before,
    slope_after = slope_after,
    r_squared = seg_r2,
    r_squared_linear = initial_r2,
    davies_test = davies_test,
    n_points = nrow(merged_data),
    segmented_model = seg_fit,
    linear_model = lm_fit,
    merged_data = merged_data,
    primary_method = primary_method,
    secondary_method = secondary_method,
    sensor_position = sensor_position,
    converged = TRUE
  )

  if (verbose) {
    cat(strrep("=", 72), "\n")
    cat("\n")
  }

  class(result) <- c("segmented_comparison", "list")
  return(result)
}

#' Print Method for Segmented Comparison Results
#'
#' @param x A segmented_comparison object
#' @param ... Additional arguments (ignored)
#' @export
#' @keywords internal
print.segmented_comparison <- function(x, ...) {

  cat("\n")
  cat(strrep("=", 72), "\n")
  cat("SEGMENTED REGRESSION METHOD COMPARISON\n")
  cat(strrep("=", 72), "\n")
  cat("\n")

  cat("Methods:", x$secondary_method, "vs", x$primary_method, "\n")
  cat("Sensor:", toupper(x$sensor_position), "\n")
  cat("Data points:", x$n_points, "\n")
  cat("\n")

  if (!x$converged) {
    cat("STATUS: Segmented regression did not converge\n")
    cat("No clear breakpoint detected - relationship appears linear\n")
    cat("\n")
    cat("Linear model R^2:", round(x$r_squared, 4), "\n")
    cat("\n")
  } else {
    cat("BREAKPOINT ANALYSIS\n")
    cat(strrep("-", 72), "\n")
    cat("  Estimated breakpoint:", round(x$breakpoint, 2), "cm/hr\n")
    cat("  95% Confidence interval: [", round(x$breakpoint_ci[1], 2), ",",
        round(x$breakpoint_ci[2], 2), "] cm/hr\n")
    cat("  Standard error:", round(x$breakpoint_se, 2), "cm/hr\n")
    cat("\n")

    cat("SLOPE ANALYSIS\n")
    cat(strrep("-", 72), "\n")
    cat("  Slope before breakpoint:", round(x$slope_before, 4), "\n")
    cat("  Slope after breakpoint:", round(x$slope_after, 4), "\n")
    cat("  Change in slope:", round(x$slope_after - x$slope_before, 4), "\n")
    cat("\n")

    cat("MODEL FIT\n")
    cat(strrep("-", 72), "\n")
    cat("  Segmented R^2:", round(x$r_squared, 4), "\n")
    cat("  Linear R^2 (comparison):", round(x$r_squared_linear, 4), "\n")
    cat("  Improvement:", round(x$r_squared - x$r_squared_linear, 4), "\n")
    cat("\n")

    if (!is.na(x$davies_test)) {
      cat("STATISTICAL SIGNIFICANCE\n")
      cat(strrep("-", 72), "\n")
      cat("  Davies test p-value:", format.pval(x$davies_test, digits = 4), "\n")
      if (x$davies_test < 0.05) {
        cat("  Result: Breakpoint is SIGNIFICANT (p < 0.05)\n")
      } else {
        cat("  Result: Breakpoint is NOT significant (p >= 0.05)\n")
      }
      cat("\n")
    }

    cat("INTERPRETATION\n")
    cat(strrep("-", 72), "\n")
    cat("  Valid range for", x$primary_method, ": 0 -",
        round(x$breakpoint, 1), "cm/hr\n")
    cat("  Recommended calibration range: 0 -", round(x$breakpoint, 1), "cm/hr\n")
    cat("  Above", round(x$breakpoint, 1), "cm/hr:", x$primary_method,
        "begins to underestimate\n")
    cat("\n")
  }

  if (!is.null(x$plots)) {
    cat("DIAGNOSTIC PLOTS AVAILABLE\n")
    cat(strrep("-", 72), "\n")
    cat("  - $plots$segmented_plot: Main regression with breakpoint\n")
    if (!is.null(x$plots$residuals_plot)) {
      cat("  - $plots$residuals_plot: Residuals diagnostic plot\n")
    }
    cat("\n")
  }

  cat(strrep("=", 72), "\n")
  cat("\n")

  invisible(x)
}
