#' Enhanced Segmented Regression with Non-Linear Detection
#'
#' Wrapper for compare_methods_segmented() that automatically detects and handles
#' non-linear patterns in the second segment (after the breakpoint).
#'
#' @param vh_corrected Data frame of corrected velocity data
#' @param primary_method Primary method name (default: "HRM")
#' @param secondary_method Secondary method name to compare
#' @param sensor_position Sensor position ("outer" or "inner")
#' @param try_quadratic If TRUE, attempts quadratic fit for second segment
#'   when U-shaped residuals are detected (default: TRUE)
#' @param velocity_col Character. Name of velocity column to use (default: "Vh_cm_hr").
#' @param verbose Print the residual diagnosis and model comparison.
#' @param ... Additional arguments passed to compare_methods_segmented()
#'
#' @return Enhanced segmented comparison result with additional diagnostics
#'
#' @details
#' This function extends \code{compare_methods_segmented()} by:
#' \itemize{
#'   \item Automatically detecting non-linear residual patterns (U-shape)
#'   \item Optionally fitting a piecewise linear-quadratic model
#'   \item Providing enhanced diagnostic warnings and recommendations
#' }
#'
#' **When to Use:**
#' \itemize{
#'   \item When residuals show systematic patterns after the breakpoint
#'   \item When the relationship appears to curve at higher velocities
#'   \item When simple segmented regression R^2 is lower than expected
#' }
#'
#' @family method calibration functions
#' @keywords internal
#' @noRd
compare_methods_enhanced <- function(vh_corrected,
                                     primary_method = "HRM",
                                     secondary_method,
                                     sensor_position = "outer",
                                     try_quadratic = TRUE,
                                     velocity_col = "Vh_cm_hr",
                                     verbose = FALSE,
                                     ...) {
  say <- function(...) if (verbose) cat(...)

  # First fit standard segmented regression
  result <- compare_methods_segmented(
    vh_corrected = vh_corrected,
    primary_method = primary_method,
    secondary_method = secondary_method,
    sensor_position = sensor_position,
    velocity_col = velocity_col,
    verbose = verbose,
    ...
  )

  if (!result$converged) {
    return(result)
  }

  # Diagnose residual patterns
  diagnostics <- diagnose_residual_pattern(result)
  result$residual_diagnostics <- diagnostics

  # If U-shaped pattern detected and quadratic requested, try enhanced model
  if (try_quadratic && diagnostics$pattern_detected) {

    say("\n")
    say(strrep("=", 72), "\n")
    say("NON-LINEAR PATTERN DETECTED IN RESIDUALS\n")
    say(strrep("=", 72), "\n")
    say("\n")
    say("Pattern type:", diagnostics$pattern_type, "\n")
    say("Significance: p =", format.pval(diagnostics$quad_pvalue, digits = 3), "\n")
    say("\n")
    say("Attempting piecewise linear-quadratic model...\n")
    say("\n")

    # Fit piecewise linear-quadratic model
    quad_result <- tryCatch({
      fit_piecewise_linear_quadratic(
        merged_data = result$merged_data,
        breakpoint = result$breakpoint,
        primary_method = primary_method,
        secondary_method = secondary_method
      )
    }, error = function(e) {
      say("Quadratic model failed:", conditionMessage(e), "\n")
      NULL
    })

    if (!is.null(quad_result)) {
      # Compare models
      r2_improvement <- quad_result$r_squared - result$r_squared

      say("QUADRATIC MODEL RESULTS\n")
      say(strrep("-", 72), "\n")
      say("  Quadratic R^2:", round(quad_result$r_squared, 4), "\n")
      say("  Linear R^2:", round(result$r_squared, 4), "\n")
      say("  Improvement:", round(r2_improvement, 4), "\n")
      say("\n")

      # Use quadratic model if it improves R^2 substantially
      if (r2_improvement > 0.01) {
        say("Quadratic model provides better fit (deltaR^2 > 0.01)\n")
        say("Recommendation: Use quadratic model for this comparison\n")
        say("\n")

        result$quadratic_model <- quad_result
        result$recommended_model <- "quadratic"

      } else {
        say("Quadratic model does not substantially improve fit\n")
        say("Recommendation: Linear segmented model is adequate\n")
        say("\n")
        result$recommended_model <- "linear"
      }
    }
  }

  class(result) <- c("segmented_comparison_enhanced", "segmented_comparison", "list")
  return(result)
}


#' Diagnose Residual Patterns
#'
#' Detects systematic patterns in residuals after breakpoint, particularly
#' U-shaped or inverted-U patterns indicating non-linearity.
#'
#' @param result Segmented comparison result object
#'
#' @return List with pattern detection results
#'
#' @keywords internal
#' @noRd
diagnose_residual_pattern <- function(result) {

  merged_data <- result$merged_data
  residuals_all <- residuals(result$segmented_model)

  # Focus on residuals after breakpoint
  after_bp <- merged_data$Vh_cm_hr_primary > result$breakpoint

  if (sum(after_bp) < 20) {
    return(list(
      pattern_detected = FALSE,
      pattern_type = "insufficient_data",
      quad_pvalue = NA,
      quad_coef = NA
    ))
  }

  residuals_after <- residuals_all[after_bp]
  x_after <- merged_data$Vh_cm_hr_primary[after_bp]

  # Fit quadratic to residuals
  quad_fit <- tryCatch({
    lm(residuals_after ~ x_after + I(x_after^2))
  }, error = function(e) NULL)

  if (is.null(quad_fit)) {
    return(list(
      pattern_detected = FALSE,
      pattern_type = "fit_failed",
      quad_pvalue = NA,
      quad_coef = NA
    ))
  }

  quad_coef <- coef(quad_fit)[3]
  quad_pvalue <- summary(quad_fit)$coefficients[3, 4]

  # Determine pattern type
  pattern_detected <- !is.na(quad_pvalue) && quad_pvalue < 0.05

  if (pattern_detected) {
    if (quad_coef > 0) {
      pattern_type <- "U-shaped (underestimate at extremes)"
    } else {
      pattern_type <- "Inverted-U (overestimate at extremes)"
    }
  } else {
    pattern_type <- "No significant pattern"
  }

  return(list(
    pattern_detected = pattern_detected,
    pattern_type = pattern_type,
    quad_pvalue = quad_pvalue,
    quad_coef = quad_coef,
    quad_fit = quad_fit
  ))
}


#' Fit Piecewise Linear-Quadratic Model
#'
#' Fits a model where the first segment is linear and the second segment
#' is quadratic. This is useful when the relationship curves after the breakpoint.
#'
#' @param merged_data Data frame with Vh_cm_hr_primary and Vh_cm_hr_secondary
#' @param breakpoint Breakpoint location (cm/hr)
#' @param primary_method Primary method name
#' @param secondary_method Secondary method name
#'
#' @return List with model results
#'
#' @keywords internal
#' @noRd
fit_piecewise_linear_quadratic <- function(merged_data, breakpoint,
                                           primary_method, secondary_method) {

  # We need to map SECONDARY -> PRIMARY (for calibration)
  # But the breakpoint is typically defined in terms of PRIMARY method failure.
  # We first need to find the equivalent SECONDARY breakpoint.
  
  # For the purpose of piecewise fitting, we'll use the Secondary method as the independent variable.
  # We need to create a mask based on the secondary values.
  # Because methods correlate below the breakpoint, we can estimate secondary_bp.
  
  # Use linear model to find equivalent breakpoint in secondary scale
  lm_temp <- lm(Vh_cm_hr_secondary ~ Vh_cm_hr_primary, data = merged_data[merged_data$Vh_cm_hr_primary <= breakpoint, ])
  secondary_bp <- predict(lm_temp, newdata = data.frame(Vh_cm_hr_primary = breakpoint))

  # Create indicator for segment based on SECONDARY method
  merged_data$segment <- ifelse(merged_data$Vh_cm_hr_secondary <= secondary_bp, 1, 2)

  # Create piecewise variables for mapping SECONDARY -> PRIMARY
  merged_data$x1 <- ifelse(merged_data$segment == 1, merged_data$Vh_cm_hr_secondary, 0)
  merged_data$x2 <- ifelse(merged_data$segment == 2, merged_data$Vh_cm_hr_secondary - secondary_bp, 0)
  merged_data$x2_sq <- merged_data$x2^2

  # Fit model: Primary = b0 + b1*x1 + b2*x2 + b3*x2^2
  model <- lm(Vh_cm_hr_primary ~ x1 + x2 + x2_sq, data = merged_data)

  # Calculate R^2
  r_squared <- summary(model)$r.squared

  # Extract coefficients
  coefs <- coef(model)

  # Get fitted values
  fitted_values <- fitted(model)
  residuals_values <- residuals(model)

  return(list(
    model = model,
    r_squared = r_squared,
    breakpoint = secondary_bp,
    primary_breakpoint = breakpoint,
    coefficients = coefs,
    fitted = fitted_values,
    residuals = residuals_values,
    merged_data = merged_data,
    primary_method = primary_method,
    secondary_method = secondary_method
  ))
}

