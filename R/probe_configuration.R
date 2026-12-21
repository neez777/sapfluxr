# R/01c_probe_configuration.R
# Probe Properties Configuration System

# Hardcoded fallback defaults ----

#' Get Hardcoded Probe Configuration Defaults
#'
#' Returns hardcoded probe configuration data as a list matching YAML structure.
#' This serves as a fallback if YAML files cannot be found.
#'
#' @param config_name Name of configuration ("symmetrical" or "asymmetrical")
#' @return List with probe configuration data
#' @keywords internal
#' @noRd
get_hardcoded_probe_defaults <- function(config_name = "symmetrical") {

  if (config_name == "symmetrical") {
    # ICT SFM1x Standard Symmetric Configuration
    list(
      metadata = list(
        config_name = "ICT Complete Standard",
        description = "Complete ICT standard configuration",
        version = "1.0",
        default = TRUE
      ),
      probe = list(
        heater_position = 0,
        upstream_distance = 5,        # mm
        downstream_distance = 5,      # mm
        diameter = 1.27,              # mm
        length = 35,                  # mm
        needle_diameter = 1.27,       # mm
        inner_sensor = 7.5,           # mm from tip
        outer_sensor = 22.5,          # mm from tip
        manufacturer = "ICT",
        model = "SFM1",
        heat_pulse_duration = 2       # seconds
      ),
      methods = list(
        compatible = c("HRM", "MHR", "DMA", "Tmax_Coh", "Tmax_Klu", "HRMx"),
        recommended = c("HRM", "Tmax_Coh", "MHR", "DMA"),
        priority_order = c("HRM", "Tmax_Coh", "MHR", "DMA")
      )
    )

  } else if (config_name == "asymmetrical") {
    # CHPM-Optimised Asymmetric Configuration
    list(
      metadata = list(
        config_name = "CHPM Optimised Configuration",
        description = "Asymmetric probe configuration optimised for CHPM method",
        version = "1.0",
        default = FALSE
      ),
      probe = list(
        heater_position = 0,
        upstream_distance = 7.5,      # mm - greater spacing for CHPM
        downstream_distance = 2.5,    # mm - closer for faster response
        diameter = 1.27,
        length = 35,
        needle_diameter = 1.27,
        inner_sensor = 7.5,
        outer_sensor = 22.5,
        manufacturer = "ICT",
        model = "SFM1",
        heat_pulse_duration = 2
      ),
      methods = list(
        compatible = c("CHPM", "HRM", "MHR", "DMA"),
        recommended = c("CHPM", "HRM"),
        priority_order = c("CHPM", "HRM", "MHR", "DMA")
      )
    )

  } else {
    # Default to symmetrical if unknown
    get_hardcoded_probe_defaults("symmetrical")
  }
}

#' ProbeConfiguration R6 Class
#'
#' @description
#' R6 class for representing probe configurations with validation
#' and method compatibility checking.
#'
#' @field config_name Configuration name
#' @field config_type Type of configuration
#' @field heater_position Position of heater element (typically 0)
#' @field sensor_positions Named list of sensor positions relative to heater
#' @field probe_diameter Probe diameter in mm
#' @field heat_pulse_duration Heat pulse duration in seconds
#' @field thermal_diffusivity Thermal diffusivity (cm^2/s), NULL if estimated
#' @field compatible_methods List of compatible calculation methods
#' @field method_priorities Priority ranking of methods for this configuration
#' @field required_parameters List of required parameters for each method
#' @field yaml_source Path to source YAML file (if loaded from file)
#' @field yaml_data Raw YAML data (if loaded from file)
#' @field source_call The [load_probe_config()] call that made the object
#'   (preset name or file, and `custom_params`), or `NULL` when it was built
#'   in code. [write_script()] writes this call when the object still holds
#'   the values it gives.
#'
#' @export
ProbeConfiguration <- R6::R6Class(
  "ProbeConfiguration",
  public = list(
    config_name = NULL,
    config_type = NULL,
    heater_position = NULL,
    sensor_positions = NULL,
    probe_diameter = NULL,
    heat_pulse_duration = NULL,
    thermal_diffusivity = NULL,
    compatible_methods = NULL,
    method_priorities = NULL,
    required_parameters = NULL,
    yaml_source = NULL,
    yaml_data = NULL,
    source_call = NULL,

    #' @description
    #' Initialize a new ProbeConfiguration
    #'
    #' @param config_name Name of the configuration
    #' @param config_type Type of configuration
    #' @param heater_position Position of heater (typically 0)
    #' @param sensor_positions Named list of sensor positions
    #' @param probe_diameter Probe diameter in mm
    #' @param heat_pulse_duration Heat pulse duration in seconds
    #' @param thermal_diffusivity Thermal diffusivity (cm^2/s)
    #' @param compatible_methods Compatible calculation methods
    #' @param method_priorities Priority ranking of methods (optional)
    #' @param required_parameters Required parameters for each method (optional)
    #' @param yaml_source Path to source YAML file (optional)
    #' @param yaml_data Raw YAML data (optional)
    initialize = function(config_name, config_type, heater_position = 0,
                          sensor_positions, probe_diameter = 1.27,
                          heat_pulse_duration = 2, thermal_diffusivity = NULL,
                          compatible_methods, method_priorities = NULL,
                          required_parameters = list(), yaml_source = NULL,
                          yaml_data = NULL) {

      self$config_name <- config_name
      self$config_type <- config_type
      self$heater_position <- heater_position
      self$sensor_positions <- sensor_positions
      self$probe_diameter <- probe_diameter
      self$heat_pulse_duration <- heat_pulse_duration
      self$thermal_diffusivity <- thermal_diffusivity
      self$compatible_methods <- compatible_methods
      self$yaml_source <- yaml_source
      self$yaml_data <- yaml_data

      # Set default method priorities if not provided
      if (is.null(method_priorities) && !is.null(compatible_methods)) {
        self$method_priorities <- compatible_methods
      } else {
        self$method_priorities <- method_priorities
      }

      self$required_parameters <- required_parameters

      # Validate configuration on creation
      validation <- self$validate()
      if (!validation$valid) {
        stop("Invalid probe configuration: ", paste(validation$issues, collapse = "; "))
      }
    },

    #' @description
    #' Validate the probe configuration
    #'
    #' @return List with validation results
    validate = function() {
      issues <- character(0)
      warnings <- character(0)

      # Check required fields
      if (is.null(self$config_name) || nchar(self$config_name) == 0) {
        issues <- c(issues, "Configuration name is required")
      }

      if (is.null(self$sensor_positions) || length(self$sensor_positions) == 0) {
        issues <- c(issues, "Sensor positions are required")
      }

      # Check sensor positions
      if (!is.null(self$sensor_positions)) {
        # Basic requirement: at least one upstream and one downstream sensor
        has_upstream <- any(grepl("upstream", names(self$sensor_positions), ignore.case = TRUE))
        has_downstream <- any(grepl("downstream", names(self$sensor_positions), ignore.case = TRUE))

        if (!has_upstream) {
          issues <- c(issues, "Missing upstream sensor position")
        }
        if (!has_downstream) {
          issues <- c(issues, "Missing downstream sensor position")
        }

        # Check for reasonable distances
        positions <- unlist(self$sensor_positions)
        if (any(abs(positions) > 20)) {
          warnings <- c(warnings, "Some sensor positions are unusually far from heater (>20mm)")
        }
      }

      # Check compatible methods
      if (is.null(self$compatible_methods) || length(self$compatible_methods) == 0) {
        issues <- c(issues, "At least one compatible method is required")
      }

      # Check probe diameter
      if (!is.null(self$probe_diameter) && (self$probe_diameter < 0.5 || self$probe_diameter > 5)) {
        warnings <- c(warnings, "Unusual probe diameter - check specifications")
      }

      return(list(
        valid = length(issues) == 0,
        issues = issues,
        warnings = warnings
      ))
    },

    #' @description
    #' Check if a method is compatible with this configuration
    #'
    #' @param method_name Name of the calculation method
    #' @return Logical indicating compatibility
    is_method_compatible = function(method_name) {
      return(method_name %in% self$compatible_methods)
    },

    #' @description
    #' Get recommended methods in priority order
    #'
    #' @param n Maximum number of methods to return
    #' @return Character vector of method names
    get_recommended_methods = function(n = 3) {
      if (!is.null(self$method_priorities)) {
        return(head(self$method_priorities, n))
      } else {
        return(head(self$compatible_methods, n))
      }
    },

    #' @description
    #' Get required parameters for a specific method
    #'
    #' @param method_name Name of the calculation method
    #' @return List of required parameters
    get_method_parameters = function(method_name) {
      if (!is.null(self$required_parameters) && method_name %in% names(self$required_parameters)) {
        return(self$required_parameters[[method_name]])
      } else {
        return(list())
      }
    },

    #' @description
    #' Print configuration summary
    print = function() {
      cat("Probe Configuration:", self$config_name, "\n")
      cat("Type:", self$config_type, "\n")
      cat("Sensors:", paste(names(self$sensor_positions), "=",
                            unlist(self$sensor_positions), "mm", collapse = ", "), "\n")
      cat("Probe spacing:", self$probe_spacing, "cm\n")
      if (!is.null(self$heat_pulse_duration)) {
        cat("Heat pulse duration:", self$heat_pulse_duration, "seconds\n")
      }
      cat("Compatible methods:", paste(self$compatible_methods, collapse = ", "), "\n")
      if (!is.null(self$method_priorities)) {
        cat("Recommended priority:", paste(self$method_priorities, collapse = " > "), "\n")
      }
      if (!is.null(self$yaml_source)) {
        cat("Source:", basename(self$yaml_source), "\n")
      }
    }
  ),

  active = list(
    #' @field probe_spacing Probe spacing in cm (distance from heater to thermistor)
    probe_spacing = function() {
      if (is.null(self$sensor_positions) || length(self$sensor_positions) == 0) {
        return(NULL)
      }

      # For HRM, probe spacing is the distance from heater (position 0) to the thermistor
      # Prefer outer sensors for HRM calculations
      # NOTE: sensor_positions are already in cm, not mm

      # Find downstream outer sensor (most common for HRM)
      downstream_sensors <- grep("downstream", names(self$sensor_positions), ignore.case = TRUE, value = TRUE)
      downstream_outer <- grep("outer", downstream_sensors, ignore.case = TRUE, value = TRUE)

      if (length(downstream_outer) > 0) {
        # Use downstream outer sensor position (already in cm)
        # This is the distance from heater (0) to the sensor
        spacing_cm <- abs(self$sensor_positions[[downstream_outer[1]]])
        return(spacing_cm)
      } else if (length(downstream_sensors) > 0) {
        # Fall back to any downstream sensor
        spacing_cm <- abs(self$sensor_positions[[downstream_sensors[1]]])
        return(spacing_cm)
      } else {
        # Final fallback: use maximum distance from heater
        # sensor_positions are already in cm
        positions <- unlist(self$sensor_positions)
        spacing_cm <- max(abs(positions))
        return(spacing_cm)
      }
    }
  )
)

# Include helper functions from probe_validation.R that are needed
# [The rest of the helper functions would go here - validate_data_structure,
#  validate_sensor_alignment, validate_method_compatibility, etc.]

# ============================================================================
# YAML-Based Configuration Loading System
# ============================================================================
#' Load Probe Configuration from YAML
#'
#' Loads probe configuration from a YAML configuration file and returns a
#' ProbeConfiguration object. Can load built-in configurations by name or
#' custom YAML files by path.
#'
#' @param config_name Character string specifying configuration name
#'   ("symmetrical", "asymmetrical") or path to custom YAML file.
#'   If NULL, uses default ("symmetrical").
#' @param custom_params Named list of parameters to override from YAML.
#'   For example: \code{list(heat_pulse_duration = 3, upstream_distance = 6)}
#'
#' @return ProbeConfiguration R6 object with fields:
#'   \item{config_name}{Name of the configuration}
#'   \item{heat_pulse_duration}{Heat pulse duration in seconds}
#'   \item{sensor_positions}{Named list of sensor positions}
#'   \item{compatible_methods}{Vector of compatible HPV methods}
#'
#' @details
#' Built-in configurations include:
#' \describe{
#'   \item{symmetrical}{ICT SFM1x standard (5mm upstream, 5mm downstream)}
#'   \item{asymmetrical}{CHPM optimized (5mm upstream, 10mm downstream)}
#' }
#'
#' Custom parameters can override any probe specification from the YAML file.
#' The function automatically converts distances from mm to cm for calculations.
#'
#' @examples
#' # The default: symmetrical needles 0.5 cm from the heater
#' probe <- load_probe_config()
#' probe$heat_pulse_duration
#'
#' # Another bundled preset, by name
#' implexx <- load_probe_config("implexx_ix_sf30")
#'
#' # A preset with a setting changed
#' probe <- load_probe_config("symmetrical",
#'                            custom_params = list(heat_pulse_duration = 3))
#'
#' # Your own YAML file, here one of the bundled presets
#' path <- system.file("configurations", "probe_asymmetrical.yaml",
#'                     package = "sapfluxr")
#' probe <- load_probe_config(path)
#'
#' @seealso [list_presets()], [sapflow()]
#'
#' @family probe configuration functions
#' @export
load_probe_config <- function(config_name = NULL, custom_params = NULL) {
  if (is.null(config_name)) config_name <- "symmetrical"

  # Try to load from YAML file
  config_data <- NULL
  yaml_source <- NULL

  if (file.exists(config_name)) {
    # User provided a file path
    yaml_file <- config_name
    yaml_source <- yaml_file
    config_data <- tryCatch(yaml::read_yaml(yaml_file),
                           error = function(e) {
                             warning("Failed to parse YAML file: ", e$message,
                                    "\nFalling back to hardcoded defaults.")
                             NULL
                           })

  } else {
    # Try to find built-in YAML
    yaml_file <- system.file("configurations", paste0("probe_", config_name, ".yaml"), package = "sapfluxr")

    if (file.exists(yaml_file) && yaml_file != "") {
      yaml_source <- yaml_file
      config_data <- tryCatch(yaml::read_yaml(yaml_file),
                             error = function(e) {
                               warning("Failed to parse YAML file: ", e$message,
                                      "\nFalling back to hardcoded defaults.")
                               NULL
                             })
    }
  }

  # Fall back to hardcoded defaults if YAML not found or failed to parse
  if (is.null(config_data)) {
    # Only allow certain hardcoded names, otherwise error
    valid_hardcoded <- c("symmetrical", "asymmetrical")
    if (!config_name %in% valid_hardcoded) {
      stop(sprintf("Probe configuration '%s' not found. Available hardcoded defaults: %s",
                   config_name, paste(valid_hardcoded, collapse = ", ")))
    }

    message("Using hardcoded probe configuration defaults for '", config_name, "'")
    config_data <- get_hardcoded_probe_defaults(config_name)
    yaml_source <- "hardcoded_defaults"
  }

  probe <- config_data$probe
  x_upstream <- probe$upstream_distance / 10
  x_downstream <- probe$downstream_distance / 10

  sensor_positions <- list(upstream_inner = -x_upstream, downstream_inner = x_downstream,
                          upstream_outer = -x_upstream, downstream_outer = x_downstream)

  heat_pulse_duration <- if (!is.null(probe$heat_pulse_duration)) probe$heat_pulse_duration else 2

  if (!is.null(custom_params)) {
    if (!is.null(custom_params$heat_pulse_duration)) heat_pulse_duration <- custom_params$heat_pulse_duration
    if (!is.null(custom_params$upstream_distance)) {
      x_upstream <- custom_params$upstream_distance / 10
      sensor_positions$upstream_inner <- -x_upstream
      sensor_positions$upstream_outer <- -x_upstream
    }
    if (!is.null(custom_params$downstream_distance)) {
      x_downstream <- custom_params$downstream_distance / 10
      sensor_positions$downstream_inner <- x_downstream
      sensor_positions$downstream_outer <- x_downstream
    }
  }

  methods <- config_data$methods
  compatible_methods <- if (!is.null(methods$compatible)) methods$compatible else c("HRM", "MHR", "DMA")
  priority_order <- if (!is.null(methods$priority_order)) methods$priority_order else
                    if (!is.null(methods$recommended)) methods$recommended else compatible_methods

  probe_config <- ProbeConfiguration$new(
    config_name = config_data$metadata$config_name,
    config_type = ifelse(x_upstream == x_downstream, "symmetric", "asymmetric"),
    heater_position = probe$heater_position,
    sensor_positions = sensor_positions,
    probe_diameter = probe$diameter,
    heat_pulse_duration = heat_pulse_duration,
    thermal_diffusivity = NULL,
    compatible_methods = compatible_methods,
    method_priorities = priority_order,
    required_parameters = list(x = mean(c(x_upstream, x_downstream)), heat_pulse_duration = heat_pulse_duration),
    yaml_source = yaml_source,
    yaml_data = config_data
  )
  probe_config$source_call <- settings_load_call(
    "load_probe_config", "probe", config_name, custom_params = custom_params
  )
  probe_config
}

