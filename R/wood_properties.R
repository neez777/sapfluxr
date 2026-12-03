# R/01d_wood_configuration.R
# Wood Properties Configuration System
# Manages wood thermal and physical properties for sap flow calculations

# Hardcoded fallback defaults ----

#' Get Hardcoded Wood Properties Defaults
#'
#' Returns hardcoded wood properties data as a list matching YAML structure.
#' This serves as a fallback if YAML files cannot be found.
#'
#' @param config_name Name of configuration ("generic_sw", "eucalyptus", "pine")
#' @return List with wood properties data
#' @keywords internal
#' @noRd
get_hardcoded_wood_defaults <- function(config_name = "generic_sw") {

  if (config_name == "generic_sw") {
    # Generic Softwood Properties
    list(
      metadata = list(
        config_name = "Typical Softwood Properties",
        description = "Default wood properties for temperate softwood species",
        version = "1.0",
        default = TRUE
      ),
      wood_property = list(
        thermal_diffusivity = 0.0025,       # cm^2/s
        thermal_conductivity = NULL,        # W/(m.K) - will be estimated
        volumetric_heat_capacity = NULL,    # J/(m^3.K) - will be estimated
        dry_density = 400,                  # kg/m^3
        fresh_density = 350,                # kg/m^3
        moisture_content = 30,              # %
        species = "unknown",
        wood_type = "softwood",
        temperature = 20                    # degC
      ),
      tree_measurements = list(
        dbh = NULL,
        bark_thickness_dbh = NULL,
        bark_thickness_probe = NULL,
        sapwood_thickness = NULL,
        heartwood_radius = NULL
      ),
      quality_thresholds = list(
        max_velocity_cm_hr = 200,
        min_velocity_cm_hr = -50,
        temperature_range = c(-10, 60)
      )
    )

  } else if (config_name == "eucalyptus") {
    # Eucalyptus Properties
    list(
      metadata = list(
        config_name = "Eucalyptus Wood Properties",
        description = "Typical wood properties for Eucalyptus species",
        version = "1.0",
        default = FALSE
      ),
      wood_property = list(
        thermal_diffusivity = 0.00143,
        thermal_conductivity = 0.27,
        volumetric_heat_capacity = 1886000,
        dry_density = 550,
        fresh_density = 480,
        moisture_content = 25,
        species = "Eucalyptus spp.",
        wood_type = "hardwood",
        temperature = 25
      ),
      tree_measurements = list(
        dbh = NULL,
        bark_thickness_dbh = NULL,
        bark_thickness_probe = NULL,
        sapwood_thickness = NULL,
        heartwood_radius = NULL
      ),
      quality_thresholds = list(
        max_velocity_cm_hr = 150,
        min_velocity_cm_hr = -50,
        temperature_range = c(0, 50)
      )
    )

  } else if (config_name == "pine") {
    # Pine Properties
    list(
      metadata = list(
        config_name = "Pine Wood Properties",
        description = "Typical wood properties for Pine species",
        version = "1.0",
        default = FALSE
      ),
      wood_property = list(
        thermal_diffusivity = 0.00145,
        thermal_conductivity = 0.22,
        volumetric_heat_capacity = 963700,
        dry_density = 450,
        fresh_density = 380,
        moisture_content = 35,
        species = "Pinus spp.",
        wood_type = "softwood",
        temperature = 15
      ),
      tree_measurements = list(
        dbh = NULL,
        bark_thickness_dbh = NULL,
        bark_thickness_probe = NULL,
        sapwood_thickness = NULL,
        heartwood_radius = NULL
      ),
      quality_thresholds = list(
        max_velocity_cm_hr = 180,
        min_velocity_cm_hr = -50,
        temperature_range = c(-15, 45)
      )
    )

  } else {
    # Default to generic softwood if unknown
    get_hardcoded_wood_defaults("generic_sw")
  }
}

#' Wood Properties R6 Class
#'
#' R6 class to store and manage wood thermal and physical properties.
#' This includes measurements, constants, derived properties, wound correction,
#' tree measurements, and quality thresholds.
#'
#' @field config_name Name of the configuration
#' @field site_location List with latitude, longitude, and timezone for the site
#' @field wood_measurements List of user-provided measurements (Method 1 or Method 2)
#' @field wood_constants List of physical constants (thermal/sap/cell wall properties)
#' @field wood_property List of basic wood identifiers (species, type, temperature)
#' @field tree_measurements List of tree-specific measurements (dbh, sapwood_thickness, etc.)
#' @field wound_correction List of wound configuration (drill bit, temporal tracking)
#' @field quality_thresholds List of quality control thresholds
#' @field derived_properties List of calculated properties (populated by calculate_wood_properties())
#' @field yaml_source Path to source YAML file (if loaded from file)
#' @field yaml_data Raw YAML data (if loaded from file)
#'
#' @export
WoodProperties <- R6::R6Class(
  "WoodProperties",

  public = list(
    config_name = NULL,
    site_location = NULL,
    wood_measurements = NULL,
    wood_constants = NULL,
    wood_property = NULL,
    tree_measurements = NULL,
    wound_correction = NULL,
    quality_thresholds = NULL,
    derived_properties = NULL,
    yaml_source = NULL,
    yaml_data = NULL,

    #' @description
    #' Initialize a new WoodProperties object
    #' @param config_name Name of the configuration
    #' @param site_location List with latitude, longitude, timezone for predawn/SILO calculations
    #' @param wood_measurements List of measurements (Method 1 or Method 2)
    #' @param wood_constants List of physical constants
    #' @param wood_property List of basic wood properties
    #' @param tree_measurements List of tree measurements
    #' @param wound_correction List of wound configuration
    #' @param quality_thresholds List of quality thresholds
    #' @param derived_properties List of derived properties
    #' @param yaml_source Path to source YAML file
    #' @param yaml_data Raw YAML data
    initialize = function(config_name = "Custom Wood Properties",
                         site_location = NULL,
                         wood_measurements = NULL,
                         wood_constants = NULL,
                         wood_property = NULL,
                         tree_measurements = NULL,
                         wound_correction = NULL,
                         quality_thresholds = NULL,
                         derived_properties = NULL,
                         yaml_source = NULL,
                         yaml_data = NULL) {

      self$config_name <- config_name

      if (is.null(site_location)) {
        self$site_location <- list(latitude = NULL, longitude = NULL, timezone = NULL)
      } else {
        self$site_location <- site_location
      }

      # Initialize wood measurements if not provided
      if (is.null(wood_measurements)) {
        self$wood_measurements <- list(
          fresh_weight_g = NULL,
          dry_weight_g = NULL,
          fresh_volume_cm3 = NULL,
          density_dry_kg_m3 = NULL
        )
      } else {
        self$wood_measurements <- wood_measurements
      }

      # Initialize wood constants if not provided
      if (is.null(wood_constants)) {
        self$wood_constants <- list(
          thermal_diffusivity_default_cm2_s = 0.0025,
          rho_sap_kg_m3 = 1000,
          c_sap_J_kg_K = 4186,
          K_sap_W_m_K = 0.5984,
          rho_cell_wall_kg_m3 = 1530,
          c_dry_wood_J_kg_K = 1200
        )
      } else {
        self$wood_constants <- wood_constants
      }

      # Initialize wood property if not provided
      if (is.null(wood_property)) {
        self$wood_property <- list(
          species = "unknown",
          wood_type = "softwood",
          temperature = 20,
          comments = NULL
        )
      } else {
        self$wood_property <- wood_property
      }

      # Initialize tree measurements if not provided
      if (is.null(tree_measurements)) {
        self$tree_measurements <- list(
          dbh = NULL,
          bark_thickness_dbh = NULL,
          bark_thickness_probe = NULL,
          sapwood_thickness = NULL,
          heartwood_radius = NULL
        )
      } else {
        if ("bark_thickness" %in% names(tree_measurements) &&
            !all(c("bark_thickness_dbh", "bark_thickness_probe") %in% names(tree_measurements))) {
          stop(
            "Legacy 'bark_thickness' field detected. Migrate to two separate fields:\n",
            "  bark_thickness_dbh   -- full bark at DBH measurement site (cm)\n",
            "  bark_thickness_probe -- remaining bark at probe site after shaving (cm)\n",
            "See knowledge_docs/function_reasoning/bark_thickness_split.md for details."
          )
        }
        self$tree_measurements <- tree_measurements
      }

      # Initialize wound correction if not provided
      if (is.null(wound_correction)) {
        self$wound_correction <- list(
          drill_bit_diameter_mm = 2.0,
          wound_addition_mm = 0.3,
          initial_date = NULL,
          final_date = NULL,
          final_diameter_mm = NULL
        )
      } else {
        self$wound_correction <- wound_correction
      }

      # Initialize quality thresholds if not provided
      if (is.null(quality_thresholds)) {
        self$quality_thresholds <- list(
          max_velocity_cm_hr = 200,
          min_velocity_cm_hr = -50,
          temperature_range = c(-10, 60)
        )
      } else {
        self$quality_thresholds <- quality_thresholds
      }

      # Initialize derived properties (will be populated by calculate_wood_properties())
      if (is.null(derived_properties)) {
        self$derived_properties <- list(
          mc_kg_kg = NULL,
          rho_dw_kg_m3 = NULL,
          rho_fw_kg_m3 = NULL,
          basic_density_kg_m3 = NULL,
          mc_FSP_kg_kg = NULL,
          specific_gravity = NULL,
          Fv_FSP = NULL,
          Kdw_FSP_W_m_K = NULL,
          Kfw_W_m_K = NULL,
          cfw_J_kg_K = NULL,
          thermal_diffusivity_actual_cm2_s = NULL,
          thermal_diffusivity_correction_factor = NULL,
          sap_flux_conversion_factor = NULL,
          sapwood_area_cm2 = NULL
        )
      } else {
        self$derived_properties <- derived_properties
      }

      self$yaml_source <- yaml_source
      self$yaml_data <- yaml_data

      # Validate
      self$validate()
    },

    #' @description
    #' Validate wood properties
    validate = function() {
      # Check thermal diffusivity default
      if (!is.null(self$wood_constants$thermal_diffusivity_default_cm2_s)) {
        k_default <- self$wood_constants$thermal_diffusivity_default_cm2_s

        if (!is.numeric(k_default)) {
          stop("thermal_diffusivity_default_cm2_s must be numeric")
        }

        if (k_default <= 0 || k_default > 0.01) {
          warning("thermal_diffusivity_default_cm2_s is outside typical range (0.001-0.005 cm^2/s): ", k_default)
        }
      }

      # Check wood type
      if (!is.null(self$wood_property$wood_type)) {
        if (!self$wood_property$wood_type %in% c("softwood", "hardwood", "unknown")) {
          warning("wood_type should be 'softwood', 'hardwood', or 'unknown'. Got: ",
                  self$wood_property$wood_type)
        }
      }

      # Check wound correction dates if provided
      if (!is.null(self$wound_correction$initial_date) && !is.null(self$wound_correction$final_date)) {
        initial <- as.POSIXct(self$wound_correction$initial_date)
        final <- as.POSIXct(self$wound_correction$final_date)

        if (final <= initial) {
          warning("wound_correction final_date should be after initial_date")
        }
      }

      return(TRUE)
    },

    #' @description
    #' Print wood properties summary
    print = function() {
      cat("\n")
      cat(strrep("=", 70), "\n")
      cat("WOOD PROPERTIES CONFIGURATION\n")
      cat(strrep("=", 70), "\n\n")

      cat("Name:", self$config_name, "\n")
      if (!is.null(self$wood_property$species)) {
        cat("Species:", self$wood_property$species, "\n")
      }
      if (!is.null(self$wood_property$wood_type)) {
        cat("Type:", self$wood_property$wood_type, "\n")
      }
      cat("\n")

      # Wood Measurements
      cat(strrep("-", 70), "\n")
      cat("MEASUREMENTS (User Inputs)\n")
      cat(strrep("-", 70), "\n")
      meas <- self$wood_measurements
      has_method1 <- !is.null(meas$fresh_weight_g) || !is.null(meas$dry_weight_g) || !is.null(meas$fresh_volume_cm3)
      has_method2 <- !is.null(meas$density_dry_kg_m3)

      if (has_method1) {
        cat("Method 1 (Weight/Volume):\n")
        if (!is.null(meas$fresh_weight_g)) cat("  Fresh weight:", meas$fresh_weight_g, "g\n")
        if (!is.null(meas$dry_weight_g)) cat("  Dry weight:", meas$dry_weight_g, "g\n")
        if (!is.null(meas$fresh_volume_cm3)) cat("  Fresh volume:", meas$fresh_volume_cm3, "cm^3\n")
      }
      if (has_method2) {
        cat("Method 2 (Direct Density):\n")
        cat("  Dry density:", meas$density_dry_kg_m3, "kg/m^3\n")
      }
      if (!has_method1 && !has_method2) {
        cat("  (No measurements provided - using defaults)\n")
      }
      cat("\n")

      # Wood Constants
      cat(strrep("-", 70), "\n")
      cat("CONSTANTS (Thermal & Physical Properties)\n")
      cat(strrep("-", 70), "\n")
      const <- self$wood_constants
      if (!is.null(const$thermal_diffusivity_default_cm2_s)) {
        cat("  Default thermal diffusivity:", const$thermal_diffusivity_default_cm2_s, "cm^2/s\n")
      }
      if (!is.null(const$rho_sap_kg_m3)) {
        cat("  Sap density:", const$rho_sap_kg_m3, "kg/m^3\n")
      }
      if (!is.null(const$rho_cell_wall_kg_m3)) {
        cat("  Cell wall density:", const$rho_cell_wall_kg_m3, "kg/m^3\n")
      }
      cat("\n")

      # Wound Correction
      cat(strrep("-", 70), "\n")
      cat("WOUND CORRECTION\n")
      cat(strrep("-", 70), "\n")
      wound <- self$wound_correction
      if (!is.null(wound$drill_bit_diameter_mm)) {
        cat("  Drill bit diameter:", wound$drill_bit_diameter_mm, "mm\n")
      }
      if (!is.null(wound$wound_addition_mm)) {
        cat("  Wound addition:", wound$wound_addition_mm, "mm per side\n")
        initial_wound <- wound$drill_bit_diameter_mm + 2 * wound$wound_addition_mm
        cat("  - Initial wound diameter:", initial_wound, "mm\n")
      }
      if (!is.null(wound$initial_date)) {
        cat("  Installation date:", as.character(wound$initial_date), "\n")
      }
      if (!is.null(wound$final_date) && !is.null(wound$final_diameter_mm)) {
        cat("  Final measurement date:", as.character(wound$final_date), "\n")
        cat("  Final wound diameter:", wound$final_diameter_mm, "mm\n")
      }
      cat("\n")

      # Derived Properties (if calculated)
      cat(strrep("-", 70), "\n")
      cat("DERIVED PROPERTIES (Calculated)\n")
      cat(strrep("-", 70), "\n")
      deriv <- self$derived_properties
      has_derived <- any(!sapply(deriv, is.null))

      if (has_derived) {
        if (!is.null(deriv$mc_kg_kg)) {
          cat("  Moisture content:", sprintf("%.3f kg/kg (%.1f%%)", deriv$mc_kg_kg, deriv$mc_kg_kg * 100), "\n")
        }
        if (!is.null(deriv$rho_dw_kg_m3)) {
          cat("  Dry wood density:", deriv$rho_dw_kg_m3, "kg/m^3\n")
        }
        if (!is.null(deriv$basic_density_kg_m3)) {
          cat("  Basic density:", deriv$basic_density_kg_m3, "kg/m^3\n")
        }
        if (!is.null(deriv$specific_gravity)) {
          cat("  Specific gravity:", sprintf("%.3f", deriv$specific_gravity), "\n")
        }
        if (!is.null(deriv$thermal_diffusivity_actual_cm2_s)) {
          cat("  Actual thermal diffusivity:", sprintf("%.6f cm^2/s", deriv$thermal_diffusivity_actual_cm2_s), "\n")
        }
        if (!is.null(deriv$thermal_diffusivity_correction_factor)) {
          cat("  Diffusivity correction factor (Y):", sprintf("%.4f", deriv$thermal_diffusivity_correction_factor), "\n")
        }
        if (!is.null(deriv$sap_flux_conversion_factor)) {
          cat("  Sap flux conversion factor (Z):", sprintf("%.4f", deriv$sap_flux_conversion_factor), "\n")
        }
      } else {
        cat("  (None: the wood measurements are needed to calculate them)\n")
      }
      cat("\n")

      # Tree Measurements
      cat(strrep("-", 70), "\n")
      cat("TREE MEASUREMENTS\n")
      cat(strrep("-", 70), "\n")
      tree <- self$tree_measurements
      has_tree <- FALSE
      if (!is.null(tree$dbh)) {
        cat("  DBH:", tree$dbh, "cm\n")
        has_tree <- TRUE
      }
      if (!is.null(tree$sapwood_thickness)) {
        cat("  Sapwood depth:", tree$sapwood_thickness, "cm\n")
        has_tree <- TRUE
      }
      if (!is.null(deriv$sapwood_area_cm2)) {
        cat("  Sapwood area (calculated):", sprintf("%.1f cm^2", deriv$sapwood_area_cm2), "\n")
      }
      if (!has_tree) {
        cat("  (None specified)\n")
      }
      cat("\n")

      # Quality Thresholds
      cat(strrep("-", 70), "\n")
      cat("QUALITY THRESHOLDS\n")
      cat(strrep("-", 70), "\n")
      thresh <- self$quality_thresholds
      if (!is.null(thresh$max_velocity_cm_hr)) {
        cat("  Max velocity:", thresh$max_velocity_cm_hr, "cm/hr\n")
      }
      if (!is.null(thresh$min_velocity_cm_hr)) {
        cat("  Min velocity:", thresh$min_velocity_cm_hr, "cm/hr\n")
      }
      if (!is.null(thresh$temperature_range)) {
        cat("  Temperature range:", paste(thresh$temperature_range, collapse = " to "), "degC\n")
      }
      cat("\n")

      if (!is.null(self$yaml_source)) {
        cat(strrep("=", 70), "\n")
        cat("Source:", basename(self$yaml_source), "\n")
        cat(strrep("=", 70), "\n")
      }
      cat("\n")

      invisible(self)
    },

    #' @description
    #' Check whether the site is located within Australia's bounding box.
    #' @return Logical scalar; FALSE if site_location is not set.
    is_australia = function() {
      lat <- self$site_location$latitude
      lon <- self$site_location$longitude
      if (is.null(lat) || is.null(lon)) return(FALSE)
      lat >= -44 && lat <= -10 && lon >= 113 && lon <= 154
    },

    #' @description
    #' Calculate astronomical dawn times for a vector of dates.
    #'
    #' Requires the \pkg{suncalc} package (listed in Suggests).
    #' \code{site_location$latitude} and \code{site_location$longitude} must be set.
    #' @param dates A vector of \code{Date} objects.
    #' @return A POSIXct vector of dawn times in \code{site_location$timezone} (defaults to UTC).
    get_dawn_times = function(dates) {
      if (!requireNamespace("suncalc", quietly = TRUE)) {
        stop("Package 'suncalc' is required. Install with: install.packages('suncalc')")
      }
      lat <- self$site_location$latitude
      lon <- self$site_location$longitude
      if (is.null(lat) || is.null(lon)) {
        stop("site_location$latitude and site_location$longitude must be set.")
      }
      tz <- if (!is.null(self$site_location$timezone)) self$site_location$timezone else "UTC"
      suncalc::getSunlightTimes(
        date = as.Date(dates),
        lat  = lat,
        lon  = lon,
        keep = "dawn",
        tz   = tz
      )$dawn
    }
  ),

  active = list(
    #' @field thermal_diffusivity Thermal diffusivity in cm^2/s (actual if available, otherwise default)
    thermal_diffusivity = function() {
      # Return actual calculated value if available
      if (!is.null(self$derived_properties$thermal_diffusivity_actual_cm2_s)) {
        return(self$derived_properties$thermal_diffusivity_actual_cm2_s)
      }

      # Otherwise return default value
      if (!is.null(self$wood_constants$thermal_diffusivity_default_cm2_s)) {
        return(self$wood_constants$thermal_diffusivity_default_cm2_s)
      }

      # Fallback to standard default if nothing is set
      return(0.0025)
    }
  )
)

#' Load Wood Properties from YAML Configuration
#'
#' Loads wood properties from a YAML configuration file and returns a
#' WoodProperties object. Can load built-in configurations by name or
#' custom YAML files by path.
#'
#' @param config_name Character string specifying configuration name
#'   ("generic_sw", "eucalyptus", "pine") or path to custom YAML file.
#'   If NULL, uses default ("generic_sw").
#' @param overrides Named list of wood property parameters to override from YAML.
#'   For example: list(thermal_diffusivity = 0.003, moisture_content = 35)
#' @param tree_overrides Named list of tree measurement parameters to override.
#'   For example: list(dbh = 45.2, sapwood_thickness = 3.2)
#'
#' @return WoodProperties R6 object. When the wood measurements allow it (core
#'   weights and volume, or dry and fresh densities), `derived_properties` holds
#'   the moisture content, densities, measured thermal diffusivity and the Y and
#'   Z factors.
#'
#' @examples
#' # The default generic softwood
#' wood <- load_wood_properties()
#'
#' # A bundled preset with a constant and a tree measurement changed
#' wood <- load_wood_properties("eucalyptus",
#'   overrides = list(thermal_diffusivity_default_cm2_s = 0.0015),
#'   tree_overrides = list(dbh = 45.2))
#' wood$tree_measurements$dbh
#'
#' # Your own YAML file, here the bundled example tree
#' path <- system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
#' wood <- load_wood_properties(path)
#'
#' @family wood property functions
#' @export
load_wood_properties <- function(config_name = NULL,
                                  overrides = NULL,
                                  tree_overrides = NULL) {

  # Use default if not specified
  if (is.null(config_name)) {
    config_name <- "generic_sw"
  }

  # Try to load from YAML file
  config_data <- NULL
  yaml_source <- NULL

  if (file.exists(config_name)) {
    # User provided full path to custom YAML
    yaml_file <- config_name
    yaml_source <- yaml_file
    config_data <- tryCatch(
      yaml::read_yaml(yaml_file),
      error = function(e) {
        warning("Failed to parse YAML file: ", e$message,
               "\nFalling back to hardcoded defaults.")
        NULL
      }
    )

  } else {
    # Look in package configurations
    yaml_file <- system.file(
      "configurations",
      paste0("wood_", config_name, ".yaml"),
      package = "sapfluxr"
    )

    if (file.exists(yaml_file) && yaml_file != "") {
      yaml_source <- yaml_file
      config_data <- tryCatch(
        yaml::read_yaml(yaml_file),
        error = function(e) {
          warning("Failed to parse YAML file: ", e$message,
                 "\nFalling back to hardcoded defaults.")
          NULL
        }
      )
    }
  }

  # Fall back to hardcoded defaults if YAML not found or failed to parse
  if (is.null(config_data)) {
    message("Using hardcoded wood properties defaults for '", config_name, "'")
    config_data <- get_hardcoded_wood_defaults(config_name)
    yaml_source <- "hardcoded_defaults"
  }

  # Extract site location
  site_loc <- config_data$site_location
  if (is.null(site_loc)) {
    site_loc <- list(latitude = NULL, longitude = NULL, timezone = NULL)
  }

  # Extract wood measurements
  wood_meas <- config_data$wood_measurements
  if (is.null(wood_meas)) {
    wood_meas <- list(
      fresh_weight_g = NULL,
      dry_weight_g = NULL,
      fresh_volume_cm3 = NULL,
      density_dry_kg_m3 = NULL
    )
  }

  # Extract wood constants
  wood_const <- config_data$wood_constants
  if (is.null(wood_const)) {
    wood_const <- list(
      thermal_diffusivity_default_cm2_s = 0.0025,
      rho_sap_kg_m3 = 1000,
      c_sap_J_kg_K = 4186,
      K_sap_W_m_K = 0.5984,
      rho_cell_wall_kg_m3 = 1530,
      c_dry_wood_J_kg_K = 1200
    )
  }

  # Apply overrides to wood constants (if provided)
  if (!is.null(overrides)) {
    wood_const <- utils::modifyList(wood_const, overrides)
  }

  # Extract wood property section
  wood_prop <- config_data$wood_property
  if (is.null(wood_prop)) {
    wood_prop <- list(
      species = "unknown",
      wood_type = "softwood",
      temperature = 20,
      comments = NULL
    )
  }

  # Extract tree measurements
  tree_meas <- config_data$tree_measurements
  if (is.null(tree_meas)) {
    tree_meas <- list(
      dbh = NULL,
      bark_thickness_dbh = NULL,
      bark_thickness_probe = NULL,
      sapwood_thickness = NULL,
      heartwood_radius = NULL
    )
  }

  # Hard-break: reject legacy single bark_thickness field
  if ("bark_thickness" %in% names(tree_meas) &&
      !all(c("bark_thickness_dbh", "bark_thickness_probe") %in% names(tree_meas))) {
    stop(
      "Legacy 'bark_thickness' field found in YAML. Migrate to two fields:\n",
      "  bark_thickness_dbh:   <cm>  # full bark at DBH measurement site\n",
      "  bark_thickness_probe: <cm>  # remaining bark at probe site after shaving\n",
      "See knowledge_docs/function_reasoning/bark_thickness_split.md."
    )
  }
  if (!is.null(tree_overrides) && "bark_thickness" %in% names(tree_overrides) &&
      !all(c("bark_thickness_dbh", "bark_thickness_probe") %in% names(tree_overrides))) {
    stop(
      "Legacy 'bark_thickness' key in tree_overrides. Use 'bark_thickness_dbh' and ",
      "'bark_thickness_probe' instead."
    )
  }

  # Apply tree measurement overrides
  if (!is.null(tree_overrides)) {
    tree_meas <- utils::modifyList(tree_meas, tree_overrides)
  }
  # The sapwood area is calculated from the other measurements (derive_wood()),
  # so a value in an older YAML file is ignored.
  tree_meas$sapwood_area <- NULL

  # Extract wound correction
  wound_corr <- config_data$wound_correction
  if (is.null(wound_corr)) {
    wound_corr <- list(
      drill_bit_diameter_mm = 2.0,
      wound_addition_mm = 0.3,
      initial_date = NULL,
      final_date = NULL,
      final_diameter_mm = NULL
    )
  }

  # Extract quality thresholds
  quality <- config_data$quality_thresholds
  if (is.null(quality)) {
    quality <- list(
      max_velocity_cm_hr = 200,
      min_velocity_cm_hr = -50,
      temperature_range = c(-10, 60)
    )
  }

  # Extract derived properties (if they exist in YAML)
  deriv_props <- config_data$derived_properties
  if (is.null(deriv_props)) {
    deriv_props <- list(
      mc_kg_kg = NULL,
      rho_dw_kg_m3 = NULL,
      rho_fw_kg_m3 = NULL,
      basic_density_kg_m3 = NULL,
      mc_FSP_kg_kg = NULL,
      specific_gravity = NULL,
      Fv_FSP = NULL,
      Kdw_FSP_W_m_K = NULL,
      Kfw_W_m_K = NULL,
      cfw_J_kg_K = NULL,
      thermal_diffusivity_actual_cm2_s = NULL,
      thermal_diffusivity_correction_factor = NULL,
      sap_flux_conversion_factor = NULL,
      sapwood_area_cm2 = NULL
    )
  }

  # Create WoodProperties object
  wood_config <- WoodProperties$new(
    config_name = config_data$metadata$config_name,
    site_location = site_loc,
    wood_measurements = wood_meas,
    wood_constants = wood_const,
    wood_property = wood_prop,
    tree_measurements = tree_meas,
    wound_correction = wound_corr,
    quality_thresholds = quality,
    derived_properties = deriv_props,
    yaml_source = yaml_source,
    yaml_data = config_data
  )

  # Calculate moisture content, densities, the measured thermal diffusivity and
  # the Y and Z factors when the wood measurements allow it.
  derive_wood(wood_config)
}

