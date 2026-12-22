# R/wood_properties.R
# Wood Properties Configuration System
# Manages wood thermal and physical properties for sap flow calculations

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
#' @field source_call The [load_wood_properties()] call that made the object
#'   (preset name or file, `overrides` and `tree_overrides`), or `NULL` when
#'   it was built in code. [write_script()] writes this call when the object
#'   still holds the values it gives.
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
    source_call = NULL,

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
#'   If NULL, uses default ("generic_sw"). A name that is neither a preset
#'   nor an existing file is an error, as is a file that cannot be read.
#' @param overrides Named list of settings to change, by the name each has in
#'   the YAML file, from any section of it. For example
#'   `list(density_dry_kg_m3 = 610, temperature = 18, final_diameter_mm = 2.9)`.
#'   `NULL` removes a setting. A name that isn't a wood setting is an error.
#'   Changing a wood measurement or constant recalculates the derived
#'   properties, replacing any the file holds.
#' @param tree_overrides Named list of tree measurements to change, applied
#'   after `overrides`. For example `list(dbh = 45.2, sapwood_thickness = 3.2)`.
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
#' # The same file with a wound width measured later
#' wood <- load_wood_properties(path, overrides = list(final_diameter_mm = 2.9))
#' wood$wound_correction$final_diameter_mm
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

  if (!is.character(config_name) || length(config_name) != 1 ||
      is.na(config_name)) {
    stop("`config_name` must be a preset name or the path of a YAML file.",
         call. = FALSE)
  }

  # A path to the user's own YAML file, otherwise a bundled preset. A name
  # that is neither stops here: falling back to generic wood would leave the
  # analysis without the user's densities and fail later, far from the cause.
  if (file.exists(config_name)) {
    yaml_file <- config_name
  } else {
    yaml_file <- system.file("configurations",
                             paste0("wood_", config_name, ".yaml"),
                             package = "sapfluxr")
    if (!nzchar(yaml_file)) {
      presets <- sub("^wood_(.*)\\.yaml$", "\\1",
                     list.files(system.file("configurations",
                                            package = "sapfluxr"),
                                pattern = "^wood_.*\\.yaml$"))
      stop(sprintf(paste0("Wood properties file '%s' not found (looked in ",
                          "'%s'). Give the path of a YAML file, or one of ",
                          "the presets: %s."),
                   config_name, getwd(), paste(presets, collapse = ", ")),
           call. = FALSE)
    }
  }
  yaml_source <- yaml_file

  config_data <- tryCatch(
    yaml::read_yaml(yaml_file),
    error = function(e) {
      stop(sprintf("Could not read wood properties file '%s': %s",
                   yaml_file, conditionMessage(e)), call. = FALSE)
    }
  )
  if (!is.list(config_data)) {
    stop(sprintf("Wood properties file '%s' holds no settings.", yaml_file),
         call. = FALSE)
  }

  if (!is.null(tree_overrides) && "bark_thickness" %in% names(tree_overrides) &&
      !all(c("bark_thickness_dbh", "bark_thickness_probe") %in% names(tree_overrides))) {
    stop(
      "Legacy 'bark_thickness' key in tree_overrides. Use 'bark_thickness_dbh' and ",
      "'bark_thickness_probe' instead."
    )
  }

  # The changes asked for, by the section of the file they belong to. Each is
  # applied once a section missing from the file has been given its defaults.
  known <- wood_file_settings()
  changes <- overrides_by_section(overrides, known, config_data, "overrides")
  tree_changes <- overrides_by_section(tree_overrides, known["tree_measurements"],
                                       config_data["tree_measurements"],
                                       "tree_overrides")
  with_changes <- function(values, section) {
    if (is.null(changes[[section]])) return(values)
    utils::modifyList(values, changes[[section]])
  }

  title <- with_changes(list(config_name = config_data$metadata$config_name),
                        "metadata")$config_name

  # Extract site location
  site_loc <- config_data$site_location
  if (is.null(site_loc)) {
    site_loc <- list(latitude = NULL, longitude = NULL, timezone = NULL)
  }
  site_loc <- with_changes(site_loc, "site_location")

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
  wood_meas <- with_changes(wood_meas, "wood_measurements")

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

  wood_const <- with_changes(wood_const, "wood_constants")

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
  wood_prop <- with_changes(wood_prop, "wood_property")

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
  tree_meas <- with_changes(tree_meas, "tree_measurements")
  if (length(tree_changes) > 0) {
    tree_meas <- utils::modifyList(tree_meas, tree_changes$tree_measurements)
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
  wound_corr <- with_changes(wound_corr, "wound_correction")

  # Extract quality thresholds
  quality <- config_data$quality_thresholds
  if (is.null(quality)) {
    quality <- list(
      max_velocity_cm_hr = 200,
      min_velocity_cm_hr = -50,
      temperature_range = c(-10, 60)
    )
  }
  quality <- with_changes(quality, "quality_thresholds")

  # Extract derived properties (if they exist in YAML). Values worked out from
  # measurements or constants that have since been changed no longer apply, so
  # they are calculated again below.
  deriv_props <- config_data$derived_properties
  if (any(c("wood_measurements", "wood_constants") %in% names(changes))) {
    deriv_props <- NULL
  }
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
    config_name = title,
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
  wood_config <- derive_wood(wood_config)
  wood_config$source_call <- settings_load_call(
    "load_wood_properties", "wood", config_name,
    overrides = overrides, tree_overrides = tree_overrides
  )
  wood_config
}

