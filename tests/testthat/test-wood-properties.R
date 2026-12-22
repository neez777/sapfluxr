# Tests for Wood Property Configuration System

# =============================================================================
# Configuration Loading Tests
# =============================================================================

test_that("load_wood_properties() loads default configuration", {
  wood <- load_wood_properties()

  # Should return WoodProperties object
  expect_s3_class(wood, "WoodProperties")
  expect_s3_class(wood, "R6")

  # Should load generic_sw by default
  expect_match(wood$config_name, "Softwood", ignore.case = TRUE)
  expect_equal(wood$wood_property$wood_type, "softwood")
  expect_equal(wood$wood_constants$thermal_diffusivity_default_cm2_s, 0.0025)
})

test_that("load_wood_properties() loads specific configurations", {
  # Load eucalyptus
  euc_wood <- load_wood_properties("eucalyptus")
  expect_s3_class(euc_wood, "WoodProperties")
  expect_match(euc_wood$config_name, "Eucalyptus", ignore.case = TRUE)
  expect_equal(euc_wood$wood_property$species, "Eucalyptus spp.")
  expect_equal(euc_wood$wood_property$wood_type, "hardwood")
  expect_equal(euc_wood$wood_constants$thermal_diffusivity_default_cm2_s, 0.00143)

  # Load pine
  pine_wood <- load_wood_properties("pine")
  expect_s3_class(pine_wood, "WoodProperties")
  expect_match(pine_wood$config_name, "Pine", ignore.case = TRUE)
  expect_equal(pine_wood$wood_property$species, "Pinus spp.")
  expect_equal(pine_wood$wood_property$wood_type, "softwood")
  expect_equal(pine_wood$wood_constants$thermal_diffusivity_default_cm2_s, 0.00145)
})

test_that("load_wood_properties() respects overrides for wood constants", {
  # Override thermal_diffusivity
  wood <- load_wood_properties("eucalyptus",
                               overrides = list(thermal_diffusivity_default_cm2_s = 0.003))

  expect_equal(wood$wood_constants$thermal_diffusivity_default_cm2_s, 0.003)
  # Other properties should remain unchanged
  expect_equal(wood$wood_property$species, "Eucalyptus spp.")
  expect_equal(wood$wood_property$wood_type, "hardwood")

  # Override multiple constants
  wood2 <- load_wood_properties("generic_sw",
                                overrides = list(
                                  thermal_diffusivity_default_cm2_s = 0.0028,
                                  rho_sap_kg_m3 = 1010,
                                  c_sap_J_kg_K = 4200
                                ))

  expect_equal(wood2$wood_constants$thermal_diffusivity_default_cm2_s, 0.0028)
  expect_equal(wood2$wood_constants$rho_sap_kg_m3, 1010)
  expect_equal(wood2$wood_constants$c_sap_J_kg_K, 4200)
})

test_that("load_wood_properties() respects tree_overrides", {
  # Override tree measurements
  wood <- load_wood_properties("eucalyptus",
                               tree_overrides = list(
                                 dbh = 45.2,
                                 sapwood_thickness = 3.5
                               ))

  expect_equal(wood$tree_measurements$dbh, 45.2)
  expect_equal(wood$tree_measurements$sapwood_thickness, 3.5)
  # Unspecified measurements should still be NULL
  expect_null(wood$tree_measurements$bark_thickness_dbh)
  expect_null(wood$tree_measurements$bark_thickness_probe)
})

test_that("load_wood_properties() handles both overrides and tree_overrides", {
  wood <- load_wood_properties("pine",
                               overrides = list(thermal_diffusivity_default_cm2_s = 0.003),
                               tree_overrides = list(dbh = 50, bark_thickness_dbh = 1,
                                                     sapwood_thickness = 3))

  expect_equal(wood$wood_constants$thermal_diffusivity_default_cm2_s, 0.003)
  expect_equal(wood$tree_measurements$dbh, 50)
  expect_equal(wood$derived_properties$sapwood_area_cm2, pi * (24^2 - 21^2))
})

test_that("the sapwood area is calculated from the tree measurements", {
  path <- system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
  wood <- load_wood_properties(path)
  # DBH 47.3 cm, bark 1.1 cm, sapwood 2 cm: pi * (22.55^2 - 20.55^2)
  expect_equal(wood$derived_properties$sapwood_area_cm2, 270.8, tolerance = 1e-4)

  probe <- load_probe_config("symmetrical")
  areas <- calc_sapwood_areas(dbh = 47.3, bark_thickness_dbh = 1.1,
                              bark_thickness_probe = 0.5, sapwood_thickness = 2,
                              probe_config = probe)
  expect_equal(wood$derived_properties$sapwood_area_cm2, areas$total_sapwood_area_cm2)

  # A sapwood area typed into an older YAML file is ignored.
  wood2 <- load_wood_properties("eucalyptus",
                                tree_overrides = list(dbh = 50, bark_thickness_dbh = 1,
                                                      sapwood_thickness = 3,
                                                      sapwood_area = 999))
  expect_null(wood2$tree_measurements$sapwood_area)
  expect_equal(wood2$derived_properties$sapwood_area_cm2, pi * (24^2 - 21^2))

  # Sapwood reaching the pith: the whole stem inside the bark.
  expect_equal(tree_sapwood_area(list(dbh = 10, bark_thickness_dbh = 1,
                                      sapwood_thickness = 6)), pi * 16)
  expect_null(tree_sapwood_area(list(dbh = 50, sapwood_thickness = 3)))
})

test_that("WoodProperties object has new structure with required sections", {
  wood <- load_wood_properties("eucalyptus")

  # Check new structure exists
  expect_type(wood$wood_measurements, "list")
  expect_type(wood$wood_constants, "list")
  expect_type(wood$wood_property, "list")
  expect_type(wood$tree_measurements, "list")
  expect_type(wood$wound_correction, "list")
  expect_type(wood$quality_thresholds, "list")
  expect_type(wood$derived_properties, "list")

  # Check wood_constants has required fields
  expect_true("thermal_diffusivity_default_cm2_s" %in% names(wood$wood_constants))
  expect_true("rho_sap_kg_m3" %in% names(wood$wood_constants))
  expect_true("c_sap_J_kg_K" %in% names(wood$wood_constants))
  expect_true("K_sap_W_m_K" %in% names(wood$wood_constants))
  expect_true("rho_cell_wall_kg_m3" %in% names(wood$wood_constants))
  expect_true("c_dry_wood_J_kg_K" %in% names(wood$wood_constants))

  # Check wood_measurements has required fields
  expect_true("fresh_weight_g" %in% names(wood$wood_measurements))
  expect_true("dry_weight_g" %in% names(wood$wood_measurements))
  expect_true("fresh_volume_cm3" %in% names(wood$wood_measurements))
  expect_true("density_dry_kg_m3" %in% names(wood$wood_measurements))

  # Check wound_correction has required fields
  expect_true("drill_bit_diameter_mm" %in% names(wood$wound_correction))
  expect_true("wound_addition_mm" %in% names(wood$wound_correction))

  # Check tree measurements structure
  expect_true("dbh" %in% names(wood$tree_measurements))
  expect_true("sapwood_thickness" %in% names(wood$tree_measurements))

  # Check quality thresholds structure
  expect_true("max_velocity_cm_hr" %in% names(wood$quality_thresholds))
  expect_true("min_velocity_cm_hr" %in% names(wood$quality_thresholds))
  expect_true("temperature_range" %in% names(wood$quality_thresholds))
})

test_that("Quality thresholds are species-specific", {
  # Generic softwood
  generic <- load_wood_properties("generic_sw")
  expect_equal(generic$quality_thresholds$max_velocity_cm_hr, 200)

  # Eucalyptus (lower max velocity)
  euc <- load_wood_properties("eucalyptus")
  expect_equal(euc$quality_thresholds$max_velocity_cm_hr, 150)

  # Pine
  pine <- load_wood_properties("pine")
  expect_equal(pine$quality_thresholds$max_velocity_cm_hr, 180)

  # Temperature ranges should differ
  expect_equal(generic$quality_thresholds$temperature_range, c(-10, 60))
  expect_equal(euc$quality_thresholds$temperature_range, c(0, 50))
  expect_equal(pine$quality_thresholds$temperature_range, c(-15, 45))
})

test_that("load_wood_properties() stops on an unknown name or a missing file", {
  expect_error(load_wood_properties("nonexistent_wood_type"),
               "'nonexistent_wood_type' not found.*eucalyptus")
  expect_error(load_wood_properties("path/to/nonexistent/file.yaml"),
               "not found \\(looked in")
  expect_error(load_wood_properties(c("pine", "eucalyptus")),
               "must be a preset name")
})

test_that("load_wood_properties() stops on a file it cannot read", {
  bad <- withr::local_tempfile(fileext = ".yaml")
  writeLines(c("wood_property:", "  dry_density: [1, 2"), bad)
  expect_error(load_wood_properties(bad), "Could not read wood properties file")

  empty <- withr::local_tempfile(fileext = ".yaml")
  writeLines(character(0), empty)
  expect_error(load_wood_properties(empty), "holds no settings")
})

test_that("WoodProperties print method works with new structure", {
  wood <- load_wood_properties("eucalyptus")

  # Should not error when printing
  expect_output(print(wood), "WOOD PROPERTIES CONFIGURATION")
  expect_output(print(wood), "Eucalyptus")
  expect_output(print(wood), "CONSTANTS")
  expect_output(print(wood), "Default thermal diffusivity")
})

test_that("YAML source is stored", {
  wood <- load_wood_properties("eucalyptus")

  # Should have yaml_source field
  expect_false(is.null(wood$yaml_source))
  expect_match(wood$yaml_source, "wood_eucalyptus\\.yaml$")

  # Should have yaml_data field
  expect_type(wood$yaml_data, "list")
  expect_true("metadata" %in% names(wood$yaml_data))
  expect_true("wood_property" %in% names(wood$yaml_data))
})

test_that("Tree measurements can be NULL (optional)", {
  wood <- load_wood_properties("generic_sw")

  # Tree measurements should exist as list but values should be NULL
  expect_type(wood$tree_measurements, "list")
  expect_null(wood$tree_measurements$dbh)
  expect_null(wood$tree_measurements$sapwood_thickness)
  expect_null(wood$derived_properties$sapwood_area_cm2)
})

test_that("Quality thresholds have sensible defaults", {
  wood <- load_wood_properties("generic_sw")

  # Should have default quality thresholds
  expect_equal(wood$quality_thresholds$max_velocity_cm_hr, 200)
  expect_equal(wood$quality_thresholds$min_velocity_cm_hr, -50)
  expect_equal(wood$quality_thresholds$temperature_range, c(-10, 60))
})

test_that("Wound correction section exists with defaults", {
  wood <- load_wood_properties("generic_sw")

  # Should have wound_correction section
  expect_type(wood$wound_correction, "list")
  expect_equal(wood$wound_correction$drill_bit_diameter_mm, 2.0)
  expect_equal(wood$wound_correction$wound_addition_mm, 0.3)
  expect_null(wood$wound_correction$initial_date)
  expect_null(wood$wound_correction$final_date)
  expect_null(wood$wound_correction$final_diameter_mm)
})

# =============================================================================
# Wood Properties Calculation Tests (Method 1: Weight & Volume)
# =============================================================================

test_that("calculate_wood_properties() works with Method 1 (weight/volume)", {
  # Create wood properties with measurements (from implementation docs test data)
  wood <- load_wood_properties("generic_sw")

  # Set measurements (example from implementation documents)
  wood$wood_measurements$fresh_weight_g <- 0.5493
  wood$wood_measurements$dry_weight_g <- 0.2641
  wood$wood_measurements$fresh_volume_cm3 <- 0.4506

  # Calculate derived properties
  wood <- calculate_wood_properties(wood)

  # Check that derived properties were calculated
  expect_false(is.null(wood$derived_properties))
  expect_type(wood$derived_properties, "list")

  # Check moisture content (expected ~1.0799 kg/kg)
  expect_equal(wood$derived_properties$mc_kg_kg, (0.5493 - 0.2641) / 0.2641, tolerance = 0.0001)
  expect_equal(wood$derived_properties$mc_kg_kg, 1.0799, tolerance = 0.001)

  # Check dry wood density
  wd_kg <- 0.2641 / 1000
  vf_m3 <- 0.4506 / (100^3)
  expected_rho_dw <- wd_kg / vf_m3
  expect_equal(wood$derived_properties$rho_dw_kg_m3, expected_rho_dw, tolerance = 0.1)

  # Check fresh wood density
  wf_kg <- 0.5493 / 1000
  expected_rho_fw <- wf_kg / vf_m3
  expect_equal(wood$derived_properties$rho_fw_kg_m3, expected_rho_fw, tolerance = 0.1)

  # Check specific gravity
  expect_false(is.null(wood$derived_properties$specific_gravity))
  expect_gt(wood$derived_properties$specific_gravity, 0)
  expect_lt(wood$derived_properties$specific_gravity, 1)

  # Check conversion factors
  expect_false(is.null(wood$derived_properties$thermal_diffusivity_correction_factor))
  expect_false(is.null(wood$derived_properties$sap_flux_conversion_factor))

  # Check Z factor (expected ~0.801)
  expect_equal(wood$derived_properties$sap_flux_conversion_factor, 0.801, tolerance = 0.01)

  # Check that all key derived properties are non-NA
  expect_false(is.na(wood$derived_properties$mc_kg_kg))
  expect_false(is.na(wood$derived_properties$rho_dw_kg_m3))
  expect_false(is.na(wood$derived_properties$rho_fw_kg_m3))
  expect_false(is.na(wood$derived_properties$specific_gravity))
  expect_false(is.na(wood$derived_properties$mc_FSP_kg_kg))
  expect_false(is.na(wood$derived_properties$Fv_FSP))
})

test_that("calculate_wood_properties() calculates all derived properties correctly", {
  wood <- load_wood_properties("generic_sw")
  wood$wood_measurements$fresh_weight_g <- 0.5493
  wood$wood_measurements$dry_weight_g <- 0.2641
  wood$wood_measurements$fresh_volume_cm3 <- 0.4506

  wood <- calculate_wood_properties(wood)

  # Check all expected derived properties exist
  expected_properties <- c(
    "wf_kg", "wd_kg", "vf_m3",
    "rho_dw_kg_m3", "rho_fw_kg_m3", "basic_density_kg_m3",
    "mc_kg_kg", "mc_FSP_kg_kg", "specific_gravity", "Fv_FSP",
    "Kdw_FSP_W_m_K", "Kfw_W_m_K", "cfw_J_kg_K",
    "thermal_diffusivity_actual_cm2_s",
    "thermal_diffusivity_correction_factor",
    "sap_flux_conversion_factor"
  )

  for (prop in expected_properties) {
    expect_true(prop %in% names(wood$derived_properties),
                info = paste("Missing derived property:", prop))
  }

  # Check thermal diffusivity correction factor (Y)
  Y <- wood$derived_properties$thermal_diffusivity_correction_factor
  expect_gt(Y, 0)
  expect_lt(Y, 10)  # Should be reasonable

  # Check sap flux conversion factor (Z)
  Z <- wood$derived_properties$sap_flux_conversion_factor
  expect_gt(Z, 0)
  expect_lt(Z, 2)  # Typically between 0.4 and 1.2
})

# =============================================================================
# Wood Properties Calculation Tests (Method 2: Dual Density)
# =============================================================================

test_that("calculate_wood_properties() works with Method 2 (dual density)", {
  wood <- load_wood_properties("generic_sw")

  # Method 2: Provide both dry and fresh density
  # Using realistic values: dry = 450 kg/m³, fresh = 900 kg/m³
  # This gives mc = (900/450) - 1 = 1.0 kg/kg
  wood$wood_measurements$density_dry_kg_m3 <- 450
  wood$wood_measurements$density_fresh_kg_m3 <- 900
  wood$wood_measurements$fresh_weight_g <- NULL
  wood$wood_measurements$dry_weight_g <- NULL
  wood$wood_measurements$fresh_volume_cm3 <- NULL

  # Calculate derived properties
  wood <- calculate_wood_properties(wood)

  # Check that densities are correct
  expect_equal(wood$derived_properties$rho_dw_kg_m3, 450)
  expect_equal(wood$derived_properties$rho_fw_kg_m3, 900)
  expect_false(is.null(wood$derived_properties$specific_gravity))

  # Moisture content should be calculated from density ratio
  # mc = (ρfw/ρdw) - 1 = (900/450) - 1 = 1.0
  expect_equal(wood$derived_properties$mc_kg_kg, 1.0, tolerance = 0.001)

  # ALL thermal properties should be calculated (not NA)
  expect_false(is.na(wood$derived_properties$Kfw_W_m_K))
  expect_false(is.na(wood$derived_properties$cfw_J_kg_K))
  expect_false(is.na(wood$derived_properties$thermal_diffusivity_actual_cm2_s))

  # Sap flux conversion factor (Z) should be calculated!
  expect_false(is.na(wood$derived_properties$sap_flux_conversion_factor))
  Z <- wood$derived_properties$sap_flux_conversion_factor
  expect_gt(Z, 0)
  expect_lt(Z, 2)  # Typically between 0.4 and 1.2

  # Thermal diffusivity correction factor (Y) should be calculated
  Y <- wood$derived_properties$thermal_diffusivity_correction_factor
  expect_false(is.na(Y))
  expect_gt(Y, 0)
  expect_lt(Y, 10)
})

test_that("calculate_wood_properties() validates input methods", {
  wood <- load_wood_properties("generic_sw")

  # Remove all measurements - should error
  wood$wood_measurements$fresh_weight_g <- NULL
  wood$wood_measurements$dry_weight_g <- NULL
  wood$wood_measurements$fresh_volume_cm3 <- NULL
  wood$wood_measurements$density_dry_kg_m3 <- NULL
  wood$wood_measurements$density_fresh_kg_m3 <- NULL

  expect_error(
    calculate_wood_properties(wood),
    "Must provide wood measurements"
  )
})

test_that("calculate_wood_properties() requires BOTH densities for Method 2", {
  wood <- load_wood_properties("generic_sw")

  # Only provide dry density (missing fresh density) - should error
  wood$wood_measurements$density_dry_kg_m3 <- 450
  wood$wood_measurements$density_fresh_kg_m3 <- NULL
  wood$wood_measurements$fresh_weight_g <- NULL
  wood$wood_measurements$dry_weight_g <- NULL
  wood$wood_measurements$fresh_volume_cm3 <- NULL

  expect_error(
    calculate_wood_properties(wood),
    "Must provide wood measurements"
  )

  # Only provide fresh density (missing dry density) - should error
  wood$wood_measurements$density_dry_kg_m3 <- NULL
  wood$wood_measurements$density_fresh_kg_m3 <- 900

  expect_error(
    calculate_wood_properties(wood),
    "Must provide wood measurements"
  )
})

test_that("Method 2 (dual density) produces equivalent results to Method 1", {
  # Use Method 1 to get baseline results
  wood1 <- load_wood_properties("generic_sw")
  wood1$wood_measurements$fresh_weight_g <- 0.5493
  wood1$wood_measurements$dry_weight_g <- 0.2641
  wood1$wood_measurements$fresh_volume_cm3 <- 0.4506
  wood1 <- calculate_wood_properties(wood1)

  # Calculate densities from Method 1
  rho_dw <- wood1$derived_properties$rho_dw_kg_m3
  rho_fw <- wood1$derived_properties$rho_fw_kg_m3

  # Use Method 2 with the same densities
  wood2 <- load_wood_properties("generic_sw")
  wood2$wood_measurements$density_dry_kg_m3 <- rho_dw
  wood2$wood_measurements$density_fresh_kg_m3 <- rho_fw
  wood2 <- calculate_wood_properties(wood2)

  # Both methods should give identical results
  expect_equal(wood2$derived_properties$mc_kg_kg,
               wood1$derived_properties$mc_kg_kg,
               tolerance = 0.001)
  expect_equal(wood2$derived_properties$rho_dw_kg_m3,
               wood1$derived_properties$rho_dw_kg_m3,
               tolerance = 0.1)
  expect_equal(wood2$derived_properties$rho_fw_kg_m3,
               wood1$derived_properties$rho_fw_kg_m3,
               tolerance = 0.1)
  expect_equal(wood2$derived_properties$specific_gravity,
               wood1$derived_properties$specific_gravity,
               tolerance = 0.001)
  expect_equal(wood2$derived_properties$sap_flux_conversion_factor,
               wood1$derived_properties$sap_flux_conversion_factor,
               tolerance = 0.001)
  expect_equal(wood2$derived_properties$thermal_diffusivity_correction_factor,
               wood1$derived_properties$thermal_diffusivity_correction_factor,
               tolerance = 0.001)
})

test_that("calculate_wood_properties() warns when both methods provided", {
  wood <- load_wood_properties("generic_sw")

  # Provide both methods
  wood$wood_measurements$fresh_weight_g <- 0.5493
  wood$wood_measurements$dry_weight_g <- 0.2641
  wood$wood_measurements$fresh_volume_cm3 <- 0.4506
  wood$wood_measurements$density_dry_kg_m3 <- 450
  wood$wood_measurements$density_fresh_kg_m3 <- 900

  expect_warning(
    wood <- calculate_wood_properties(wood),
    "Both weight/volume data AND densities provided"
  )

  # Should use Method 1 (weight/volume) and ignore densities
  expect_false(is.na(wood$derived_properties$mc_kg_kg))
  # Calculated from actual measurements, not from density ratio
  expect_equal(wood$derived_properties$mc_kg_kg,
               (0.5493 - 0.2641) / 0.2641,
               tolerance = 0.001)
})

test_that("calculate_wood_properties() requires WoodProperties object", {
  expect_error(
    calculate_wood_properties(list(foo = "bar")),
    "must be a WoodProperties R6 object"
  )
})

# =============================================================================
# Sap Flux Density Conversion Tests
# =============================================================================

# =============================================================================
# Wound Diameter Calculation Tests
# =============================================================================

test_that("calc_wound_diameter() calculates initial wound diameter correctly", {
  wood <- load_wood_properties("generic_sw")

  # Default: drill_bit = 2.0mm, wound_addition = 0.3mm
  # Initial wound = 2.0 + 2*0.3 = 2.6mm = 0.26cm

  timestamps <- seq(as.POSIXct("2025-01-01"), by = "day", length.out = 10)
  wound_diameters <- calc_wound_diameter(timestamps, wood)

  # Without temporal tracking, should return constant diameter
  expect_equal(length(wound_diameters), 10)
  expect_equal(wound_diameters[1], 0.26, tolerance = 0.001)
  expect_equal(wound_diameters[10], 0.26, tolerance = 0.001)
  expect_true(all(wound_diameters == 0.26))
})

test_that("calc_wound_diameter() respects custom drill bit and wound addition", {
  wood <- load_wood_properties("generic_sw")

  # Custom: drill_bit = 2.5mm, wound_addition = 0.5mm
  # Initial wound = 2.5 + 2*0.5 = 3.5mm = 0.35cm
  wood$wound_correction$drill_bit_diameter_mm <- 2.5
  wood$wound_correction$wound_addition_mm <- 0.5

  timestamps <- seq(as.POSIXct("2025-01-01"), by = "day", length.out = 5)
  wound_diameters <- calc_wound_diameter(timestamps, wood)

  expect_equal(wound_diameters[1], 0.35, tolerance = 0.001)
  expect_true(all(wound_diameters == 0.35))
})

test_that("calc_wound_diameter() performs linear interpolation with temporal tracking", {
  wood <- load_wood_properties("generic_sw")

  # Set temporal tracking parameters
  wood$wound_correction$drill_bit_diameter_mm <- 2.0
  wood$wound_correction$wound_addition_mm <- 0.3
  wood$wound_correction$initial_date <- "2025-01-01"
  wood$wound_correction$final_date <- "2025-01-11"
  wood$wound_correction$final_diameter_mm <- 3.6  # Grew from 2.6mm to 3.6mm over 10 days

  # Create timestamps at days 0, 5, 10
  timestamps <- as.POSIXct(c("2025-01-01", "2025-01-06", "2025-01-11"))
  wound_diameters <- calc_wound_diameter(timestamps, wood)

  # Expected: 2.6mm at day 0, 3.1mm at day 5, 3.6mm at day 10
  expect_equal(wound_diameters[1], 0.26, tolerance = 0.01)  # Initial
  expect_equal(wound_diameters[2], 0.31, tolerance = 0.01)  # Midpoint
  expect_equal(wound_diameters[3], 0.36, tolerance = 0.01)  # Final
})

test_that("calc_wound_diameter() handles dates before initial date", {
  wood <- load_wood_properties("generic_sw")

  wood$wound_correction$initial_date <- "2025-01-10"
  wood$wound_correction$final_date <- "2025-01-20"
  wood$wound_correction$final_diameter_mm <- 3.6

  # Timestamps before initial date
  timestamps <- as.POSIXct(c("2025-01-05", "2025-01-08", "2025-01-15"))
  wound_diameters <- calc_wound_diameter(timestamps, wood)

  # Should use initial diameter for dates before installation
  expect_equal(wound_diameters[1], 0.26, tolerance = 0.01)  # Before initial
  expect_equal(wound_diameters[2], 0.26, tolerance = 0.01)  # Before initial
  expect_gt(wound_diameters[3], 0.26)  # After initial, should be growing
})

test_that("calc_wound_diameter() handles dates after final date", {
  wood <- load_wood_properties("generic_sw")

  wood$wound_correction$initial_date <- "2025-01-01"
  wood$wound_correction$final_date <- "2025-01-10"
  wood$wound_correction$final_diameter_mm <- 3.6

  # Timestamps after final date
  timestamps <- as.POSIXct(c("2025-01-05", "2025-01-12", "2025-01-15"))
  wound_diameters <- calc_wound_diameter(timestamps, wood)

  # Should use final diameter for dates after final measurement
  expect_gt(wound_diameters[1], 0.26)  # During wound period
  expect_equal(wound_diameters[2], 0.36, tolerance = 0.01)  # After final
  expect_equal(wound_diameters[3], 0.36, tolerance = 0.01)  # After final
})

test_that("calc_wound_diameter() accepts wound_config list directly", {
  wound_config <- list(
    drill_bit_diameter_mm = 2.5,
    wound_addition_mm = 0.4,
    initial_date = NULL,
    final_date = NULL,
    final_diameter_mm = NULL
  )

  timestamps <- seq(as.POSIXct("2025-01-01"), by = "day", length.out = 5)
  wound_diameters <- calc_wound_diameter(timestamps, wound_config)

  # Expected: 2.5 + 2*0.4 = 3.3mm = 0.33cm
  expect_equal(wound_diameters[1], 0.33, tolerance = 0.01)
  expect_equal(wound_diameters, rep(0.33, 5), tolerance = 0.01)
})

# =============================================================================
# Integration Tests
# =============================================================================

test_that("Wound correction with temporal tracking integration works", {
  wood <- load_wood_properties("generic_sw")

  # Set temporal wound tracking
  wood$wound_correction$drill_bit_diameter_mm <- 2.0
  wood$wound_correction$wound_addition_mm <- 0.3
  wood$wound_correction$initial_date <- "2025-01-01"
  wood$wound_correction$final_date <- "2025-01-10"
  wood$wound_correction$final_diameter_mm <- 3.6

  # Create timestamps
  timestamps <- seq(as.POSIXct("2025-01-01"),
                   as.POSIXct("2025-01-10"),
                   by = "day")

  # Calculate wound diameters
  wound_diameters <- calc_wound_diameter(timestamps, wood)

  # Verify interpolation
  expect_equal(length(wound_diameters), 10)
  expect_equal(wound_diameters[1], 0.26, tolerance = 0.01)  # Initial
  expect_equal(wound_diameters[10], 0.36, tolerance = 0.01)  # Final
  expect_true(all(diff(wound_diameters) >= 0))  # Should be increasing
})

test_that("calc_wound_diameter() follows the calendar, not the span of the timestamps", {
  wood <- load_wood_properties("generic_sw")
  wood$wound_correction$drill_bit_diameter_mm <- 2.0
  wood$wound_correction$wound_addition_mm <- 0.3
  wood$wound_correction$initial_date <- as.POSIXct("2024-07-11", tz = "Australia/Perth")
  wood$wound_correction$final_date <- as.POSIXct("2025-06-18", tz = "Australia/Perth")  # 342 days
  wood$wound_correction$final_diameter_mm <- 3.6  # 2.6 mm at installation

  # A trimmed 18-day window in the middle of the season
  window <- seq(as.POSIXct("2024-12-01", tz = "Australia/Perth"), by = "1 day", length.out = 18)
  in_window <- calc_wound_diameter(window, wood)
  all_days <- seq(wood$wound_correction$initial_date, wood$wound_correction$final_date, by = "1 day")
  whole <- calc_wound_diameter(all_days, wood)

  # Same values whether or not the rest of the record is present
  expect_equal(in_window, whole[match(as.numeric(window), as.numeric(all_days))])
  # The wound has grown from 2.6 mm to well past the start but is far from the final size
  expect_gt(in_window[1], 0.28)
  expect_lt(in_window[18], 0.34)
  # Over 18 days it changes by about 18/342 of the 1.0 mm total growth, not all of it
  expect_lt(diff(range(in_window)), 0.01)
})

test_that("overrides reach every section of a wood file", {
  path <- system.file("extdata", "Sample_Wood_Config.yml", package = "sapfluxr")
  wood <- load_wood_properties(path, overrides = list(
    temperature = 18, species = "Banksia menziesii", latitude = -32.5,
    final_diameter_mm = 2.9, max_velocity_cm_hr = 150, dbh = 40,
    final_date = NULL, config_name = "Renamed"
  ), tree_overrides = list(dbh = 41))
  expect_equal(wood$wood_property$temperature, 18)
  expect_identical(wood$wood_property$species, "Banksia menziesii")
  expect_equal(wood$site_location$latitude, -32.5)
  expect_equal(wood$wound_correction$final_diameter_mm, 2.9)
  expect_null(wood$wound_correction$final_date)
  expect_equal(wood$quality_thresholds$max_velocity_cm_hr, 150)
  expect_identical(wood$config_name, "Renamed")
  # tree_overrides come last; everything else is the file's.
  expect_equal(wood$tree_measurements$dbh, 41)
  expect_equal(wood$tree_measurements$sapwood_thickness, 2)
})

test_that("a changed wood measurement recalculates the derived properties", {
  stored <- load_wood_properties("generic_sw")
  denser <- load_wood_properties("generic_sw", overrides = list(density_dry_kg_m3 = 640))
  expect_equal(denser$derived_properties$rho_dw_kg_m3, 640)
  expect_false(isTRUE(all.equal(denser$derived_properties$sap_flux_conversion_factor,
                                stored$derived_properties$sap_flux_conversion_factor)))
  # The same densities give the stored values, which are rounded.
  again <- load_wood_properties("generic_sw", overrides = list(density_dry_kg_m3 = 540))
  expect_equal(again$derived_properties$sap_flux_conversion_factor,
               stored$derived_properties$sap_flux_conversion_factor, tolerance = 1e-5)
  # A tree measurement leaves them as they are.
  tree <- load_wood_properties("generic_sw", overrides = list(dbh = 30))
  expect_identical(tree$derived_properties$sap_flux_conversion_factor,
                   stored$derived_properties$sap_flux_conversion_factor)
})

test_that("a name that isn't a wood setting is an error with a suggestion", {
  expect_error(load_wood_properties(overrides = list(thermal_diffusivity = 0.003)),
               "thermal_diffusivity. Did you mean thermal_diffusivity_default_cm2_s?",
               fixed = TRUE)
  expect_error(load_wood_properties(tree_overrides = list(sapwood_depth = 3)),
               "sapwood_thickness")
  expect_error(load_wood_properties(overrides = list(0.003)), "named list")
  # Calculated values can't be set.
  expect_error(load_wood_properties(overrides = list(mc_kg_kg = 0.8)), "Unknown setting")
})
