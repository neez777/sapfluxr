# Tree settings: loading, checking and changing them, and the values
# calculated from the wood sample.

example_tree <- function() system.file("extdata", "Sample_Tree.yaml", package = "sapfluxr")

# Loading --------------------------------------------------------------------

test_that("a tree file loads by section", {
  tree <- load_tree(example_tree())
  expect_s3_class(tree, "tree_settings")
  expect_equal(tree$tree$dbh_cm, 47.3)
  expect_identical(tree$tree$species, "Eucalyptus marginata")
  expect_equal(tree$site$latitude, -31.95)
  expect_equal(tree$wood$fresh_weight_g, 0.212)
  expect_equal(tree$installation$drill_bit_diameter_mm, 1.3)
  # Dates stay as text until the site's time zone is known.
  expect_identical(tree$installation$installed, "2024-09-02")
})

test_that("the generic preset lists every setting, for copying", {
  file <- list_presets("tree")$file[list_presets("tree")$name == "generic"]
  raw <- yaml::read_yaml(file)
  spec <- tree_file_spec()
  for (section in names(spec)) {
    expect_setequal(names(raw[[section]]), names(spec[[section]]))
  }
  # Blank settings are not set.
  tree <- load_tree("generic")
  expect_identical(tree, load_tree())
  expect_length(tree$tree, 0)
  expect_equal(tree$derived$thermal_diffusivity_cm2_s, 0.0025, tolerance = 1e-3)
})

test_that("a tree can come from a list, and sapflow() reads a path itself", {
  values <- yaml::read_yaml(example_tree())
  expect_equal(load_tree(values)$derived, load_tree(example_tree())$derived)
  x <- sapflow(velocity = make_velocity(), tree = example_tree())
  y <- sapflow(velocity = make_velocity(), tree = load_tree(example_tree()))
  expect_identical(x$tree$settings, y$tree$settings)
  expect_equal(x$tree$site$latitude, -31.95)
  expect_identical(x$tree$site$tz, "Australia/Perth")
})

test_that("the tree's name comes from the argument, then the file", {
  named <- load_tree(example_tree(), overrides = list(id = "Jarrah 1"))
  vh <- make_velocity()
  expect_identical(sapflow(velocity = vh, tree = named)$tree$tree_id, "Jarrah 1")
  expect_identical(sapflow(velocity = vh, tree = named, tree_id = "T2")$tree$tree_id, "T2")
  expect_identical(sapflow(velocity = vh, tree = example_tree())$tree$tree_id, "tree")
  expect_identical(sapflow(velocity = vh)$tree$tree_id, "tree")
})

test_that("a missing or unreadable tree file is an error", {
  expect_error(load_tree("no_such_tree"), "one of the presets: generic")
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path))
  writeLines("tree: [1, 2", path)
  expect_error(load_tree(path), "Could not read")
})

test_that("tree settings print by section with the calculated values", {
  expect_output(print(load_tree(example_tree())), "dbh_cm +47.3")
  expect_output(print(load_tree(example_tree())), "calculated.*sapwood_area_cm2")
})

# Checking -------------------------------------------------------------------

test_that("a misspelt name is an error that suggests the right one", {
  expect_error(load_tree(list(tree = list(sapwod_thickness_cm = 2))),
               "`sapwod_thickness_cm`.*did you mean `sapwood_thickness_cm`")
  expect_error(load_tree(list(tree = list(dbh = 40))), "did you mean `dbh_cm`")
  expect_error(load_tree(list(woood = list(fresh_weight_g = 1))), "did you mean `wood`")
  expect_error(load_tree(overrides = list(thermal_diffusivity = 0.003)),
               "did you mean `thermal_diffusivity_cm2_s`")
  # Calculated values can't be set.
  expect_error(load_tree(overrides = list(sapwood_area_cm2 = 100)), "Unknown setting")
})

test_that("a name in the wrong place says where it belongs", {
  expect_error(load_tree(list(tree = list(latitude = -32))),
               "`latitude` belongs under `site`, not `tree`")
  expect_error(load_tree(list(dbh_cm = 40)), "`dbh_cm` belongs under `tree`")
  expect_error(load_tree(list(tree = 40)), "`tree` needs named settings")
  expect_error(load_tree(list(1, 2)), "named sections")
})

test_that("values of the wrong kind are errors, all reported at once", {
  bad <- list(tree = list(dbh_cm = "47,3", bark_at_dbh_cm = -1, id = c("a", "b")),
              wood = list(fresh_weight_g = 0),
              installation = list(installed = "02/09/2024", reinstalled = "2024-13-01"))
  message <- tryCatch(load_tree(bad), error = conditionMessage)
  expect_match(message, "`dbh_cm` must be a number more than 0, not '47,3'", fixed = TRUE)
  expect_match(message, "`bark_at_dbh_cm` must be a number, 0 or more", fixed = TRUE)
  expect_match(message, "`id` must be text", fixed = TRUE)
  expect_match(message, "`fresh_weight_g` must be a number more than 0", fixed = TRUE)
  expect_match(message, "`installed` must be a date such as 2024-09-02", fixed = TRUE)
  expect_match(message, "`reinstalled` must be dates", fixed = TRUE)
})

test_that("bark can be 0 and whole numbers are the same as decimals", {
  tree <- load_tree(list(tree = list(bark_at_probe_cm = 0L, dbh_cm = 40L)))
  expect_identical(tree$tree, list(dbh_cm = 40, bark_at_probe_cm = 0))
  # A tree named with a number.
  expect_identical(load_tree(list(tree = list(id = 12L)))$tree$id, "12")
})

test_that("a blank in a list of wound widths keeps its place", {
  path <- tempfile(fileext = ".yaml")
  on.exit(unlink(path))
  writeLines(c("installation:", "  drill_bit_diameter_mm: 2",
               "  reinstalled: [2024-06-15, 2024-09-01 10:30]",
               "  wound_when_removed_mm: [~, 2.7]"), path)
  tree <- load_tree(path)
  expect_identical(tree$installation$wound_when_removed_mm, c(NA, 2.7))
  expect_identical(tree$installation$reinstalled, c("2024-06-15", "2024-09-01 10:30"))
})

test_that("unlikely or incomplete settings warn", {
  expect_warning(load_tree(example_tree(), list(thermal_diffusivity_cm2_s = 0.1)),
                 "usually between")
  expect_warning(load_tree(example_tree(), list(fresh_volume_cm3 = NULL)),
                 "incomplete.*fresh_volume_cm3")
  expect_warning(load_tree(example_tree(), list(dry_density_kg_m3 = 600)),
                 "weights and volume are used")
  expect_warning(load_tree(example_tree(), list(fresh_weight_g = 0.1)), "weighs less")
  expect_warning(load_tree(example_tree(), list(sapwood_thickness_cm = 40)),
                 "more than the wood's radius")
  expect_warning(load_tree(example_tree(), list(bark_at_dbh_cm = 30)), "leaves no wood")
  expect_warning(load_tree(example_tree(), list(bark_at_probe_cm = 5)), "only make it thinner")
  expect_warning(load_tree(example_tree(), list(removed = "2024-01-01")),
                 "should be after")
  # Loaded settings have already warned.
  tree <- suppressWarnings(load_tree(example_tree(), list(removed = "2024-01-01")))
  expect_no_warning(sapflow(velocity = make_velocity(), tree = tree))
})

test_that("densities used because a weight or the volume is missing warn", {
  densities <- list(dry_density_kg_m3 = 540, fresh_density_kg_m3 = 1010)
  # The typical tree's densities, left in a copy of the template.
  expect_warning(
    tree <- load_tree("generic", list(fresh_weight_g = 0.212, dry_weight_g = 0.117)),
    "densities in the tree settings are used instead.*add fresh_volume_cm3\\.$"
  )
  expect_equal(tree$derived, load_tree("generic")$derived)
  expect_warning(load_tree(list(wood = c(densities, fresh_volume_cm3 = 0.193))),
                 "add fresh_weight_g and dry_weight_g\\.$")
  # Densities on their own are fine.
  expect_no_warning(load_tree(list(wood = densities)))
})

test_that("a final wound diameter that can't be used warns", {
  final <- function(...) {
    load_tree(list(installation = list(drill_bit_diameter_mm = 1.3,
                                       final_wound_diameter_mm = 2.6, ...)))
  }
  expect_warning(final(), "not used.*add installed and removed\\.$")
  expect_warning(final(installed = "2024-08-03"), "not used.*add removed\\.$")
  expect_warning(final(removed = "2025-09-09"), "not used.*add installed\\.$")
  expect_no_warning(final(installed = "2024-08-03", removed = "2025-09-09"))
  # It grows from the last reinstallation, so `installed` isn't needed.
  expect_no_warning(final(reinstalled = "2024-12-01", removed = "2025-09-09"))
  # A measured width is used as it is.
  expect_no_warning(final(wound_diameter_mm = 2.2))
})

# Overrides ------------------------------------------------------------------

test_that("overrides reach every section, and NULL removes a setting", {
  tree <- load_tree(example_tree(), overrides = list(
    dbh_cm = 41, latitude = -32.5, temperature_c = 18, final_wound_diameter_mm = 2.9,
    wound_addition_mm = NULL, description = "Renamed"
  ))
  expect_equal(tree$tree$dbh_cm, 41)
  expect_equal(tree$site$latitude, -32.5)
  expect_equal(tree$wood$temperature_c, 18)
  expect_equal(tree$installation$final_wound_diameter_mm, 2.9)
  expect_null(tree$installation$wound_addition_mm)
  expect_identical(tree$description, "Renamed")
  # Everything else is the file's.
  expect_equal(tree$tree$sapwood_thickness_cm, 2)
  expect_error(load_tree(overrides = list(0.003)), "named list")
})

test_that("settings_overrides_between() gives the overrides back", {
  from <- load_tree(example_tree())
  to <- suppressWarnings(load_tree(example_tree(), list(
    dbh_cm = 50, id = "x", installed = NULL, thermal_diffusivity_cm2_s = 0.002
  )))
  changes <- settings_overrides_between(from, to)
  expect_setequal(names(changes), c("dbh_cm", "id", "installed", "thermal_diffusivity_cm2_s"))
  expect_null(changes$installed)
  expect_identical(suppressWarnings(load_tree(example_tree(), changes)), to)
  expect_length(settings_overrides_between(from, from), 0)
})

# Calculated values ----------------------------------------------------------

constants <- function(...) {
  utils::modifyList(config_defaults()$physical_constants, list(...))
}

test_that("wood properties follow from the weights and volume", {
  d <- calculate_wood(list(fresh_weight_g = 0.5493, dry_weight_g = 0.2641,
                           fresh_volume_cm3 = 0.4506), constants())
  expect_equal(d$moisture_content_kg_kg, (0.5493 - 0.2641) / 0.2641)
  expect_equal(d$dry_density_kg_m3, 0.2641 / 0.4506 * 1000)
  expect_equal(d$fresh_density_kg_m3, 0.5493 / 0.4506 * 1000)
  expect_equal(d$sap_flux_conversion_factor, 0.801, tolerance = 0.01)

  # Worked by hand: Vandegehuchte and Steppe (2012) as set out in the code.
  g <- 0.2641 / 0.4506
  fsp <- 0.2 / sqrt(g)
  dry <- 0.04186 * (21 - 20 * (1 - g * (1000 / 1530 + fsp)))
  k_fresh <- 0.5984 * (d$moisture_content_kg_kg - fsp) * g + dry
  heat <- (0.2641 * 1200 + 4186 * (0.5493 - 0.2641)) / 0.5493
  expect_equal(d$conductivity_w_m_k, k_fresh)
  expect_equal(d$specific_heat_j_kg_k, heat)
  expect_equal(d$sample_diffusivity_cm2_s,
               k_fresh / (d$fresh_density_kg_m3 * heat) * 1e4)
})

test_that("the two densities give the same values as the weights they came from", {
  weights <- calculate_wood(list(fresh_weight_g = 0.5493, dry_weight_g = 0.2641,
                                 fresh_volume_cm3 = 0.4506), constants())
  densities <- calculate_wood(list(dry_density_kg_m3 = weights$dry_density_kg_m3,
                                   fresh_density_kg_m3 = weights$fresh_density_kg_m3),
                              constants())
  expect_equal(densities, weights)
})

test_that("an incomplete wood sample gives no calculated wood properties", {
  expect_length(calculate_wood(list(), constants()), 0)
  expect_length(calculate_wood(list(dry_density_kg_m3 = 450), constants()), 0)
  expect_length(calculate_wood(list(fresh_weight_g = 1, dry_weight_g = 0.5), constants()), 0)
})

test_that("every physical constant is used", {
  sample <- list(fresh_weight_g = 0.212, dry_weight_g = 0.117, fresh_volume_cm3 = 0.193)
  usual <- calculate_wood(sample, constants())
  for (name in names(constants())) {
    changed <- constants()
    changed[[name]] <- changed[[name]] * 1.1
    expect_false(isTRUE(all.equal(calculate_wood(sample, changed), usual)), label = name)
  }
})

test_that("a given diffusivity wins, then the wood sample, then the default", {
  sample <- load_tree(example_tree())$derived
  expect_identical(sample$thermal_diffusivity_source, "wood sample")
  expect_identical(sample$thermal_diffusivity_cm2_s, sample$sample_diffusivity_cm2_s)

  given <- load_tree(example_tree(), list(thermal_diffusivity_cm2_s = 0.0018))$derived
  expect_identical(given$thermal_diffusivity_source, "given")
  expect_equal(given$thermal_diffusivity_cm2_s, 0.0018)
  expect_equal(given$thermal_diffusivity_correction_factor, 0.0018 / 0.0025)
  # The sample's own value is still shown.
  expect_identical(given$sample_diffusivity_cm2_s, sample$sample_diffusivity_cm2_s)

  none <- load_tree(list(tree = list(dbh_cm = 40)))$derived
  expect_identical(none$thermal_diffusivity_source, "default")
  expect_equal(none$thermal_diffusivity_cm2_s, 0.0025)
})

test_that("the velocities use the tree's diffusivity", {
  k_used <- function(...) {
    x <- sapflow(pulses = example_heat_pulse, probe = "symmetrical", ...)
    calc_velocity(x, methods = "HRM")$tree$velocity_parameters$k
  }
  given <- load_tree(example_tree(), list(thermal_diffusivity_cm2_s = 0.0018))
  expect_equal(k_used(tree = given), 0.0018)
  # No wood sample: the default, from the analysis settings.
  bare <- list(tree = list(dbh_cm = 40))
  expect_equal(k_used(tree = bare), 0.0025)
  expect_equal(k_used(tree = bare,
                      config = list(thermal_diffusivity = list(default_cm2_s = 0.002))), 0.002)
})

test_that("the analysis settings' constants reach the calculated values", {
  vh <- make_velocity()
  usual <- sapflow(velocity = vh, tree = example_tree())$tree$settings$derived
  x <- sapflow(velocity = vh, tree = load_tree(example_tree()), config = list(
    physical_constants = list(dry_wood_specific_heat_j_kg_k = 1300)
  ))
  expect_gt(x$tree$settings$derived$sap_flux_conversion_factor,
            usual$sap_flux_conversion_factor)
})

test_that("the sapwood area is calculated from the tree's size", {
  area <- load_tree(example_tree())$derived$sapwood_area_cm2
  cambium <- 47.3 / 2 - 1.1
  expect_equal(area, pi * (cambium^2 - (cambium - 2)^2))
  # Sapwood to the pith, and too little to go on.
  expect_equal(tree_sapwood_area(list(dbh_cm = 10, bark_at_dbh_cm = 0.5,
                                      sapwood_thickness_cm = 9)), pi * 4.5^2)
  expect_null(tree_sapwood_area(list(dbh_cm = 10, bark_at_dbh_cm = 0.5)))
  expect_null(tree_sapwood_area(list(dbh_cm = 1, bark_at_dbh_cm = 0.5,
                                     sapwood_thickness_cm = 1)))
})
