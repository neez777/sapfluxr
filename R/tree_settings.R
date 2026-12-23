# Tree settings: one tree's size, site, wood sample and probe installation.
#
# Held as a plain list laid out like the YAML file, with the values calculated
# from it in `derived`. Nothing calculated is ever read from a file.
# Design: knowledge_docs/function_reasoning/20261223_settings_files_reasoning.md

#' Load the settings for a tree
#'
#' Reads a tree file: the tree's size, its site, the wood sample and how the
#' probe was installed. [sapflow()] reads one itself when given its path, so
#' this function is for looking at the values or changing some of them.
#'
#' @param tree Path of a YAML file, the name of a bundled preset (see
#'   [list_presets()]), or a list laid out like the file.
#' @param overrides Named list of settings to change, by the name each has in
#'   the file, for example `list(dbh_cm = 48.3)`. `NULL` removes a setting.
#'
#' @return A list of class `tree_settings` with the sections listed under
#'   Details, plus `derived`: the values calculated from them. `derived` holds the wood
#'   densities, moisture content, thermal diffusivity and sap flux conversion
#'   factor where the wood sample allows, and the sapwood area (cm^2) where the
#'   tree's size does.
#'
#' @details
#' A tree file has four sections. Leave out any setting you don't have. A name
#' that isn't in this list is an error, so a misspelt one can't be missed.
#' \describe{
#'   \item{`tree`}{`id` (the tree's name), `species`, `dbh_cm`,
#'     `bark_at_dbh_cm`, `bark_at_probe_cm` (left at the probe after shaving)
#'     and `sapwood_thickness_cm`.}
#'   \item{`site`}{`latitude`, `longitude` (decimal degrees) and `timezone`.}
#'   \item{`wood`}{The wood sample: `fresh_weight_g`, `dry_weight_g` and
#'     `fresh_volume_cm3`, or `dry_density_kg_m3` and `fresh_density_kg_m3`
#'     (both per fresh volume). The weights and volume are used when all three
#'     are there, otherwise the densities.
#'     Also `thermal_diffusivity_cm2_s` and `temperature_c`, the typical wood
#'     temperature.}
#'   \item{`installation`}{`drill_bit_diameter_mm`, `wound_addition_mm` (on
#'     each side), `installed`, `removed` and `final_wound_diameter_mm` for a
#'     wound that grows evenly between the two dates, `reinstalled` (dates) and
#'     `wound_when_removed_mm` (the wound measured at each), or
#'     `wound_diameter_mm` for a measured width used as it is: one value, or one
#'     for each period between reinstallations.}
#' }
#'
#' The thermal diffusivity used is `thermal_diffusivity_cm2_s` when the file
#' gives it, otherwise the one calculated from the wood sample, otherwise the
#' default in the analysis settings (0.0025 cm^2/s).
#' `derived$thermal_diffusivity_source` says which: `"given"`, `"wood sample"`
#' or `"default"`.
#'
#' The preset `"generic"` is a template to copy: its file explains every
#' setting. `list_presets("tree")` gives its path.
#'
#' @seealso [load_probe()], [sapflow()], [list_presets()]
#' @export
#'
#' @examples
#' # The bundled example tree
#' path <- system.file("extdata", "Sample_Tree.yaml", package = "sapfluxr")
#' tree <- load_tree(path)
#' tree
#' tree$derived$thermal_diffusivity_cm2_s
#'
#' # The same tree with a new DBH
#' load_tree(path, overrides = list(dbh_cm = 48.3))$derived$sapwood_area_cm2
load_tree <- function(tree = "generic", overrides = NULL) {
  settings <- load_settings(tree, overrides, "tree")
  derive_tree(settings, config_defaults(), warn = TRUE)
}

#' Calculate a tree's derived values
#'
#' @param settings A `tree_settings` object, or the tidy list for one.
#' @param config Analysis settings: the physical constants and the default
#'   thermal diffusivity.
#' @param warn Whether to warn about settings that are incomplete or unlikely.
#' @return `settings` with `derived` replaced.
#' @keywords internal
#' @noRd
derive_tree <- function(settings, config, warn = FALSE) {
  if (warn) check_tree_sense(settings)
  default_k <- config_value(config, "thermal_diffusivity.default_cm2_s")
  derived <- calculate_wood(settings$wood, config_value(config, "physical_constants"))

  given_k <- settings$wood$thermal_diffusivity_cm2_s
  sample_k <- derived$sample_diffusivity_cm2_s
  derived$thermal_diffusivity_cm2_s <- given_k %||% sample_k %||% default_k
  derived$thermal_diffusivity_source <-
    if (!is.null(given_k)) "given" else if (!is.null(sample_k)) "wood sample" else "default"
  # Y: the diffusivity used over the default one.
  derived$thermal_diffusivity_correction_factor <-
    derived$thermal_diffusivity_cm2_s / default_k
  derived$sapwood_area_cm2 <- tree_sapwood_area(settings$tree)

  settings$derived <- derived
  settings
}

#' Warn about tree settings that are incomplete or unlikely
#'
#' @param settings A `tree_settings` object.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
check_tree_sense <- function(settings) {
  wood <- settings$wood
  weights <- c("fresh_weight_g", "dry_weight_g", "fresh_volume_cm3")
  densities <- c("dry_density_kg_m3", "fresh_density_kg_m3")
  has_weights <- weights %in% names(wood)
  has_densities <- densities %in% names(wood)

  if (all(has_weights) && any(has_densities)) {
    warning("The tree settings give both the wood sample's weights and volume and its ",
            "density: the weights and volume are used.", call. = FALSE)
  } else if (!all(has_weights) && !all(has_densities) &&
             (any(has_weights) || any(has_densities))) {
    missing <- if (any(has_weights)) weights[!has_weights] else densities[!has_densities]
    warning("The wood sample is incomplete, so nothing is calculated from it: add ",
            paste(missing, collapse = " and "), ".", call. = FALSE)
  } else if (any(has_weights) && !all(has_weights)) {
    # Easily missed: a copied template already has typical densities in it.
    warning("The wood sample's weights and volume are incomplete, so the densities in the ",
            "tree settings are used instead. To use the weights and volume, add ",
            paste(weights[!has_weights], collapse = " and "), ".", call. = FALSE)
  }
  if (all(has_weights) && wood$fresh_weight_g < wood$dry_weight_g) {
    warning("The fresh wood sample weighs less than the dry one.", call. = FALSE)
  }
  k <- wood$thermal_diffusivity_cm2_s
  if (!is.null(k) && (k < 0.001 || k > 0.01)) {
    warning("thermal_diffusivity_cm2_s is ", format(k), ": sapwood is usually between ",
            "0.0015 and 0.0035 cm^2/s.", call. = FALSE)
  }

  size <- settings$tree
  if (all(c("dbh_cm", "bark_at_dbh_cm") %in% names(size))) {
    wood_radius <- size$dbh_cm / 2 - size$bark_at_dbh_cm
    if (wood_radius <= 0) {
      warning("bark_at_dbh_cm (", format(size$bark_at_dbh_cm), ") leaves no wood in a stem ",
              format(size$dbh_cm), " cm across. Check the units.", call. = FALSE)
    } else if (isTRUE(size$sapwood_thickness_cm > wood_radius)) {
      warning("sapwood_thickness_cm (", format(size$sapwood_thickness_cm), ") is more than ",
              "the wood's radius (", format(round(wood_radius, 2)), " cm), so the whole ",
              "stem counts as sapwood. Check the units.", call. = FALSE)
    }
  }
  if (isTRUE(size$bark_at_probe_cm > size$bark_at_dbh_cm)) {
    warning("bark_at_probe_cm (", format(size$bark_at_probe_cm), ") is more than ",
            "bark_at_dbh_cm (", format(size$bark_at_dbh_cm), "): shaving the bark can ",
            "only make it thinner.", call. = FALSE)
  }

  installation <- settings$installation
  if (!is.null(installation$installed) && !is.null(installation$removed) &&
      as.POSIXct(installation$removed, tz = "UTC") <=
        as.POSIXct(installation$installed, tz = "UTC")) {
    warning("The probe's `removed` date should be after `installed`.", call. = FALSE)
  }
  # Easily missed: the wound would keep its starting width. A reinstallation can
  # stand in for `installed`, and a measured wound_diameter_mm is used instead.
  if (!is.null(installation$final_wound_diameter_mm) &&
      is.null(installation$wound_diameter_mm)) {
    missing <- c(
      if (is.null(installation$installed) && is.null(installation$reinstalled)) "installed",
      if (is.null(installation$removed)) "removed"
    )
    if (length(missing) > 0L) {
      warning("final_wound_diameter_mm is not used, because the wound grows to it between ",
              "two dates: add ", paste(missing, collapse = " and "), ".", call. = FALSE)
    }
  }
  invisible(NULL)
}

#' Tree settings from what the user gave sapflow()
#'
#' @param tree `NULL`, a `tree_settings` object, or a path, preset name or list.
#' @param config The analysis settings, for the derived values.
#' @return A `tree_settings` object or `NULL`.
#' @keywords internal
#' @noRd
as_tree <- function(tree, config) {
  if (is.null(tree)) return(NULL)
  # Tidied again in case it was changed after loading.
  warn <- !inherits(tree, "tree_settings")
  settings <- if (warn) load_settings(tree, NULL, "tree") else tidy_settings(tree, "tree")
  derive_tree(settings, config, warn = warn)
}

#' @export
#' @rdname load_tree
#' @param x A `tree_settings` object.
#' @param ... Unused.
print.tree_settings <- function(x, ...) {
  cat("<tree settings>", x$description %||% "", "\n")
  print_settings_sections(x, tree_file_spec())
  if (length(x$derived) > 0) {
    cat("calculated\n")
    print_settings_values(x$derived)
  }
  invisible(x)
}
