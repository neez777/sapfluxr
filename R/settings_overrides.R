# Changing single settings of a probe or wood file as it is loaded.
#
# load_wood_properties(overrides = , tree_overrides = ) and
# load_probe_config(custom_params = ) take settings by the name they have in
# the YAML file. The sections they belong to are looked up here, so any setting
# can be changed without naming its section.
# Design: knowledge_docs/function_reasoning/20261222_readable_scripts_reasoning.md

#' Settings a wood file can hold, by section
#'
#' `derived_properties` is left out: those values are calculated.
#'
#' @return Named list of character vectors.
#' @keywords internal
#' @noRd
wood_file_settings <- function() {
  list(
    metadata = c("config_name", "description", "tree_id"),
    site_location = c("latitude", "longitude", "timezone"),
    wood_measurements = c("fresh_weight_g", "dry_weight_g", "fresh_volume_cm3",
                          "density_dry_kg_m3", "density_fresh_kg_m3"),
    wood_constants = c("thermal_diffusivity_default_cm2_s", "rho_sap_kg_m3",
                       "c_sap_J_kg_K", "K_sap_W_m_K",
                       "siau_thermal_conductivity_coef", "rho_cell_wall_kg_m3",
                       "c_dry_wood_J_kg_K"),
    wood_property = c("species", "wood_type", "temperature", "comments"),
    # sapwood_area is accepted and ignored: it is calculated.
    tree_measurements = c("dbh", "bark_thickness_dbh", "bark_thickness_probe",
                          "sapwood_thickness", "heartwood_radius", "sapwood_area"),
    wound_correction = c("drill_bit_diameter_mm", "wound_addition_mm",
                         "initial_date", "final_date", "final_diameter_mm",
                         "reinstall_dates", "wound_at_reinstall_mm",
                         "reinstall_measured_diameters"),
    quality_thresholds = c("max_velocity_cm_hr", "min_velocity_cm_hr",
                           "temperature_range")
  )
}

#' Settings a probe file can hold, by section
#'
#' @return Named list of character vectors.
#' @keywords internal
#' @noRd
probe_file_settings <- function() {
  list(
    metadata = c("config_name", "description"),
    probe = c("heater_position", "upstream_distance", "downstream_distance",
              "diameter", "length", "needle_diameter", "inner_sensor",
              "outer_sensor", "spacer_thickness", "manufacturer", "model",
              "heat_pulse_duration"),
    methods = c("compatible", "recommended", "priority_order")
  )
}

#' Sort changed settings into the sections of the file they belong to
#'
#' A name is looked up in the known settings first, then in the file itself,
#' which may hold settings of its own. A name found in neither is an error: the
#' change would otherwise be lost without a word.
#'
#' @param overrides Named list of new values, by setting name, or `NULL`.
#'   A `NULL` value removes the setting.
#' @param known Settings by section, from `wood_file_settings()` or
#'   `probe_file_settings()`.
#' @param file Named list of sections, as read from the YAML file.
#' @param arg Name of the argument, for messages.
#' @return Named list of the sections changed, each a named list of new values.
#' @keywords internal
#' @noRd
overrides_by_section <- function(overrides, known, file, arg) {
  if (is.null(overrides) || length(overrides) == 0) return(list())
  if (!is.list(overrides) || is.null(names(overrides)) ||
      any(!nzchar(names(overrides)))) {
    stop("`", arg, "` must be a named list of settings.", call. = FALSE)
  }

  section_of <- function(name) {
    for (section in names(known)) {
      if (name %in% known[[section]]) return(section)
    }
    # Calculated values can't be set.
    for (section in setdiff(names(file), "derived_properties")) {
      if (is.list(file[[section]]) && name %in% names(file[[section]])) return(section)
    }
    NA_character_
  }
  sections <- vapply(names(overrides), section_of, character(1))
  if (anyNA(sections)) {
    unknown <- names(overrides)[is.na(sections)]
    near <- unique(unlist(lapply(unknown, similar_names,
                                 choices = unlist(known, use.names = FALSE))))
    stop("Unknown setting(s) in `", arg, "`: ", paste(unknown, collapse = ", "), ". ",
         if (length(near)) paste0("Did you mean ", paste(near, collapse = ", "), "? "),
         "Use the names in the YAML file.", call. = FALSE)
  }
  split(overrides, factor(sections, levels = unique(sections)))
}

#' Setting names close to one that isn't known
#'
#' @param name The unknown name.
#' @param choices Known names.
#' @return Up to three names: those containing `name`, or else those with the
#'   same first word, or else the nearest by spelling.
#' @keywords internal
#' @noRd
similar_names <- function(name, choices) {
  near <- choices[grepl(name, choices, fixed = TRUE)]
  if (length(near) == 0) {
    near <- choices[sub("_.*", "", choices) == sub("_.*", "", name)]
  }
  if (length(near) == 0) {
    distance <- utils::adist(name, choices, ignore.case = TRUE)[1, ]
    near <- choices[order(distance)][sort(distance) <= max(2, nchar(name) / 3)]
  }
  utils::head(near, 3)
}
