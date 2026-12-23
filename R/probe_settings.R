# Probe settings: where the needles and sensors sit, and the heat pulse.
#
# Held as a plain list with the names used in the YAML file.
# Design: knowledge_docs/function_reasoning/20261223_settings_files_reasoning.md

#' Load the settings for a probe
#'
#' Reads a probe file: the needle spacing, where the sensors sit along the
#' needles, and the heat pulse. [sapflow()] reads one itself when given its path
#' or the name of a preset, so this function is for looking at the values or
#' changing some of them.
#'
#' @param probe Name of a bundled preset (see [list_presets()]), the path of a
#'   YAML file, or a list laid out like the file.
#' @param overrides Named list of settings to change, by the name each has in
#'   the file, for example `list(heat_pulse_duration_s = 3)`. `NULL` removes a
#'   setting.
#'
#' @return A list of class `probe_settings`, with the settings listed under
#'   Details.
#'
#' @details
#' A probe file has one section, `probe`. A name that isn't in this list is an
#' error, so a misspelt one can't be missed.
#' \describe{
#'   \item{`name`, `description`, `manufacturer`, `model`}{Text, for reference.}
#'   \item{`upstream_distance_mm`, `downstream_distance_mm`}{Distance from the
#'     heater to each temperature needle. Both are needed.}
#'   \item{`needle_length_mm`, `needle_diameter_mm`}{The needles' size.}
#'   \item{`inner_sensor_from_tip_mm`, `outer_sensor_from_tip_mm`}{Distance of
#'     each sensor from the needle's tip.}
#'   \item{`spacer_thickness_mm`}{Gap between the needle hub and the shaved
#'     bark (0 when fully seated).}
#'   \item{`heat_pulse_duration_s`}{Length of the heat pulse, in seconds.}
#' }
#' Anything left out, other than the distances, is taken from the
#' `"symmetrical"` preset, with a message.
#'
#' @seealso [load_tree()], [sapflow()], [list_presets()]
#' @export
#'
#' @examples
#' load_probe()
#'
#' # Another bundled preset, and one with a setting changed
#' load_probe("implexx_ix_sf30")$needle_diameter_mm
#' load_probe("symmetrical", overrides = list(heat_pulse_duration_s = 3))
#'
#' # Your own YAML file, here the file of a bundled preset
#' presets <- list_presets("probe")
#' load_probe(presets$file[1])
load_probe <- function(probe = "symmetrical", overrides = NULL) {
  load_settings(probe, overrides, "probe")
}

#' Fill in what a probe file leaves out
#'
#' @param settings Tidy list of probe settings.
#' @param label Name of the file, for messages.
#' @return `settings`, complete.
#' @keywords internal
#' @noRd
complete_probe <- function(settings, label) {
  needed <- c("upstream_distance_mm", "downstream_distance_mm")
  missing <- setdiff(needed, names(settings))
  if (length(missing) > 0) {
    stop("The probe settings in ", label, " need ", paste(missing, collapse = " and "),
         ".", call. = FALSE)
  }

  spec <- probe_file_spec()$probe
  numbers <- names(spec)[spec != "text"]
  absent <- setdiff(numbers, names(settings))
  if (length(absent) > 0) {
    raw <- read_settings_file("symmetrical", "probe")
    usual <- check_settings_values(raw, probe_file_spec(), "the symmetrical preset")$probe
    settings[absent] <- usual[absent]
    message("Not in ", label, ", so taken from the symmetrical preset: ",
            paste(absent, "=", vapply(settings[absent], format, character(1)),
                  collapse = ", "), ".")
    settings <- settings[intersect(names(spec), names(settings))]
  }
  settings
}

#' Probe settings from what the user gave sapflow()
#'
#' @param probe `NULL`, a `probe_settings` object, or a path, preset name or
#'   list.
#' @return A `probe_settings` object or `NULL`.
#' @keywords internal
#' @noRd
as_probe <- function(probe) {
  if (is.null(probe)) return(NULL)
  if (inherits(probe, "probe_settings")) return(tidy_settings(probe, "probe"))
  load_settings(probe, NULL, "probe")
}

#' Needle spacing used in the velocity equations
#'
#' @param probe A `probe_settings` object, or `NULL`.
#' @return Mean distance from the heater to the two needles, cm, or `NULL`.
#' @keywords internal
#' @noRd
probe_spacing_cm <- function(probe) {
  if (is.null(probe)) return(NULL)
  mean(c(probe$upstream_distance_mm / 10, probe$downstream_distance_mm / 10))
}

#' @export
#' @rdname load_probe
#' @param x A `probe_settings` object.
#' @param ... Unused.
print.probe_settings <- function(x, ...) {
  cat("<probe settings>", x$name %||% "", "\n")
  print_settings_values(x[setdiff(names(x), "name")])
  invisible(x)
}
