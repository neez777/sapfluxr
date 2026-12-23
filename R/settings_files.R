# Reading, checking and changing tree and probe settings.
#
# A settings file is YAML laid out in sections. Every name is checked against
# the specification below, so a misspelt name or a value of the wrong kind stops
# with a message instead of being ignored. Names are unique across sections, so
# a setting can be changed by its name alone.
# Design: knowledge_docs/function_reasoning/20261223_settings_files_reasoning.md

#' What a tree file can hold
#'
#' @return Named list of sections, each a named character vector of the kind of
#'   value each setting takes (see `settings_value()`).
#' @keywords internal
#' @noRd
tree_file_spec <- function() {
  list(
    tree = c(id = "text", species = "text", dbh_cm = "positive",
             bark_at_dbh_cm = "size", bark_at_probe_cm = "size",
             sapwood_thickness_cm = "positive"),
    site = c(latitude = "number", longitude = "number", timezone = "text"),
    wood = c(fresh_weight_g = "positive", dry_weight_g = "positive",
             fresh_volume_cm3 = "positive", dry_density_kg_m3 = "positive",
             fresh_density_kg_m3 = "positive", thermal_diffusivity_cm2_s = "positive",
             temperature_c = "number"),
    installation = c(drill_bit_diameter_mm = "positive", wound_addition_mm = "size",
                     installed = "date", removed = "date",
                     final_wound_diameter_mm = "positive", reinstalled = "dates",
                     wound_when_removed_mm = "positives", wound_diameter_mm = "positives")
  )
}

#' What a probe file can hold
#'
#' @return As `tree_file_spec()`, with one section.
#' @keywords internal
#' @noRd
probe_file_spec <- function() {
  list(
    probe = c(name = "text", description = "text", manufacturer = "text",
              model = "text", upstream_distance_mm = "positive",
              downstream_distance_mm = "positive", needle_length_mm = "positive",
              needle_diameter_mm = "positive", inner_sensor_from_tip_mm = "size",
              outer_sensor_from_tip_mm = "size", spacer_thickness_mm = "size",
              heat_pulse_duration_s = "positive")
  )
}

#' The specification for a kind of settings file
#'
#' @param kind `"tree"` or `"probe"`.
#' @return Named list of sections.
#' @keywords internal
#' @noRd
settings_spec <- function(kind) {
  switch(kind, tree = tree_file_spec(), probe = probe_file_spec())
}

#' Load tree or probe settings
#'
#' @param source Preset name, file path, or list laid out like the file.
#' @param overrides `NULL` or a named list of settings to change.
#' @param kind `"tree"` or `"probe"`.
#' @return A `tree_settings` (without `derived`) or `probe_settings` object, with
#'   the preset name or path in attribute `source` (`NULL` for a list).
#' @keywords internal
#' @noRd
load_settings <- function(source, overrides, kind) {
  raw <- read_settings_file(source, kind)
  label <- attr(raw, "label")
  attr(raw, "label") <- NULL
  values <- check_settings_values(raw, settings_spec(kind), label)
  values <- apply_settings_overrides(values, overrides, settings_spec(kind))
  if (kind == "probe") values <- complete_probe(values$probe, label)
  structure(values, class = paste0(kind, "_settings"),
            source = if (is.character(source)) preset_or_path(source, kind))
}

#' Check settings that may have been changed since they were loaded
#'
#' @param settings A `tree_settings` or `probe_settings` object.
#' @param kind `"tree"` or `"probe"`.
#' @return The object, checked and tidied, without `derived`.
#' @keywords internal
#' @noRd
tidy_settings <- function(settings, kind) {
  label <- paste("the", kind, "settings given")
  values <- check_settings_values(settings_sections(settings), settings_spec(kind), label)
  if (kind == "probe") values <- complete_probe(values$probe, label)
  structure(values, class = paste0(kind, "_settings"), source = attr(settings, "source"))
}

#' Settings as a plain list laid out like the file
#'
#' @param settings A `tree_settings` or `probe_settings` object.
#' @return Named list of sections, without anything calculated.
#' @keywords internal
#' @noRd
settings_sections <- function(settings) {
  is_probe <- inherits(settings, "probe_settings")
  attributes(settings) <- list(names = names(settings))
  if (is_probe) return(list(probe = settings))
  settings$derived <- NULL
  settings
}

#' Read a settings file, preset or list
#'
#' A file of that name is used before a preset of the same name.
#'
#' @param source Preset name, file path or list.
#' @param kind `"tree"` or `"probe"`.
#' @return The list as read, with a name for messages in attribute `label`.
#' @keywords internal
#' @noRd
read_settings_file <- function(source, kind) {
  if (is.list(source)) {
    return(structure(as.list(source), label = paste0("the `", kind, "` list")))
  }
  if (!is.character(source) || length(source) != 1L || is.na(source)) {
    stop("`", kind, "` must be the path of a YAML file, a preset name, or a list ",
         "laid out like the file.", call. = FALSE)
  }

  path <- source
  if (!file.exists(path)) {
    path <- system.file("configurations", paste0(kind, "_", source, ".yaml"),
                        package = "sapfluxr")
    if (!nzchar(path)) {
      stop("There is no ", kind, " file '", source, "' (looked in '", getwd(),
           "'). Give the path of a YAML file, or one of the presets: ",
           paste(list_presets(kind)$name, collapse = ", "), ".", call. = FALSE)
    }
  }
  values <- tryCatch(yaml::read_yaml(path), error = function(e) {
    stop("Could not read '", source, "': ", conditionMessage(e), call. = FALSE)
  })
  if (!is.list(values)) {
    stop("'", source, "' holds no settings.", call. = FALSE)
  }
  structure(values, label = paste0("'", basename(source), "'"))
}

#' Check settings against their specification
#'
#' Reports every problem at once: unknown sections and names, names under the
#' wrong section, and values of the wrong kind.
#'
#' @param values List of sections, each holding settings.
#' @param spec From `settings_spec()`.
#' @param label Where the settings came from, for messages.
#' @return List with every section of `spec`, in its order, holding the settings
#'   that have a value, in its order. `description` comes first when there is
#'   one. Numbers are always double, so equal settings are identical.
#' @keywords internal
#' @noRd
check_settings_values <- function(values, spec, label) {
  other <- if ("tree" %in% names(spec)) "probe" else "tree"
  if (other %in% names(values)) {
    stop("This is a ", other, " file, not a ", setdiff(c("tree", "probe"), other),
         " file: ", label, ". Give it to `", other, "` instead.", call. = FALSE)
  }

  problems <- character()
  known <- unlist(lapply(spec, names), use.names = FALSE)
  section_of <- rep(names(spec), lengths(spec))
  names(section_of) <- known
  out <- list()

  has_description <- "tree" %in% names(spec)
  if (has_description && !is.null(values$description)) {
    text <- settings_value(values$description, "text")
    if (is.null(text$problem)) out$description <- text$value else {
      problems <- c(problems, paste0("`description` ", text$problem))
    }
  }

  allowed <- c(if (has_description) "description", names(spec))
  for (name in setdiff(names(values), allowed)) {
    problems <- c(problems, if (name %in% known) {
      paste0("`", name, "` belongs under `", section_of[[name]], "`")
    } else {
      paste0("`", name, "` is not a section", did_you_mean(name, c(allowed, known)))
    })
  }
  if (is.null(names(values)) && length(values) > 0) {
    problems <- c(problems, "it is not laid out as named sections")
  }

  for (section in names(spec)) {
    out[[section]] <- list()
    given <- values[[section]]
    if (is.null(given)) next
    if (length(given) > 0 && (!is.list(given) || is.null(names(given)))) {
      problems <- c(problems, paste0("`", section, "` needs named settings under it"))
      next
    }
    for (name in setdiff(names(given), names(spec[[section]]))) {
      problems <- c(problems, if (name %in% known) {
        paste0("`", name, "` belongs under `", section_of[[name]], "`, not `", section, "`")
      } else {
        paste0("`", name, "` (under `", section, "`) is not a setting",
               did_you_mean(name, known))
      })
    }
    for (name in intersect(names(spec[[section]]), names(given))) {
      checked <- settings_value(given[[name]], spec[[section]][[name]])
      if (!is.null(checked$problem)) {
        problems <- c(problems, paste0("`", name, "` ", checked$problem))
      } else if (!is.null(checked$value)) {
        out[[section]][[name]] <- checked$value
      }
    }
  }

  if (length(problems) > 0) {
    stop("Problem", if (length(problems) > 1) "s", " in ", label, ":\n",
         bullets(paste0(problems, ".")), call. = FALSE)
  }
  out
}

#' Check and tidy one setting's value
#'
#' @param value The value read or given. `NULL`, and a blank or missing single
#'   value, mean "not set".
#' @param kind `"text"`; `"number"`, `"positive"` or `"size"` (zero or more);
#'   `"positives"` (a vector, `NA` allowed); `"date"` or `"dates"` (text such as
#'   `2024-09-02` or `2024-09-02 10:30`, kept as text; or `Date` or `POSIXct`).
#' @return List with `value` (`NULL` when not set) or `problem` (text to follow
#'   the setting's name).
#' @keywords internal
#' @noRd
settings_value <- function(value, kind) {
  if (is.list(value) && is.null(names(value))) {
    # A blank in a YAML list is NULL: keep its place.
    value <- unlist(lapply(value, function(v) if (is.null(v)) NA else v))
  }
  blank <- length(value) == 0L ||
    (length(value) == 1L && !is.list(value) &&
       (is.na(value) || (is.character(value) && !nzchar(trimws(value)))))
  if (blank) return(list(value = NULL))
  wrong <- function(expected) {
    shown <- truncate_text(paste(format(unlist(value)), collapse = ", "), 40)
    list(problem = paste0("must be ", expected, ", not '", shown, "'"))
  }

  several <- kind %in% c("positives", "dates")
  expected <- switch(
    kind,
    text = "text", number = "a number", positive = "a number more than 0",
    size = "a number, 0 or more", positives = "numbers more than 0",
    date = "a date such as 2024-09-02 or 2024-09-02 10:30",
    dates = "dates such as 2024-09-02 or 2024-09-02 10:30"
  )
  if (is.list(value) || (!several && length(value) != 1L)) return(wrong(expected))

  if (kind == "text") return(list(value = as.character(value)))
  if (kind %in% c("date", "dates")) {
    if (inherits(value, c("Date", "POSIXct"))) return(list(value = value))
    readable <- is.character(value) &&
      all(grepl("^\\d{4}-\\d{2}-\\d{2}([ T]\\d{2}:\\d{2}(:\\d{2})?)?$", value)) &&
      !anyNA(as.Date(substr(value, 1, 10), format = "%Y-%m-%d"))
    return(if (readable) list(value = value) else wrong(expected))
  }
  low <- switch(kind, number = -Inf, size = 0, .Machine$double.xmin)
  usable <- is.numeric(value) && all(is.na(value) | (is.finite(value) & value >= low))
  if (usable) list(value = as.numeric(value)) else wrong(expected)
}

#' Change settings by name
#'
#' @param values Checked list of sections.
#' @param overrides `NULL` or a named list, setting = value; `NULL` removes one.
#' @param spec From `settings_spec()`.
#' @return `values` with the changes, checked.
#' @keywords internal
#' @noRd
apply_settings_overrides <- function(values, overrides, spec) {
  if (length(overrides) == 0L) return(values)
  if (!is.list(overrides) || is.null(names(overrides)) ||
      any(!nzchar(names(overrides)))) {
    stop("`overrides` must be a named list of settings.", call. = FALSE)
  }
  known <- unlist(lapply(spec, names), use.names = FALSE)
  if ("tree" %in% names(spec)) known <- c(known, "description")
  unknown <- setdiff(names(overrides), known)
  if (length(unknown) > 0) {
    stop("Unknown setting", if (length(unknown) > 1) "s", " in `overrides`: ",
         paste0("`", unknown, "`", vapply(unknown, did_you_mean, character(1),
                                          choices = known), collapse = ", "),
         ".", call. = FALSE)
  }
  for (name in names(overrides)) {
    section <- names(spec)[vapply(spec, function(s) name %in% names(s), logical(1))]
    if (length(section) == 0L) {
      values[name] <- list(overrides[[name]])
    } else {
      values[[section]][name] <- list(overrides[[name]])
    }
  }
  check_settings_values(values, spec, "`overrides`")
}

#' The overrides that turn one set of settings into another
#'
#' @param from,to `tree_settings` or `probe_settings` objects of the same kind.
#' @return Named list for `apply_settings_overrides()`, with `NULL` for a setting
#'   that only `from` has. Empty when they are the same.
#' @keywords internal
#' @noRd
settings_overrides_between <- function(from, to) {
  flat <- function(settings) {
    sections <- settings_sections(settings)
    c(sections["description"][!is.null(sections$description)],
      unlist(unname(sections[setdiff(names(sections), "description")]),
             recursive = FALSE))
  }
  was <- flat(from)
  now <- flat(to)
  changed <- list()
  for (name in union(names(now), names(was))) {
    if (!identical(was[[name]], now[[name]])) changed[name] <- list(now[[name]])
  }
  changed
}

#' "Did you mean" text for a name that isn't known
#'
#' @param name The name given.
#' @param choices The names that are known.
#' @return Text to follow the name, empty when nothing is close.
#' @keywords internal
#' @noRd
did_you_mean <- function(name, choices) {
  near <- similar_names(name, choices)
  if (length(near) == 0L) return("")
  paste0(" (did you mean ", paste0("`", near, "`", collapse = " or "), "?)")
}

#' Setting names close to one that isn't known
#'
#' @param name The name given.
#' @param choices The names that are known.
#' @return Up to three of `choices`: those containing `name`, else the nearest
#'   by spelling, else those sharing its first word.
#' @keywords internal
#' @noRd
similar_names <- function(name, choices) {
  near <- choices[grepl(name, choices, fixed = TRUE)]
  if (length(near) == 0L) {
    distance <- utils::adist(name, choices, ignore.case = TRUE)[1, ]
    near <- choices[order(distance)][sort(distance) <= max(2, nchar(name) / 4)]
  }
  if (length(near) == 0L) {
    near <- choices[sub("_.*", "", choices) == sub("_.*", "", name)]
  }
  utils::head(near, 3)
}

#' Print settings by section
#'
#' @param settings A settings object.
#' @param spec From `settings_spec()`.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
print_settings_sections <- function(settings, spec) {
  for (section in names(spec)) {
    if (length(settings[[section]]) == 0L) next
    cat(section, "\n", sep = "")
    print_settings_values(settings[[section]])
  }
  invisible(NULL)
}

#' Print named values, one to a line
#'
#' @param values Named list.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
print_settings_values <- function(values) {
  text <- vapply(values, function(v) {
    paste(if (is.numeric(v)) signif(v, 5) else format(v), collapse = ", ")
  }, character(1))
  cat(paste0("  ", format(names(values)), "  ", text), sep = "\n")
  invisible(NULL)
}
