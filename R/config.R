# Analysis settings: package defaults, then a user's YAML or list, then
# function arguments. The result lives in x$config, so there is no global
# state. Design: knowledge_docs/function_reasoning/20261130_rebuild_04_import_history_docs.md

#' Cache for files read once per session
#' @keywords internal
#' @noRd
.sapfluxr_cache <- new.env(parent = emptyenv())

#' Package default analysis settings
#'
#' Read from `inst/configurations/analysis_defaults.yaml` once per session.
#'
#' @return Nested list.
#' @keywords internal
#' @noRd
config_defaults <- function() {
  if (is.null(.sapfluxr_cache$config_defaults)) {
    path <- system.file("configurations", "analysis_defaults.yaml",
                        package = "sapfluxr")
    if (!nzchar(path)) {
      stop("The package's default analysis settings file is missing.",
           call. = FALSE)
    }
    .sapfluxr_cache$config_defaults <- yaml::read_yaml(path)
  }
  .sapfluxr_cache$config_defaults
}

#' Resolve the analysis settings
#'
#' Merges the package defaults, then `user`, then `overrides`. A setting the
#' defaults do not define is an error, so a misspelt one never passes silently.
#'
#' @param user `NULL`, a named list, or the path of a YAML file.
#' @param overrides Named list applied last.
#' @return Nested list of settings.
#' @keywords internal
#' @noRd
resolve_config <- function(user = NULL, overrides = list()) {
  defaults <- config_defaults()

  label <- "`config`"
  if (is.character(user) && length(user) == 1) {
    if (!file.exists(user)) {
      stop("Analysis settings file not found: ", user, call. = FALSE)
    }
    label <- paste0("'", basename(user), "'")
    user <- yaml::read_yaml(user)
  }
  user <- user %||% list()
  if (!is.list(user)) {
    stop("`config` must be a named list or the path of a YAML file.",
         call. = FALSE)
  }

  unknown <- unique(c(unknown_keys(user, defaults), unknown_keys(overrides, defaults)))
  if (length(unknown) > 0) {
    # Compared by the last part of the path, so a setting under the wrong
    # section is found too.
    known <- setting_paths(defaults)
    hints <- vapply(unknown, function(path) {
      last <- function(p) sub(".*\\.", "", p)
      near <- known[last(known) %in% similar_names(last(path), unique(last(known)))]
      if (length(near) == 0L) "" else
        paste0(" (did you mean ", paste0("`", utils::head(near, 3), "`", collapse = " or "), "?)")
    }, character(1))
    stop("Unknown analysis setting", if (length(unknown) > 1) "s", " in ", label, ": ",
         paste0("`", unknown, "`", hints, collapse = ", "), ".", call. = FALSE)
  }

  merge_config(merge_config(defaults, user), overrides)
}

#' Merge one settings list into another
#'
#' Lists are merged by name, recursively. Any other value replaces the base
#' value whole. Names not in `base` are ignored.
#'
#' @param base Nested list.
#' @param new Nested list.
#' @return Nested list.
#' @keywords internal
#' @noRd
merge_config <- function(base, new) {
  for (name in intersect(names(new), names(base))) {
    if (is.list(base[[name]]) && is.list(new[[name]]) &&
        !is.null(names(base[[name]]))) {
      base[[name]] <- merge_config(base[[name]], new[[name]])
    } else {
      base[name] <- list(new[[name]])
    }
  }
  base
}

#' Keys in a settings list that the defaults do not define
#'
#' @param new Nested list.
#' @param base Nested list of defaults.
#' @param prefix Dotted path of the current level.
#' @return Character vector of dotted paths.
#' @keywords internal
#' @noRd
unknown_keys <- function(new, base, prefix = "") {
  if (!is.list(new) || length(new) == 0) return(character())
  keys <- character()
  for (name in names(new)) {
    path <- paste0(prefix, name)
    if (!name %in% names(base)) {
      keys <- c(keys, path)
    } else if (is.list(new[[name]]) && is.list(base[[name]]) &&
               !is.null(names(base[[name]]))) {
      keys <- c(keys, unknown_keys(new[[name]], base[[name]], paste0(path, ".")))
    }
  }
  keys
}

#' Dotted paths of every setting in a settings list
#'
#' @param settings Nested list.
#' @param prefix Dotted path of the current level.
#' @return Character vector, sections included.
#' @keywords internal
#' @noRd
setting_paths <- function(settings, prefix = "") {
  unlist(lapply(names(settings), function(name) {
    path <- paste0(prefix, name)
    value <- settings[[name]]
    c(path, if (is.list(value) && !is.null(names(value))) {
      setting_paths(value, paste0(path, "."))
    })
  }))
}

#' Look up one setting
#'
#' @param x A `sapflow` object or a settings list.
#' @param path Dotted path, for example `"baseline.method"`.
#' @param default Value returned when the setting is not defined. When
#'   missing, an undefined setting is an error.
#' @return The setting's value.
#' @keywords internal
#' @noRd
config_value <- function(x, path, default) {
  config <- if (inherits(x, "sapflow")) x$config else x
  value <- config
  for (part in strsplit(path, ".", fixed = TRUE)[[1]]) {
    if (!is.list(value) || !part %in% names(value)) {
      if (missing(default)) {
        stop("Configuration key '", path, "' is not defined.", call. = FALSE)
      }
      return(default)
    }
    value <- value[[part]]
  }
  value
}

#' Use an argument, or the configured value when it is NULL
#'
#' Step functions give settings a default of `NULL`, meaning "use the
#' configured value".
#'
#' @param value Argument value.
#' @param x A `sapflow` object or settings list.
#' @param path Dotted path of the setting.
#' @return `value`, or the configured setting when `value` is `NULL`.
#' @keywords internal
#' @noRd
resolve_arg <- function(value, x, path) {
  if (is.null(value)) config_value(x, path) else value
}

#' Get a package-default analysis setting by dotted key
#'
#' @param key Dot-separated path, for example `"becker_edwards.a0"`.
#' @return The setting's value.
#' @keywords internal
#' @noRd
get_analysis_param <- function(key) {
  config_value(config_defaults(), key)
}

#' A short checksum of a settings list
#'
#' Hashes the settings written as R code (17 significant digits), so the
#' same settings give the same checksum on any computer.
#'
#' @param settings Nested list.
#' @return Eight hexadecimal characters.
#' @keywords internal
#' @noRd
settings_hash <- function(settings) {
  text <- paste(deparse(settings, control = c("keepNA", "keepInteger", "niceNames",
                                               "showAttributes", "digits17")),
                collapse = "\n")
  path <- tempfile(fileext = ".txt")
  on.exit(unlink(path))
  writeBin(charToRaw(enc2utf8(text)), path)
  substr(unname(tools::md5sum(path)), 1, 8)
}

#' Check that a script runs with the settings it was written for
#'
#' [write_script()] puts a call to this function at the top of every script.
#' It warns when the installed sapfluxr is a different version from the one
#' the analysis was run with, or when the package's default analysis settings
#' have changed since. Settings written in the script, or in its settings
#' file, are still used as written; anything else comes from the installed
#' package, so the results may differ. To reproduce them exactly, install the
#' sapfluxr version named in the warning.
#'
#' @param version The sapfluxr version the analysis was run with.
#' @param defaults Checksum of the package default settings at that time.
#' @param settings_file Optional path of the script's settings file. When
#'   given, the warning names the settings the file lacks, which then come
#'   from the installed defaults, and those it has that the installed version
#'   no longer uses.
#' @return `TRUE` (invisibly) when the version and defaults match, otherwise
#'   `FALSE` (invisibly) after a warning.
#' @seealso [write_script()]
#' @export
#'
#' @examples
#' # A script written today checks cleanly:
#' check_settings(version = as.character(utils::packageVersion("sapfluxr")),
#'                defaults = sapfluxr:::settings_hash(sapfluxr:::config_defaults()))
check_settings <- function(version, defaults, settings_file = NULL) {
  if (!is.character(version) || length(version) != 1L || is.na(version)) {
    stop("`version` must be a single version number, such as \"1.0.0\".", call. = FALSE)
  }
  if (!is.character(defaults) || length(defaults) != 1L || is.na(defaults)) {
    stop("`defaults` must be the checksum written by write_script().", call. = FALSE)
  }
  installed <- as.character(utils::packageVersion("sapfluxr"))
  problems <- character()
  if (!identical(version, installed)) {
    problems <- c(problems, sprintf(
      "it was written for sapfluxr %s, and %s is installed", version, installed
    ))
  }
  if (!identical(defaults, settings_hash(config_defaults()))) {
    detail <- "the package's default settings have changed since it was written"
    if (!is.null(settings_file) && file.exists(settings_file)) {
      pinned <- yaml::read_yaml(settings_file)
      missing_keys <- unknown_keys(config_defaults(), pinned)
      unused_keys <- unknown_keys(pinned, config_defaults())
      if (length(missing_keys) > 0) {
        detail <- paste0(detail, "; not in ", basename(settings_file),
                         ", so taken from the installed defaults: ",
                         paste(missing_keys, collapse = ", "))
      }
      if (length(unused_keys) > 0) {
        detail <- paste0(detail, "; in ", basename(settings_file),
                         " but no longer used: ", paste(unused_keys, collapse = ", "))
      }
    }
    problems <- c(problems, detail)
  }
  if (length(problems) == 0) return(invisible(TRUE))
  warning("This script may not reproduce the original analysis: ",
          paste(problems, collapse = "; and "), ".", call. = FALSE)
  invisible(FALSE)
}
