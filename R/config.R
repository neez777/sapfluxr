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
#' Merges the package defaults, then `user`, then `overrides`. Keys that the
#' defaults do not define are dropped with a warning, so a misspelt setting
#' never passes silently.
#'
#' @param user `NULL`, a named list, or the path of a YAML file.
#' @param overrides Named list applied last.
#' @return Nested list of settings.
#' @keywords internal
#' @noRd
resolve_config <- function(user = NULL, overrides = list()) {
  defaults <- config_defaults()

  if (is.character(user) && length(user) == 1) {
    if (!file.exists(user)) {
      stop("Configuration file not found: ", user, call. = FALSE)
    }
    user <- yaml::read_yaml(user)
  }
  user <- user %||% list()
  if (!is.list(user)) {
    stop("`config` must be a named list or the path of a YAML file.",
         call. = FALSE)
  }

  unknown <- c(unknown_keys(user, defaults), unknown_keys(overrides, defaults))
  if (length(unknown) > 0) {
    warning("Unknown configuration key(s) ignored: ",
            paste(unique(unknown), collapse = ", "), ".", call. = FALSE)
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
