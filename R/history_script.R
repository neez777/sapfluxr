# Step registry, processing history and script generation.
#
# Every exported step starts with begin_step() (prerequisites, rerun
# invalidation) and ends with record_step(). write_script() turns the recorded
# history back into runnable R code, so the Shiny app never writes code text.
# Design: knowledge_docs/function_reasoning/20261130_rebuild_02_pipeline.md and
# 20261130_rebuild_04_import_history_docs.md

# ---------------------------------------------------------------------------
# Registry
# ---------------------------------------------------------------------------

#' Pipeline steps, their order, outputs and prerequisites
#'
#' @return Named list; each element has `order` (number), `columns` (velocity
#'   columns written), `slots` (object slots written), optionally
#'   `flux_parts` (elements of `x$flux` written) and `requires` (a function of
#'   the object returning unmet prerequisites as sentences).
#' @keywords internal
#' @noRd
step_registry <- function() {
  needs_velocity <- function(x) {
    if (is.null(x$velocity)) "there are no velocities yet: run calc_velocity() first." else character()
  }
  needs_wood <- function(x) {
    if (is.null(x$tree$wood)) "wood properties are not set: supply `wood` to sapflow()." else character()
  }
  diagnostics <- velocity_schema()$column[velocity_schema()$group == "diagnostic"]

  list(
    sapflow = list(order = 0, columns = character(), slots = character(),
                   requires = function(x) character()),
    calc_velocity = list(
      order = 10, columns = c("vh_raw_cm_hr", diagnostics), slots = "velocity",
      requires = function(x) {
        has_ratio <- !is.null(x$velocity) && "temp_ratio" %in% names(x$velocity)
        if (is.null(x$pulses) && !has_ratio) {
          "it needs raw temperature traces, or imported velocities with a temperature ratio."
        } else character()
      }),
    flag_quality = list(order = 20, columns = character(), slots = "checks",
                        requires = needs_velocity),
    exclude_points = list(order = 25, columns = character(), slots = character(),
                          requires = needs_velocity),
    fill_gaps = list(order = 30, columns = "vh_filled_cm_hr", slots = character(),
                     requires = needs_velocity),
    find_zero_flow = list(order = 40, columns = character(), slots = "zero_flow",
                          requires = needs_velocity),
    correct_spacing = list(
      order = 50,
      columns = c("vh_spacing_cm_hr", "spacing_a", "spacing_b", "zero_offset_cm_hr"),
      slots = character(),
      requires = function(x) {
        if (is.null(x$zero_flow)) "it needs zero-flow anchors: run find_zero_flow() first." else character()
      }),
    correct_wound = list(
      order = 60,
      columns = c("vh_wound_cm_hr", "wound_b", "wound_diameter_cm", "peclet"),
      slots = character(),
      requires = needs_velocity),
    calibrate_methods = list(
      order = 70, columns = "vh_cal_cm_hr", slots = "calibration",
      requires = function(x) {
        if (length(x$capabilities$methods) < 2) {
          "it needs at least two velocity methods (for example HRM and MHR)."
        } else character()
      }),
    apply_sdma = list(
      order = 80, columns = c("vh_sdma_cm_hr", "sdma_source"), slots = character(),
      requires = function(x) {
        if (is.null(x$calibration)) "it needs a calibration: run calibrate_methods() first." else character()
      }),
    calc_flux_density = list(order = 90, columns = character(), slots = "flux",
                             requires = function(x) c(needs_velocity(x), needs_wood(x))),
    integrate_flux = list(
      order = 100, columns = character(), slots = character(),
      flux_parts = c("tree", "areas"),
      requires = function(x) {
        c(if (is.null(x$flux$density)) "it needs sap flux density: run calc_flux_density() first.",
          if (is.null(x$tree$probe)) "the probe configuration is not set: supply `probe` to sapflow().")
      }),
    aggregate_flux = list(
      order = 110, columns = character(), slots = character(),
      flux_parts = c("daily", "hourly"),
      requires = function(x) {
        if (is.null(x$flux$tree)) "it needs whole-tree flow: run integrate_flux() first." else character()
      })
  )
}

#' Which pipeline steps have run and which can run next
#'
#' Reports, for each processing step, whether it has been applied to the
#' object and whether its prerequisites are met. A step that is not ready
#' gives the reason, for example "it needs at least two velocity methods" for
#' calibration on data with HRM only. The Shiny app uses this to mark finished
#' steps and to explain why a page is unavailable.
#'
#' @param x A `sapflow` object.
#' @return A tibble with one row per step, in pipeline order: `step` (function
#'   name), `done` (applied and still current), `ready` (prerequisites met) and
#'   `reason` (why it is not ready; empty when ready).
#' @seealso [steps()]
#' @export
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:1 * 1800,
#'   pulse_id = 1:2, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = c(1.2, 1.4)
#' )
#' pipeline_status(sapflow(velocity = vh))
pipeline_status <- function(x) {
  check_sapflow(x)
  registry <- step_registry()
  exported <- getNamespaceExports("sapfluxr")
  registry <- registry[names(registry) != "sapflow" & names(registry) %in% exported]
  registry <- registry[order(vapply(registry, function(e) e$order, numeric(1)))]

  done <- history_steps(x)
  reasons <- vapply(registry, function(entry) {
    unmet <- entry$requires(x)
    if (length(unmet) == 0) "" else paste(unmet, collapse = " ")
  }, character(1))

  tibble::tibble(
    step = names(registry),
    done = names(registry) %in% done,
    ready = !nzchar(reasons),
    reason = unname(reasons)
  )
}

#' Names of the steps in the history, in order
#'
#' @param x A `sapflow` object.
#' @return Character vector.
#' @keywords internal
#' @noRd
history_steps <- function(x) {
  vapply(x$history, function(e) e$step, character(1))
}

# ---------------------------------------------------------------------------
# Starting, recording and undoing steps
# ---------------------------------------------------------------------------

#' Prepare to run a step
#'
#' Checks the step's prerequisites, then removes the results of this step and
#' every later step if they have already run, warning which were removed.
#'
#' @param x A `sapflow` object.
#' @param step Step name in `step_registry()`.
#' @param append When `TRUE`, the step adds to its own earlier results (for
#'   example extra zero-flow anchors), so only later steps are removed.
#' @return `x`, ready for the step to run.
#' @keywords internal
#' @noRd
begin_step <- function(x, step, append = FALSE) {
  check_sapflow(x)
  registry <- step_registry()
  entry <- registry[[step]]
  if (is.null(entry)) stop("Unknown step '", step, "'.", call. = FALSE)

  unmet <- entry$requires(x)
  if (length(unmet) > 0) {
    stop(step, "() can't run yet:\n", bullets(unmet), call. = FALSE)
  }

  done <- history_steps(x)
  orders <- vapply(done, function(s) registry[[s]]$order, numeric(1))
  later <- if (append) orders > entry$order else orders >= entry$order
  later <- later & done != "sapflow"

  if (any(later)) {
    removed <- unique(done[later])
    x <- invalidate_from(x, step, inclusive = !append)
    # Warned by record_step(), so a step that then fails says nothing.
    attr(x, "invalidated") <- list(step = step, removed = removed)
  }
  x
}

#' Remove the results of a step and every later step
#'
#' @param x A `sapflow` object.
#' @param step Step name.
#' @param inclusive Whether to remove `step` itself as well as later steps.
#' @return `x` with those steps' history entries, velocity columns, slots and
#'   flags removed, and `vh_cm_hr` and the flag columns rebuilt.
#' @keywords internal
#' @noRd
invalidate_from <- function(x, step, inclusive = TRUE) {
  registry <- step_registry()
  cutoff <- registry[[step]]$order
  done <- history_steps(x)
  orders <- vapply(done, function(s) registry[[s]]$order, numeric(1))
  remove <- (if (inclusive) orders >= cutoff else orders > cutoff) & done != "sapflow"
  removed <- unique(done[remove])

  for (name in removed) {
    entry <- registry[[name]]

    if (name == "calc_velocity" && identical(x$capabilities$input_type, "raw")) {
      x["velocity"] <- list(NULL)
      x$integrity["vh_raw_signature"] <- list(NULL)
    } else if (name == "calc_velocity") {
      # Imported velocities: keep the imported columns, restore the values.
      if (!is.null(x$velocity) && !is.null(x$integrity$imported_vh_raw)) {
        x$velocity$vh_raw_cm_hr <- x$integrity$imported_vh_raw
        x <- set_vh_raw_signature(x)
      }
    } else if (!is.null(x$velocity)) {
      x$velocity <- x$velocity[setdiff(names(x$velocity), entry$columns)]
    }

    for (slot in setdiff(entry$slots, "velocity")) x[slot] <- list(NULL)
    if (!is.null(x$flux)) {
      x$flux <- x$flux[setdiff(names(x$flux), entry$flux_parts)]
    }
    if (nrow(x$flags) > 0) x$flags <- x$flags[x$flags$step != name, , drop = FALSE]
  }

  x$history <- x$history[!remove]
  if (!is.null(x$velocity)) {
    x$velocity <- refresh_vh_current(x$velocity)
    x <- refresh_flags(x)
  }
  x
}

#' Record a step in the history
#'
#' @param x A `sapflow` object.
#' @param step Step name.
#' @param args Named list of the argument values the step used (evaluated
#'   values, not expressions), excluding the object itself.
#' @param inputs For [sapflow()] only: the calls that imported each data input.
#' @return `x` with the entry appended.
#' @keywords internal
#' @noRd
record_step <- function(x, step, args = list(), inputs = NULL) {
  invalidated <- attr(x, "invalidated")
  if (!is.null(invalidated)) {
    attr(x, "invalidated") <- NULL
    # Replacing a step's own earlier result is expected; only later steps lost
    # along with it are worth a warning.
    later <- setdiff(invalidated$removed, invalidated$step)
    if (length(later) > 0) {
      warning("Rerunning ", invalidated$step, "() removed the results of: ",
              paste(later, collapse = ", "), ".", call. = FALSE)
    }
  }
  entry <- list(
    step = step,
    args = args,
    inputs = inputs,
    time = Sys.time(),
    version = as.character(utils::packageVersion("sapfluxr"))
  )
  x$history <- c(x$history, list(entry))
  x
}

# ---------------------------------------------------------------------------
# Script generation
# ---------------------------------------------------------------------------

#' Write the analysis as an R script
#'
#' Turns the processing history of a `sapflow` object into a script that
#' repeats the analysis from the original files: the import calls, the
#' [sapflow()] call, then each step with the settings used. Steps that were
#' undone by rerunning an earlier step do not appear. The Shiny app exports
#' its scripts with this function too.
#'
#' Probe and wood objects are written as the [load_probe_config()] or
#' [load_wood_properties()] call that made them, with a bundled preset named
#' rather than given as a path inside the R library, and a YAML file of your
#' own written as its path. Before writing, each object is rebuilt from that
#' call and compared with the one the analysis used. An object changed after
#' loading (for example `probe$heat_pulse_duration <- 3`), or built in code,
#' can't be rebuilt that way: the script then has `NULL` in its place with a
#' comment saying why, and `write_script()` warns.
#'
#' Every setting a step recorded is written, including those equal to the
#' function's defaults, so a later change of default can't change a rerun.
#' The analysis settings (the package defaults merged with `sapflow(config = )`,
#' as held in the object) are pinned too: with a settings file, all of them
#' are written to it and the script reads it with `sapflow(config = )`;
#' without one, the script lists only the settings that differ from the
#' installed package defaults. The script starts with [check_settings()],
#' which warns when the installed sapfluxr version or its default settings
#' differ from those the analysis was run with.
#'
#' @param x A `sapflow` object.
#' @param file Optional path. When given, the script is written there, and
#'   the settings next to it (see `settings_file`).
#' @param settings_file Optional path for the analysis settings, written as
#'   YAML. The script refers to it by its file name, so run the script from
#'   the folder that holds it. Defaults to the script's name with
#'   `_settings.yaml` in place of `.R` when `file` is given; with neither, no
#'   file is written.
#' @return The script as a character vector of class `sapflow_script`
#'   (invisibly when `file` is given).
#' @seealso [steps()]
#' @export
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:1 * 1800,
#'   pulse_id = 1:2, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = c(1.2, 1.4)
#' )
#' x <- sapflow(velocity = vh, tree_id = "demo")
#' write_script(x)
write_script <- function(x, file = NULL, settings_file = NULL) {
  check_sapflow(x)
  history <- x$history
  if (length(history) == 0 || history[[1]]$step != "sapflow") {
    stop("The object has no recorded history to write.", call. = FALSE)
  }

  if (!is.null(file) && is.null(settings_file)) {
    settings_file <- paste0(sub("\\.[Rr]$", "", file), "_settings.yaml")
  }

  creation <- history[[1]]
  version <- creation$version
  defaults_hash <- creation$defaults %||% settings_hash(config_defaults())
  check_args <- list(version = version, defaults = defaults_hash)
  if (!is.null(settings_file)) check_args$settings_file <- basename(settings_file)
  lines <- c(
    paste0("# sapfluxr ", version, " analysis script for tree ", x$tree$tree_id),
    paste0("# Generated ", format(Sys.time(), "%Y-%m-%d %H:%M"),
           " from the object's processing history."),
    "library(sapfluxr)",
    strip_attributes(format_call("check_settings", check_args)),
    ""
  )

  inputs <- creation$inputs %||% list()
  for (name in names(inputs)) {
    call <- inputs[[name]]
    if (is.language(call)) {
      chain <- input_call_lines(call)
      chain[1] <- paste0(name, " <- ", chain[1])
      if (length(chain) > 1) {
        chain <- c(paste0(chain[1], " |>"),
                   paste0("  ", chain[-1], c(rep(" |>", length(chain) - 2), "")))
      }
      lines <- c(lines, chain)
    } else {
      lines <- c(lines, paste0("# ", name, " <- ...  (supply this data: it was not ",
                               "imported with a sapfluxr reader)"))
    }
  }

  input_args <- as.list(names(inputs))
  names(input_args) <- names(inputs)
  creation_args <- recorded_args(creation$args)
  creation_args$config <- NULL
  config_line <- NULL
  if (!is.list(x$config)) {
    # An object without resolved settings: keep what sapflow() was given.
    creation_args$config <- creation$args$config
  } else if (!is.null(settings_file)) {
    yaml::write_yaml(x$config, settings_file)
    creation_args$config <- basename(settings_file)
    config_line <- paste0("# The analysis settings are in ", basename(settings_file),
                          ": run this script from the folder that holds it.")
  } else {
    changes <- settings_changes(x$config, config_defaults())
    if (length(changes) > 0) {
      creation_args$config <- changes
      config_line <- paste0("# config: the settings that differ from the defaults of ",
                            "sapfluxr ", utils::packageVersion("sapfluxr"), ".")
    }
  }
  sapflow_args <- c(input_args, creation_args)
  sapflow_call <- format_call("sapflow", sapflow_args, symbols = names(inputs))
  notes <- attr(sapflow_call, "notes")
  lines <- c(lines, config_line, notes, paste0("x <- ", strip_attributes(sapflow_call)))

  later <- history[-1]
  if (length(later) > 0) {
    formatted <- lapply(later, function(e) {
      format_call(e$step, recorded_args(e$args))
    })
    calls <- vapply(formatted, strip_attributes, character(1))
    step_notes <- unlist(lapply(formatted, attr, "notes"))
    notes <- c(notes, step_notes)
    lines <- c(lines, step_notes, "x <- x |>",
               paste0("  ", calls, c(rep(" |>", length(calls) - 1), "")))
  }

  if (length(notes) > 0) {
    warning("The script can't rebuild everything the analysis used:\n",
            paste(sub("^# ", "* ", notes), collapse = "\n"), call. = FALSE)
  }

  script <- structure(lines, class = "sapflow_script")
  if (!is.null(file)) {
    writeLines(lines, file)
    return(invisible(script))
  }
  script
}

#' @export
#' @rdname write_script
#' @param ... Unused.
print.sapflow_script <- function(x, ...) {
  cat(unclass(x), sep = "\n")
  invisible(x)
}

#' The arguments a step recorded, for its call in a script
#'
#' Every recorded value is written, including one equal to the function's
#' default, so a later change of default can't change a rerun. `NULL` values
#' are dropped: they mean "use the analysis settings", which the script pins
#' separately.
#'
#' @param args Named list of argument values.
#' @return `args` without its `NULL` values.
#' @keywords internal
#' @noRd
recorded_args <- function(args) {
  if (length(args) == 0) return(list())
  args[!vapply(args, is.null, logical(1))]
}

#' Settings that differ from the defaults
#'
#' @param settings Nested list of analysis settings.
#' @param defaults Nested list of default settings.
#' @return Nested list holding only the settings in `settings` whose value is
#'   not identical to the default, or that the defaults do not have.
#' @keywords internal
#' @noRd
settings_changes <- function(settings, defaults) {
  out <- list()
  for (name in names(settings)) {
    value <- settings[[name]]
    default <- defaults[[name]]
    if (is.list(value) && is.list(default) && length(default) > 0 &&
        !is.null(names(default))) {
      inner <- settings_changes(value, default)
      if (length(inner) > 0) out[[name]] <- inner
    } else if (!name %in% names(defaults) || !identical(value, default)) {
      out[name] <- list(value)
    }
  }
  out
}

#' Format one function call as a string
#'
#' @param fn Function name.
#' @param args Named list of argument values.
#' @param symbols Names of arguments whose values are variable names to write
#'   unquoted.
#' @return Single string, with any notes about values that could not be
#'   written as code in attribute `notes`.
#' @keywords internal
#' @noRd
format_call <- function(fn, args, symbols = character()) {
  notes <- character()
  parts <- vapply(names(args), function(name) {
    if (name %in% symbols) return(paste0(name, " = ", args[[name]]))
    code <- deparse_arg(args[[name]])
    note <- attr(code, "note")
    if (!is.null(note)) notes <<- c(notes, paste0("# ", fn, "(", name, "): ", note))
    paste0(backtick_name(name), " = ", code)
  }, character(1))
  structure(paste0(fn, "(", paste(parts, collapse = ", "), ")"), notes = notes)
}

#' Drop all attributes from a string
#'
#' @param text Character vector.
#' @return The same text without attributes.
#' @keywords internal
#' @noRd
strip_attributes <- function(text) {
  attributes(text) <- NULL
  text
}

#' Quote a name with backticks when it is not syntactic
#'
#' @param name Character vector of names.
#' @return Character vector.
#' @keywords internal
#' @noRd
backtick_name <- function(name) {
  ifelse(make.names(name) == name, name, paste0("`", name, "`"))
}

#' Write a value as R code
#'
#' Covers the values steps record: atomic vectors, dates, date-times, data
#' frames, lists and configuration objects that came from a YAML file. For an
#' object that cannot be rebuilt from code, returns `"NULL"` with a `note`
#' attribute explaining why.
#'
#' @param value Value to write.
#' @return Single string of R code.
#' @keywords internal
#' @noRd
deparse_arg <- function(value) {
  if (is.null(value)) return("NULL")

  if (inherits(value, "R6")) return(deparse_settings_object(value))

  if (inherits(value, "POSIXct")) {
    tz <- attr(value, "tzone")
    tz <- if (is.null(tz) || !nzchar(tz[1])) "UTC" else tz[1]
    text <- format(value, "%Y-%m-%d %H:%M:%S", tz = tz)
    return(sprintf("as.POSIXct(%s, tz = %s)", deparse_atomic(text),
                   deparse_atomic(tz)))
  }
  if (inherits(value, "Date")) {
    return(sprintf("as.Date(%s)", deparse_atomic(format(value, "%Y-%m-%d"))))
  }
  if (is.factor(value)) value <- as.character(value)

  if (is.data.frame(value)) {
    cols <- vapply(value, deparse_arg, character(1))
    return(paste0("tibble::tibble(",
                  paste0(backtick_name(names(value)), " = ", cols, collapse = ", "),
                  ")"))
  }
  if (is.list(value)) {
    parts <- vapply(value, deparse_arg, character(1))
    names_in <- names(value)
    if (!is.null(names_in)) {
      parts <- ifelse(nzchar(names_in),
                      paste0(backtick_name(names_in), " = ", parts), parts)
    }
    return(paste0("list(", paste(parts, collapse = ", "), ")"))
  }
  if (is.atomic(value)) return(deparse_atomic(value))
  if (is.language(value)) return(paste(deparse(value), collapse = " "))

  stop("Can't write a value of class '", class(value)[1], "' as R code.",
       call. = FALSE)
}

#' The call that loads a probe or wood object, for scripts
#'
#' A bundled preset is written by name, so the script does not depend on
#' where the package is installed; anything else is written as given. `NULL`
#' arguments are left out.
#'
#' @param loader `"load_probe_config"` or `"load_wood_properties"`.
#' @param kind `"probe"` or `"wood"`, the preset type.
#' @param config_name The name or path given to the loader (`NULL` already
#'   replaced by the default preset).
#' @param ... The loader's other arguments.
#' @return A call.
#' @keywords internal
#' @noRd
settings_load_call <- function(loader, kind, config_name, ...) {
  args <- list(...)
  args <- args[!vapply(args, is.null, logical(1))]
  as.call(c(list(as.name(loader), preset_or_path(config_name, kind)), args))
}

#' A bundled preset's name, given its name or the path of its file
#'
#' @param config_name Name or path.
#' @param kind `"probe"` or `"wood"`.
#' @return The preset name when `config_name` is a bundled preset's file,
#'   otherwise `config_name` unchanged.
#' @keywords internal
#' @noRd
preset_or_path <- function(config_name, kind) {
  if (!is.character(config_name) || length(config_name) != 1L ||
      is.na(config_name) || !file.exists(config_name)) {
    return(config_name)
  }
  presets <- list_presets(kind)
  hit <- normalizePath(presets$file, winslash = "/", mustWork = FALSE) ==
    normalizePath(config_name, winslash = "/", mustWork = FALSE)
  if (any(hit)) presets$name[which(hit)[1]] else config_name
}

#' Write a probe or wood object as R code
#'
#' Rebuilds the object from the call that loaded it (or, for objects saved
#' before calls were recorded, from its YAML file) and compares every setting.
#' When they agree, writes that call; a user's own YAML file loaded with no
#' changes is written as its path, as [sapflow()] reads a path the same way.
#' When they disagree, or the object was built in code, writes `"NULL"` with
#' a `note`, so the script never rebuilds different values without saying so.
#'
#' A preset name alone is never written for an object: [sapflow()] replaces a
#' preset's heat pulse duration with the logger's, but not an object's, so
#' the script writes the loader call to keep the object's duration.
#'
#' @param value A `ProbeConfiguration` or `WoodProperties` object (any other
#'   R6 object gets a note).
#' @return Single string of R code, with attribute `note` when it is `"NULL"`.
#' @keywords internal
#' @noRd
deparse_settings_object <- function(value) {
  class_name <- class(value)[1]
  kind <- switch(class_name, ProbeConfiguration = "probe", WoodProperties = "wood", NULL)
  loader <- switch(class_name, ProbeConfiguration = "load_probe_config",
                   WoodProperties = "load_wood_properties", NULL)
  cannot <- function(why) {
    structure("NULL", note = paste0("the ", class_name, " object ", why,
                                    "; recreate it before running this script"))
  }
  if (is.null(loader)) return(cannot("can't be written as code"))

  call <- tryCatch(value$source_call, error = function(e) NULL)
  if (is.null(call)) {
    source <- tryCatch(value$yaml_source, error = function(e) NULL)
    if (is.character(source) && length(source) == 1L && !is.na(source) &&
        file.exists(source)) {
      call <- as.call(list(as.name(loader), preset_or_path(source, kind)))
    }
  }
  # Only a loader call with plain values is run here.
  if (!is.call(call) || !identical(call[[1]], as.name(loader)) ||
      any(vapply(as.list(call)[-1], is.language, logical(1)))) {
    return(cannot("was built in code, not loaded from a file"))
  }

  code <- paste(deparse(call, width.cutoff = 500L), collapse = " ")
  fresh <- tryCatch(suppressMessages(suppressWarnings(
    eval(call, asNamespace("sapfluxr"))
  )), error = function(e) e)
  if (inherits(fresh, "error")) {
    return(cannot(paste0("could not be rebuilt with ", code, " (",
                         conditionMessage(fresh), ")")))
  }
  changed <- settings_differences(fresh, value)
  if (length(changed) > 0) {
    return(cannot(paste0("holds settings that ", code, " does not give (",
                         paste(changed, collapse = ", "), ")")))
  }

  first <- if (length(call) >= 2L) call[[2]] else NULL
  if (length(call) == 2L && is.character(first) &&
      !first %in% list_presets(kind)$name) {
    return(deparse_atomic(first))
  }
  code
}

#' Settings that differ between two probe or wood objects
#'
#' Compares every field except where the object came from (`yaml_source`,
#' `source_call`); methods and calculated (active) fields are skipped.
#'
#' @param a,b R6 objects of the same class.
#' @return Names of the fields that are not identical.
#' @keywords internal
#' @noRd
settings_differences <- function(a, b) {
  settings_fields <- function(obj) {
    nms <- ls(obj)
    keep <- vapply(nms, function(n) {
      !bindingIsActive(n, obj) && !is.function(get(n, envir = obj))
    }, logical(1))
    setdiff(nms[keep], c("yaml_source", "source_call"))
  }
  fields <- union(settings_fields(a), settings_fields(b))
  fields[!vapply(fields, function(n) {
    identical(get0(n, envir = a, inherits = FALSE),
              get0(n, envir = b, inherits = FALSE))
  }, logical(1))]
}

#' Write an atomic vector as R code that recreates it exactly
#'
#' Uses the shortest form that reads back identically, falling back to 17
#' significant digits for doubles that need them.
#'
#' @param value Atomic vector (names kept, other attributes dropped).
#' @return Single string.
#' @keywords internal
#' @noRd
deparse_atomic <- function(value) {
  value_names <- names(value)
  attributes(value) <- NULL
  names(value) <- value_names

  control <- c("keepNA", "keepInteger", "niceNames")
  code <- paste(deparse(value, control = control), collapse = "")
  if (is.double(value) &&
      !identical(eval(parse(text = code), baseenv()), value)) {
    code <- paste(deparse(value, control = c(control, "digits17")), collapse = "")
  }
  code
}

# ---------------------------------------------------------------------------
# Preparation steps applied to imported data before sapflow()
# ---------------------------------------------------------------------------

#' Steps that may be chained onto a reader's call
#'
#' @return Character vector of function names.
#' @keywords internal
#' @noRd
input_chain_steps <- function() {
  c("select_deployment", "apply_clock_offset", "fix_clock_drift", "clean_dendro",
    "trim_to_days")
}

#' Record a preparation step on imported data
#'
#' Readers store the call that re-runs them in `attr(x, "sapfluxr_call")`.
#' Preparation steps applied before [sapflow()] (clock offset, drift, trimming)
#' wrap that call, so [write_script()] can write the whole chain. Data that
#' did not come from a sapfluxr reader are returned unchanged.
#'
#' @param from The data the step was applied to.
#' @param to The step's result.
#' @param fn Name of the step.
#' @param args Named list of the step's arguments; `NULL` entries are left
#'   out, and language objects are used as given.
#' @return `to`, with its `sapfluxr_call` attribute updated.
#' @keywords internal
#' @noRd
chain_call <- function(from, to, fn, args) {
  previous <- attr(from, "sapfluxr_call")
  if (!is.language(previous)) return(to)
  args <- args[!vapply(args, is.null, logical(1))]
  args <- lapply(args, function(value) {
    if (is.language(value)) value else str2lang(strip_attributes(deparse_arg(value)))
  })
  attr(to, "sapfluxr_call") <- as.call(c(list(as.name(fn), previous), args))
  to
}

#' Write a set of days as compact R code
#'
#' Runs of three or more consecutive days become `seq()` calls.
#'
#' @param dates `Date` vector.
#' @return A language object that recreates the sorted, unique days.
#' @keywords internal
#' @noRd
dates_call <- function(dates) {
  dates <- sort(unique(as.Date(dates)))
  run <- cumsum(c(1, diff(as.numeric(dates)) != 1))
  parts <- vapply(split(dates, run), function(d) {
    if (length(d) >= 3) {
      sprintf('seq(as.Date("%s"), as.Date("%s"), by = "day")',
              format(d[1]), format(d[length(d)]))
    } else {
      sprintf('as.Date(%s)', deparse_atomic(format(d, "%Y-%m-%d")))
    }
  }, character(1))
  str2lang(if (length(parts) == 1) parts else paste0("c(", paste(parts, collapse = ", "), ")"))
}

#' Split a chained input call into its reader and preparation steps
#'
#' @param call A reader call, possibly wrapped by `chain_call()`.
#' @return Character vector: the reader call, then each step without its
#'   data argument, ready to join with the native pipe.
#' @keywords internal
#' @noRd
input_call_lines <- function(call) {
  one_line <- function(cl) paste(deparse(cl, width.cutoff = 500L), collapse = " ")
  steps <- character()
  while (is.call(call) && length(call) >= 2 &&
         as.character(call[[1]])[1] %in% input_chain_steps() && is.call(call[[2]])) {
    steps <- c(one_line(call[-2]), steps)
    call <- call[[2]]
  }
  c(one_line(call), steps)
}
