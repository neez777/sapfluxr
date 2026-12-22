# The sapflow object: one tree's data, settings and processing history.
#
# Every pipeline step takes a sapflow object and returns it. Steps read only
# `vh_cm_hr` (the current best velocity) and write their own audit column, so
# `vh_raw_cm_hr` is never changed and the history can rebuild the analysis as
# a script. Design: knowledge_docs/function_reasoning/20261130_rebuild_01_data_model.md

# ---------------------------------------------------------------------------
# Schema
# ---------------------------------------------------------------------------

#' Columns allowed in the velocity table
#'
#' @return Data frame with `column`, `type`, `required` and `group`, one row
#'   per allowed column, in the order columns are kept.
#' @keywords internal
#' @noRd
velocity_schema <- function() {
  rows <- function(column, type, required, group) {
    data.frame(column = column, type = type, required = required,
               group = group, stringsAsFactors = FALSE)
  }
  rbind(
    rows(c("datetime", "pulse_id", "method", "sensor_position"),
         c("POSIXct", "integer", "character", "character"), TRUE, "identity"),
    rows(velocity_chain(), "double", c(TRUE, rep(FALSE, 5)), "velocity"),
    rows("vh_cm_hr", "double", TRUE, "velocity"),
    rows(c("quality_flag", "flag_reason"), "character", TRUE, "flag"),
    rows(c("spacing_a", "spacing_b", "zero_offset_cm_hr", "wound_b",
           "wound_diameter_cm", "peclet"), "double", FALSE, "correction"),
    rows("sdma_source", "character", FALSE, "correction"),
    rows(c("temp_ratio", "beta", "prepulse_temp_c", "hrm_window_start_sec",
           "hrm_window_end_sec", "mhr_upstream_peak_sec",
           "mhr_downstream_peak_sec", "tmax_peak_time_sec", "tm_down_sec",
           "tm_up_sec"),
         "double", FALSE, "diagnostic"),
    rows(c("baseline_method", "smoothing"), "character", FALSE, "diagnostic")
  )
}

#' Velocity columns in the order corrections are applied
#'
#' `vh_cm_hr` is always the last non-missing value along this chain.
#'
#' @return Character vector of column names.
#' @keywords internal
#' @noRd
velocity_chain <- function() {
  c("vh_raw_cm_hr", "vh_filled_cm_hr", "vh_spacing_cm_hr", "vh_wound_cm_hr",
    "vh_cal_cm_hr", "vh_sdma_cm_hr")
}

#' Quality flag levels, least to most severe
#'
#' @return Character vector.
#' @keywords internal
#' @noRd
flag_levels <- function() {
  c("OK", "WARNING", "SUSPECT", "ERROR")
}

#' Recompute the current best velocity
#'
#' Sets `vh_cm_hr` to the last non-missing value along `velocity_chain()`,
#' using only the chain columns present in the table.
#'
#' @param velocity Velocity table.
#' @return The table with `vh_cm_hr` recomputed.
#' @keywords internal
#' @noRd
refresh_vh_current <- function(velocity) {
  current <- rep(NA_real_, nrow(velocity))
  for (col in intersect(velocity_chain(), names(velocity))) {
    value <- velocity[[col]]
    use <- !is.na(value)
    current[use] <- value[use]
  }
  velocity$vh_cm_hr <- current
  velocity
}

#' Key identifying one velocity row
#'
#' @param pulse_id,method,sensor_position Vectors of equal length.
#' @return Character vector of keys.
#' @keywords internal
#' @noRd
row_key <- function(pulse_id, method, sensor_position) {
  paste(pulse_id, method, sensor_position, sep = "\r")
}

# ---------------------------------------------------------------------------
# Quality flags
# ---------------------------------------------------------------------------

#' An empty flag table
#'
#' @return Zero-row tibble with the flag columns.
#' @keywords internal
#' @noRd
empty_flags <- function() {
  tibble::tibble(pulse_id = integer(), method = character(),
                 sensor_position = character(), step = character(),
                 flag = character(), reason = character(),
                 supersedes = logical())
}

#' Rebuild quality_flag and flag_reason from the flag table
#'
#' Each velocity row takes its most severe flag. A flag added with
#' `supersedes = TRUE` (for example `interpolated`, which replaces the bad
#' value it flags) resets the level: only it and later flags count. Reasons
#' are always all listed, once each, in the order they were added, separated
#' by `";"`. Rows without flags are `"OK"` with an empty reason.
#'
#' @param x A `sapflow` object.
#' @return `x` with the velocity flag columns rebuilt.
#' @keywords internal
#' @noRd
refresh_flags <- function(x) {
  velocity <- x$velocity
  if (is.null(velocity)) return(x)

  flag <- rep("OK", nrow(velocity))
  reason <- rep("", nrow(velocity))
  flags <- x$flags

  if (nrow(flags) > 0) {
    row <- match(row_key(flags$pulse_id, flags$method, flags$sensor_position),
                 row_key(velocity$pulse_id, velocity$method,
                         velocity$sensor_position))
    keep <- !is.na(row)
    flags <- flags[keep, , drop = FALSE]
    row <- row[keep]

    if (length(row) > 0) {
      position <- seq_along(row)
      supersedes <- flags$supersedes %in% TRUE
      last_reset <- rep(0L, length(row))
      if (any(supersedes)) {
        resets <- tapply(position[supersedes], row[supersedes], max)
        last_reset <- resets[match(row, as.integer(names(resets)))]
        last_reset[is.na(last_reset)] <- 0L
      }
      counts <- position >= last_reset
      severity <- match(flags$flag, flag_levels())
      worst <- tapply(severity[counts], row[counts], max)
      flag[as.integer(names(worst))] <- flag_levels()[worst]

      first <- !duplicated(paste(row, flags$reason, sep = "\r"))
      reasons <- split(flags$reason[first], row[first])
      reason[as.integer(names(reasons))] <-
        vapply(reasons, paste, character(1), collapse = ";")
    }
  }

  velocity$quality_flag <- flag
  velocity$flag_reason <- reason
  x$velocity <- velocity
  x
}

#' Flag velocity rows
#'
#' @param x A `sapflow` object.
#' @param keys Data frame with `pulse_id`, `method` and `sensor_position`, one
#'   row per flagged velocity row. May have zero rows.
#' @param flag One of `"WARNING"`, `"SUSPECT"` or `"ERROR"`.
#' @param reason Short snake_case code, for example `"outlier"`.
#' @param step Name of the step adding the flag.
#' @param supersedes When `TRUE`, earlier flags on these rows no longer set
#'   their level (their reasons are still listed).
#' @return `x` with the flags added and the velocity flag columns rebuilt.
#' @keywords internal
#' @noRd
add_flags <- function(x, keys, flag, reason, step, supersedes = FALSE) {
  if (length(flag) != 1 || !flag %in% flag_levels()[-1]) {
    stop("`flag` must be one of: ", paste(flag_levels()[-1], collapse = ", "),
         ".", call. = FALSE)
  }
  if (nrow(keys) == 0) return(x)

  added <- tibble::tibble(
    pulse_id = as.integer(keys$pulse_id),
    method = as.character(keys$method),
    sensor_position = as.character(keys$sensor_position),
    step = step, flag = flag, reason = reason, supersedes = supersedes
  )
  x$flags <- dplyr::bind_rows(x$flags, added)
  refresh_flags(x)
}

# ---------------------------------------------------------------------------
# Integrity
# ---------------------------------------------------------------------------

#' Fingerprint of the uncorrected velocities
#'
#' Cheap to compute and changes if any `vh_raw_cm_hr` value changes, is added
#' or is removed.
#'
#' @param velocity Velocity table.
#' @return Named numeric vector.
#' @keywords internal
#' @noRd
vh_raw_signature <- function(velocity) {
  ord <- order(velocity$pulse_id, velocity$method, velocity$sensor_position,
               method = "radix")
  value <- velocity$vh_raw_cm_hr[ord]
  ok <- !is.na(value)
  index <- seq_along(value)
  c(n_rows = length(value), n_values = sum(ok), total = sum(value[ok]),
    weighted = sum(value[ok] * index[ok]))
}

#' Record the fingerprint of the uncorrected velocities
#'
#' Called only by steps that legitimately create `vh_raw_cm_hr`.
#'
#' @param x A `sapflow` object with a velocity table.
#' @return `x` with `integrity$vh_raw_signature` set.
#' @keywords internal
#' @noRd
set_vh_raw_signature <- function(x) {
  x$integrity$vh_raw_signature <- vh_raw_signature(x$velocity)
  x
}

# ---------------------------------------------------------------------------
# Constructor and validator
# ---------------------------------------------------------------------------

#' Slot names of a sapflow object
#'
#' @return Character vector.
#' @keywords internal
#' @noRd
sapflow_slots <- function() {
  c("pulses", "velocity", "flags", "weather", "series", "tree", "checks",
    "zero_flow", "calibration", "flux", "config", "history", "capabilities",
    "integrity")
}

#' Build a sapflow object without checks
#'
#' @param pulses,velocity,weather,series Data slots, or `NULL`.
#' @param tree List of tree settings; missing entries get defaults.
#' @param config Resolved configuration list.
#' @param history List of recorded steps.
#' @param capabilities List with `input_type` and `methods`.
#' @return An object of class `sapflow`.
#' @keywords internal
#' @noRd
new_sapflow <- function(pulses = NULL, velocity = NULL, weather = NULL,
                        series = NULL, tree = list(), config = list(),
                        history = list(), capabilities = list()) {
  tree_defaults <- list(
    tree_id = "tree", probe = NULL, wood = NULL,
    site = list(latitude = NA_real_, longitude = NA_real_, tz = "UTC"),
    device = list()
  )
  for (name in names(tree)) tree_defaults[name] <- list(tree[[name]])

  x <- list(
    pulses = pulses, velocity = velocity, flags = empty_flags(),
    weather = weather, series = series, tree = tree_defaults, checks = NULL,
    zero_flow = NULL, calibration = NULL, flux = NULL, config = config,
    history = history, capabilities = capabilities,
    integrity = list(vh_raw_signature = NULL)
  )
  structure(x, class = "sapflow")
}

#' Does a column have the type the schema expects?
#'
#' @param value Column vector.
#' @param type One of the schema types.
#' @return Logical scalar.
#' @keywords internal
#' @noRd
has_schema_type <- function(value, type) {
  switch(type,
    POSIXct = inherits(value, "POSIXct"),
    integer = is.integer(value),
    double = is.double(value) && !inherits(value, c("POSIXct", "Date")),
    character = is.character(value),
    FALSE
  )
}

#' Check a sapflow object
#'
#' Stops with one message listing every problem found.
#'
#' @param x Object to check.
#' @return `x`, invisibly.
#' @keywords internal
#' @noRd
validate_sapflow <- function(x) {
  problems <- character()

  if (!inherits(x, "sapflow")) {
    stop("Invalid sapflow object:\n* it does not have class 'sapflow'.",
         call. = FALSE)
  }
  if (!identical(names(x), sapflow_slots())) {
    problems <- c(problems, paste0(
      "slots must be exactly: ", paste(sapflow_slots(), collapse = ", ")))
  }

  velocity <- x$velocity
  if (!is.null(velocity)) {
    problems <- c(problems, velocity_problems(velocity, x))
  }

  if (!is.null(x$weather) &&
      !(is.data.frame(x$weather) && inherits(x$weather$datetime, "POSIXct"))) {
    problems <- c(problems, "weather must be a data frame with a POSIXct `datetime` column.")
  }
  series_cols <- c("datetime", "series", "variable", "value", "unit")
  if (!is.null(x$series) &&
      !(is.data.frame(x$series) && all(series_cols %in% names(x$series)))) {
    problems <- c(problems, paste0("series must have columns: ",
                                   paste(series_cols, collapse = ", "), "."))
  }

  if (!isTRUE(x$capabilities$input_type %in% c("raw", "velocity"))) {
    problems <- c(problems, "capabilities$input_type must be 'raw' or 'velocity'.")
  }

  if (length(problems) > 0) {
    stop("Invalid sapflow object:\n", bullets(problems), call. = FALSE)
  }
  invisible(x)
}

#' Problems with a velocity table
#'
#' @param velocity Velocity table.
#' @param x The `sapflow` object it belongs to.
#' @return Character vector of problems; empty when the table is valid.
#' @keywords internal
#' @noRd
velocity_problems <- function(velocity, x) {
  if (!is.data.frame(velocity)) return("velocity must be a data frame.")

  problems <- character()
  schema <- velocity_schema()

  missing <- setdiff(schema$column[schema$required], names(velocity))
  if (length(missing) > 0) {
    problems <- c(problems, paste0("velocity is missing required column(s): ",
                                   paste(missing, collapse = ", "), "."))
  }
  unknown <- setdiff(names(velocity), schema$column)
  if (length(unknown) > 0) {
    problems <- c(problems, paste0("velocity has unknown column(s): ",
                                   paste(unknown, collapse = ", "), "."))
  }

  present <- schema[schema$column %in% names(velocity), , drop = FALSE]
  wrong_type <- present$column[!mapply(
    function(col, type) has_schema_type(velocity[[col]], type),
    present$column, present$type
  )]
  if (length(wrong_type) > 0) {
    problems <- c(problems, paste0(
      "velocity column(s) with the wrong type: ",
      paste0(wrong_type, " (", present$type[match(wrong_type, present$column)],
             " expected)", collapse = ", "), "."))
  }
  if (length(missing) > 0 || length(wrong_type) > 0) return(problems)

  keys <- row_key(velocity$pulse_id, velocity$method, velocity$sensor_position)
  if (anyDuplicated(keys) > 0) {
    problems <- c(problems, paste0(
      "velocity has ", format_count(sum(duplicated(keys))),
      " duplicated pulse_id x method x sensor_position row(s)."))
  }
  bad_sensor <- setdiff(unique(velocity$sensor_position), c("outer", "inner"))
  if (length(bad_sensor) > 0) {
    problems <- c(problems, paste0("sensor_position must be 'outer' or 'inner', not: ",
                                   paste(bad_sensor, collapse = ", "), "."))
  }
  excluded <- intersect(unique(velocity$method), c("HRMXa", "HRMXb"))
  if (length(excluded) > 0) {
    problems <- c(problems, paste0("method(s) not supported in this release: ",
                                   paste(excluded, collapse = ", "), "."))
  }
  if (anyNA(velocity$quality_flag) ||
      !all(velocity$quality_flag %in% flag_levels())) {
    problems <- c(problems, paste0("quality_flag must be one of ",
                                   paste(flag_levels(), collapse = ", "),
                                   " and never missing."))
  }
  if (anyNA(velocity$flag_reason)) {
    problems <- c(problems, "flag_reason must never be missing (use \"\" for none).")
  }

  expected <- refresh_vh_current(velocity)$vh_cm_hr
  actual <- velocity$vh_cm_hr
  same <- (is.na(expected) & is.na(actual)) |
    (!is.na(expected) & !is.na(actual) & abs(expected - actual) <= 1e-9)
  if (!all(same)) {
    problems <- c(problems, paste0(
      "vh_cm_hr does not equal the latest correction for ",
      format_count(sum(!same)), " row(s)."))
  }

  tz <- x$tree$site$tz
  if (!identical(attr(velocity$datetime, "tzone"), tz)) {
    problems <- c(problems, paste0("velocity datetime must be in the site time zone (",
                                   tz, ")."))
  }

  signature <- x$integrity$vh_raw_signature
  if (!is.null(signature) &&
      !isTRUE(all.equal(unname(signature), unname(vh_raw_signature(velocity)),
                        tolerance = 1e-9))) {
    problems <- c(problems, "vh_raw_cm_hr has been modified since it was created.")
  }

  problems
}

# ---------------------------------------------------------------------------
# Building a sapflow object from data
# ---------------------------------------------------------------------------

#' Create a sapflow object for one tree
#'
#' Brings together one tree's heat pulse data, its probe and wood settings, and
#' any weather or other logger series, ready for the processing steps. Supply
#' either raw temperature traces (`pulses`) or velocities already calculated
#' by a logger (`velocity`), not both. Every later step takes and returns this
#' object and records itself, so [write_script()] can rebuild the analysis.
#'
#' Time stamps are kept as the same instants but displayed in the site time
#' zone. Clock corrections, such as [apply_clock_offset()], belong before this
#' step.
#'
#' @param pulses Raw temperature traces: a heat pulse data object from
#'   [read_heat_pulse()], or a data frame with `datetime`, `pulse_id`,
#'   `do`, `di`, `uo` and `ui` (temperatures in degrees C).
#' @param velocity Pre-processed velocities, usually from [read_velocity()]: a
#'   data frame with `datetime`,
#'   `pulse_id`, `method`, `sensor_position` (`"outer"` or `"inner"`) and
#'   `vh_raw_cm_hr` (heat velocity, cm hr^-1^), plus any optional diagnostic
#'   columns.
#' @param weather Optional weather data frame with a POSIXct `datetime`. If it
#'   has `air_temp_c` and `relative_humidity` but no `vpd_kpa`, vapour pressure
#'   deficit (kPa) is added.
#' @param series Optional long data frame of other logger series (dendrometer,
#'   soil moisture) with `datetime`, `series`, `variable`, `value` and `unit`.
#' @param probe Probe configuration: a `ProbeConfiguration` object, or the name
#'   or YAML path of one (see [list_presets()]). When `NULL` and the
#'   velocities come from [read_velocity()] for a known sensor (for example
#'   Implexx IX-SF30), that sensor's probe preset is used.
#' @param wood Wood properties: a `WoodProperties` object, or the name or YAML
#'   path of one.
#' @param site Optional list with `latitude`, `longitude` (decimal degrees) and
#'   `tz` (an IANA time zone, ideally from [site_standard_tz()]). When `NULL`,
#'   the wood properties' site location is used.
#' @param tree_id Name of the tree, used in printed output and scripts.
#' @param config Optional analysis settings that override the package
#'   defaults: a named list or the path of a YAML file.
#'
#' @return An object of class `sapflow`.
#' @seealso [steps()], [write_script()], [velocity()]
#' @export
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:2 * 1800,
#'   pulse_id = 1:3,
#'   method = "HRM",
#'   sensor_position = "outer",
#'   vh_raw_cm_hr = c(1.2, 1.4, 2.1)
#' )
#' x <- sapflow(velocity = vh, tree_id = "demo",
#'              site = list(latitude = -31.95, longitude = 115.86,
#'                          tz = "Etc/GMT-8"))
#' x
sapflow <- function(pulses = NULL, velocity = NULL, weather = NULL,
                    series = NULL, probe = NULL, wood = NULL, site = NULL,
                    tree_id = "tree", config = NULL) {
  if (is.null(pulses) == is.null(velocity)) {
    stop("Supply exactly one of `pulses` (raw temperature traces) or ",
         "`velocity` (pre-processed velocities).", call. = FALSE)
  }

  data_args <- list(pulses = pulses, velocity = velocity, weather = weather,
                    series = series)
  inputs <- lapply(data_args[!vapply(data_args, is.null, logical(1))],
                   function(obj) attr(obj, "sapfluxr_call") %||% NA)
  device <- attr(velocity, "sapfluxr_device") %||% list()
  # Per-section logger settings are only needed to choose a deployment.
  device$sections <- NULL

  if (!is.null(pulses)) {
    pulses <- as_pulses(pulses)
    # A heat pulse duration recorded by the logger file (SFM1 R1-6 .bin).
    device$heat_pulse_duration <- device$heat_pulse_duration %||%
      pulses$metadata$device$heat_pulse_duration
  }
  if (!is.null(velocity)) velocity <- as_velocity(velocity)
  probe_arg <- probe %||% device$probe
  probe_obj <- apply_logger_pulse_duration(as_probe(probe_arg), probe_arg,
                                           device$heat_pulse_duration)
  wood_obj <- as_wood(wood)

  datetimes <- if (is.null(velocity)) pulses$measurements$datetime else velocity$datetime
  site_resolved <- resolve_site(site, wood_obj, datetimes)
  tz <- site_resolved$tz

  if (!is.null(pulses)) {
    attr(pulses$measurements$datetime, "tzone") <- tz
    if (is.data.frame(pulses$diagnostics) &&
        inherits(pulses$diagnostics$datetime, "POSIXct")) {
      attr(pulses$diagnostics$datetime, "tzone") <- tz
    }
  }
  if (!is.null(velocity)) attr(velocity$datetime, "tzone") <- tz
  if (!is.null(weather)) weather <- as_weather(weather, tz)
  if (!is.null(series)) series <- as_series(series, tz)

  methods <- if (is.null(velocity)) character(0) else sort(unique(velocity$method))

  x <- new_sapflow(
    pulses = pulses, velocity = velocity, weather = weather, series = series,
    tree = list(tree_id = tree_id, probe = probe_obj, wood = wood_obj,
                site = site_resolved, device = device),
    config = resolve_config(user = config),
    capabilities = list(input_type = if (is.null(pulses)) "velocity" else "raw",
                        methods = methods)
  )

  if (!is.null(velocity)) {
    x <- set_vh_raw_signature(x)
    x <- import_flags(x)
    x <- flag_extreme_velocity(x, "sapflow")
  }

  x <- record_step(x, "sapflow",
                   args = list(probe = probe, wood = wood, site = site,
                               tree_id = tree_id, config = config),
                   inputs = inputs)
  # The defaults the settings were resolved from, for check_settings().
  x$history[[length(x$history)]]$defaults <- settings_hash(config_defaults())
  validate_sapflow(x)
}

#' Apply a logger-recorded heat pulse duration to a probe configuration
#'
#' When the probe came from a bundled preset, its `heat_pulse_duration` is
#' updated to match the logger file (with a message if the two differ). When
#' the user supplied a custom YAML file or `ProbeConfiguration` object, its
#' value is kept unchanged and a message notes any mismatch.
#'
#' @param probe_obj A `ProbeConfiguration` object, or `NULL`.
#' @param probe_arg The original `probe` argument (or `device$probe` when
#'   `probe` was `NULL`).
#' @param duration Heat pulse duration recorded by the logger (s), or `NULL`.
#' @return `probe_obj`, updated only when `probe_arg` is `NULL` or names a
#'   bundled probe preset.
#' @keywords internal
#' @noRd
apply_logger_pulse_duration <- function(probe_obj, probe_arg, duration) {
  if (is.null(duration) || is.null(probe_obj) ||
      length(duration) != 1L || !is.finite(duration)) {
    return(probe_obj)
  }

  is_preset <- is.null(probe_arg) ||
    (is.character(probe_arg) && length(probe_arg) == 1L &&
       probe_arg %in% list_presets("probe")$name)
  old <- probe_obj$heat_pulse_duration

  if (is_preset) {
    probe_obj$heat_pulse_duration <- duration
    if (is.list(probe_obj$required_parameters)) {
      probe_obj$required_parameters$heat_pulse_duration <- duration
    }
    if (is.null(old) || !is.numeric(old) || length(old) != 1L || !is.finite(old)) {
      message(sprintf("Heat pulse duration %g s, from the logger file.", duration))
    } else if (abs(old - duration) > 1e-6) {
      message(sprintf(
        "Heat pulse duration %g s, from the logger file (the probe preset says %g s).",
        duration, old
      ))
    }
  } else if (is.numeric(old) && length(old) == 1L && is.finite(old) &&
             abs(old - duration) > 1e-6) {
    message(sprintf(
      "The logger file records a %g s heat pulse; the probe settings give %g s, which is used.",
      duration, old
    ))
  }

  probe_obj
}

#' Standardise raw pulse input
#'
#' @param pulses Heat pulse data object or measurements data frame.
#' @return List with `measurements`, `diagnostics` and `metadata`.
#' @keywords internal
#' @noRd
as_pulses <- function(pulses) {
  if (is.data.frame(pulses)) {
    pulses <- list(measurements = pulses, diagnostics = NULL, metadata = NULL)
  } else if (is.list(pulses) && is.data.frame(pulses$measurements)) {
    pulses <- list(measurements = pulses$measurements,
                   diagnostics = pulses$diagnostics,
                   metadata = pulses$metadata)
  } else {
    stop("`pulses` must be a heat pulse data object or a data frame of ",
         "temperature traces.", call. = FALSE)
  }

  needed <- c("datetime", "pulse_id", "do", "di", "uo", "ui")
  missing <- setdiff(needed, names(pulses$measurements))
  if (length(missing) > 0) {
    stop("`pulses` is missing column(s): ", paste(missing, collapse = ", "),
         ".", call. = FALSE)
  }
  if (!inherits(pulses$measurements$datetime, "POSIXct")) {
    stop("`pulses` datetime must be POSIXct.", call. = FALSE)
  }
  pulses$measurements <- tibble::as_tibble(pulses$measurements)
  pulses
}

#' Standardise pre-processed velocity input
#'
#' Adds `vh_cm_hr`, `quality_flag` and `flag_reason` when absent and makes
#' whole-number pulse ids integer.
#'
#' @param velocity Velocity data frame.
#' @return Velocity tibble.
#' @keywords internal
#' @noRd
as_velocity <- function(velocity) {
  if (!is.data.frame(velocity)) {
    stop("`velocity` must be a data frame.", call. = FALSE)
  }
  velocity <- tibble::as_tibble(velocity)
  attr(velocity, "sapfluxr_call") <- NULL
  attr(velocity, "sapfluxr_device") <- NULL
  # The logger serial only matters for finding deployments before sapflow().
  velocity$logger_serial <- NULL

  if (is.double(velocity$pulse_id) &&
      all(velocity$pulse_id == round(velocity$pulse_id), na.rm = TRUE)) {
    velocity$pulse_id <- as.integer(velocity$pulse_id)
  }
  if (!"quality_flag" %in% names(velocity)) velocity$quality_flag <- "OK"
  if (!"flag_reason" %in% names(velocity)) velocity$flag_reason <- ""
  velocity$flag_reason[is.na(velocity$flag_reason)] <- ""
  if ("vh_raw_cm_hr" %in% names(velocity)) velocity <- refresh_vh_current(velocity)

  schema <- velocity_schema()
  velocity[c(intersect(schema$column, names(velocity)),
             setdiff(names(velocity), schema$column))]
}

#' Turn imported quality flags into flag-table entries
#'
#' Flags already present in the imported velocity table (for example a
#' logger's own diagnostics) are kept, recorded against the `sapflow` step.
#'
#' @param x A `sapflow` object.
#' @return `x` with its flag table populated.
#' @keywords internal
#' @noRd
import_flags <- function(x) {
  velocity <- x$velocity
  flagged <- velocity$quality_flag != "OK"
  flagged[is.na(flagged)] <- FALSE
  if (any(flagged)) {
    rows <- velocity[flagged, , drop = FALSE]
    reason <- ifelse(nzchar(rows$flag_reason), rows$flag_reason, "imported_flag")
    x$flags <- tibble::tibble(
      pulse_id = rows$pulse_id, method = rows$method,
      sensor_position = rows$sensor_position, step = "sapflow",
      flag = rows$quality_flag, reason = reason, supersedes = FALSE
    )
  }
  refresh_flags(x)
}

#' Load a probe configuration if given by name
#'
#' @param probe `NULL`, a `ProbeConfiguration`, or a name or path.
#' @return A `ProbeConfiguration` or `NULL`.
#' @keywords internal
#' @noRd
as_probe <- function(probe) {
  if (is.null(probe) || inherits(probe, "ProbeConfiguration")) return(probe)
  if (is.character(probe) && length(probe) == 1) return(load_probe_config(probe))
  stop("`probe` must be a ProbeConfiguration object or the name or path of one.",
       call. = FALSE)
}

#' Load wood properties if given by name
#'
#' @param wood `NULL`, a `WoodProperties`, or a name or path.
#' @return A `WoodProperties` or `NULL`.
#' @keywords internal
#' @noRd
as_wood <- function(wood) {
  if (is.null(wood)) return(NULL)
  if (is.character(wood) && length(wood) == 1) {
    wood <- load_wood_properties(wood)
  } else if (inherits(wood, "WoodProperties")) {
    wood <- wood$clone(deep = TRUE)
  } else {
    stop("`wood` must be a WoodProperties object or the name or path of one.",
         call. = FALSE)
  }
  derive_wood(wood)
}

#' Derive wood properties when the measurements allow it
#'
#' Calculates dry density, moisture content, the sap flux conversion factor
#' and the measured thermal diffusivity from the wood measurements, if that
#' has not been done, and the sapwood area from the DBH, the bark thickness at
#' DBH and the sapwood thickness (`derived_properties$sapwood_area_cm2`, `NULL`
#' when they are missing). Wood without the measurements keeps the rest unset.
#'
#' @param wood A `WoodProperties` object.
#' @return The `WoodProperties` object.
#' @keywords internal
#' @noRd
derive_wood <- function(wood) {
  if (is.null(wood$derived_properties$sap_flux_conversion_factor)) {
    derived <- suppressMessages(suppressWarnings(
      tryCatch(calculate_wood_properties(wood), error = function(e) NULL)
    ))
    wood <- derived %||% wood
  }
  wood$derived_properties$sapwood_area_cm2 <- tree_sapwood_area(wood$tree_measurements)
  wood
}

#' Work out the site location and time zone
#'
#' @param site `NULL` or a list with `latitude`, `longitude` and `tz`.
#' @param wood A `WoodProperties` or `NULL`.
#' @param datetimes POSIXct vector from the input data.
#' @return List with `latitude`, `longitude` and `tz`.
#' @keywords internal
#' @noRd
resolve_site <- function(site, wood, datetimes) {
  if (is.null(site) && !is.null(wood) && is.list(wood$site_location)) {
    loc <- wood$site_location
    site <- list(latitude = loc$latitude, longitude = loc$longitude,
                 tz = loc$timezone)
  }
  site <- site %||% list()
  if (!is.list(site)) {
    stop("`site` must be a list with latitude, longitude and tz.", call. = FALSE)
  }

  tz <- site$tz
  if (is.null(tz) || !nzchar(tz)) {
    data_tz <- attr(datetimes, "tzone")
    tz <- if (length(data_tz) >= 1 && nzchar(data_tz[1])) data_tz[1] else "UTC"
  }
  if (!tz %in% OlsonNames()) {
    stop("Unknown time zone '", tz, "'. Use an IANA name such as ",
         "\"Australia/Perth\" or the result of site_standard_tz().", call. = FALSE)
  }

  list(latitude = as.numeric(site$latitude %||% NA_real_),
       longitude = as.numeric(site$longitude %||% NA_real_),
       tz = tz)
}

#' Standardise weather input
#'
#' @param weather Weather data frame.
#' @param tz Site time zone.
#' @return Weather tibble in the site time zone, with `vpd_kpa` where it can be
#'   calculated.
#' @keywords internal
#' @noRd
as_weather <- function(weather, tz) {
  if (!is.data.frame(weather) || !inherits(weather$datetime, "POSIXct")) {
    stop("`weather` must be a data frame with a POSIXct `datetime` column.",
         call. = FALSE)
  }
  weather <- tibble::as_tibble(weather)
  attr(weather, "sapfluxr_call") <- NULL
  attr(weather$datetime, "tzone") <- tz
  if (all(c("air_temp_c", "relative_humidity") %in% names(weather)) &&
      !"vpd_kpa" %in% names(weather)) {
    weather <- calc_vpd(weather)
  }
  weather
}

#' Standardise series input
#'
#' @param series Long series data frame.
#' @param tz Site time zone.
#' @return Series tibble in the site time zone.
#' @keywords internal
#' @noRd
as_series <- function(series, tz) {
  needed <- c("datetime", "series", "variable", "value", "unit")
  if (!is.data.frame(series) || !all(needed %in% names(series))) {
    stop("`series` must be a data frame with columns: ",
         paste(needed, collapse = ", "), ".", call. = FALSE)
  }
  if (!inherits(series$datetime, "POSIXct")) {
    stop("`series` datetime must be POSIXct.", call. = FALSE)
  }
  series <- tibble::as_tibble(series)
  attr(series, "sapfluxr_call") <- NULL
  attr(series$datetime, "tzone") <- tz
  series
}

# ---------------------------------------------------------------------------
# Accessors
# ---------------------------------------------------------------------------

#' Get the velocity table
#'
#' Returns one row per pulse, method and sensor, with the uncorrected velocity
#' (`vh_raw_cm_hr`), one column for each correction applied, and the current
#' best velocity (`vh_cm_hr`), all in cm hr^-1^.
#'
#' @param x A `sapflow` object.
#' @return A tibble.
#' @seealso [sapflow()]
#' @export
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC") + 0:1 * 1800,
#'   pulse_id = 1:2, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = c(1.2, 1.4)
#' )
#' velocity(sapflow(velocity = vh))
velocity <- function(x) {
  check_sapflow(x)
  if (is.null(x$velocity)) {
    stop("No velocities yet: run calc_velocity() first.", call. = FALSE)
  }
  x$velocity
}

#' Get sap flux results
#'
#' @param x A `sapflow` object.
#' @param level Which table: `"tree"` (whole-tree flow per time step),
#'   `"density"` (sap flux density per pulse), `"daily"` or `"hourly"`
#'   (aggregated totals).
#' @return A tibble.
#' @seealso [sapflow()]
#' @export
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC"),
#'   pulse_id = 1L, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = 1.2
#' )
#' x <- sapflow(velocity = vh)
#' try(flux(x)) # no flux calculated yet
flux <- function(x, level = c("tree", "density", "daily", "hourly")) {
  check_sapflow(x)
  level <- match.arg(level)
  creator <- c(tree = "integrate_flux()", density = "calc_flux_density()",
               daily = "aggregate_flux()",
               hourly = "aggregate_flux()")
  result <- x$flux[[level]]
  if (is.null(result)) {
    stop("No '", level, "' flux results yet: run ", creator[[level]], " first.",
         call. = FALSE)
  }
  result
}

#' List the processing steps applied
#'
#' @param x A `sapflow` object.
#' @return A tibble with one row per step: `step`, `time` and `arguments`
#'   (a one-line summary of the settings used, given or taken from the
#'   analysis settings).
#' @seealso [write_script()]
#' @export
#'
#' @examples
#' vh <- data.frame(
#'   datetime = as.POSIXct("2024-10-03 00:00", tz = "UTC"),
#'   pulse_id = 1L, method = "HRM", sensor_position = "outer",
#'   vh_raw_cm_hr = 1.2
#' )
#' steps(sapflow(velocity = vh, tree_id = "demo"))
steps <- function(x) {
  check_sapflow(x)
  history <- x$history
  if (length(history) == 0) {
    return(tibble::tibble(step = character(), time = as.POSIXct(character()),
                          arguments = character()))
  }
  tibble::tibble(
    step = vapply(history, function(e) e$step, character(1)),
    time = do.call(c, lapply(history, function(e) e$time)),
    arguments = vapply(history, function(e) summarise_args(used_args(x, e)),
                       character(1))
  )
}

#' One-line summary of step arguments
#'
#' @param args Named list of argument values.
#' @param width Maximum characters per value.
#' @return Single string.
#' @keywords internal
#' @noRd
summarise_args <- function(args) {
  args <- args[!vapply(args, is.null, logical(1))]
  if (length(args) == 0) return("")
  values <- vapply(args, function(a) truncate_text(deparse_arg(a), 60), character(1))
  paste(names(args), values, sep = " = ", collapse = ", ")
}

#' Shorten text with an ellipsis
#'
#' @param text Single string.
#' @param width Maximum characters.
#' @return Single string.
#' @keywords internal
#' @noRd
truncate_text <- function(text, width) {
  if (nchar(text) <= width) text else paste0(substr(text, 1, width - 3), "...")
}

#' Stop unless x is a sapflow object
#'
#' @param x Object to check.
#' @return `NULL`, invisibly.
#' @keywords internal
#' @noRd
check_sapflow <- function(x) {
  if (!inherits(x, "sapflow")) {
    stop("Expected a sapflow object; create one with sapflow().", call. = FALSE)
  }
  invisible(NULL)
}

# ---------------------------------------------------------------------------
# Printing
# ---------------------------------------------------------------------------

#' Summarise a sapflow object
#'
#' @param object A `sapflow` object.
#' @param ... Unused.
#' @return A list of class `summary_sapflow`.
#' @export
#' @rdname sapflow
summary.sapflow <- function(object, ...) {
  x <- object
  velocity <- x$velocity
  datetimes <- if (!is.null(velocity)) velocity$datetime else
    if (!is.null(x$pulses)) x$pulses$measurements$datetime else NULL
  pulse_ids <- if (!is.null(velocity)) velocity$pulse_id else
    if (!is.null(x$pulses)) x$pulses$measurements$pulse_id else integer()

  flag_counts <- if (is.null(velocity)) NULL else
    table(factor(velocity$quality_flag, levels = flag_levels()))

  structure(list(
    tree_id = x$tree$tree_id,
    input_type = x$capabilities$input_type,
    period = if (length(datetimes) > 0) range(datetimes, na.rm = TRUE) else NULL,
    n_pulses = length(unique(pulse_ids)),
    methods = if (!is.null(velocity)) sort(unique(velocity$method)) else character(),
    sensors = if (!is.null(velocity)) sort(unique(velocity$sensor_position)) else character(),
    steps = vapply(x$history, function(e) e$step, character(1)),
    flags = flag_counts,
    probe = config_label(x$tree$probe),
    wood = config_label(x$tree$wood),
    site = x$tree$site
  ), class = "summary_sapflow")
}

#' Name of a probe or wood configuration
#'
#' @param obj A configuration object or `NULL`.
#' @return Single string.
#' @keywords internal
#' @noRd
config_label <- function(obj) {
  if (is.null(obj)) return("not set")
  label <- tryCatch(obj$config_name, error = function(e) NULL)
  if (is.character(label) && length(label) == 1 && nzchar(label)) label else "custom"
}

#' @export
#' @rdname sapflow
print.summary_sapflow <- function(x, ...) {
  input <- if (identical(x$input_type, "raw")) "raw temperature traces" else
    "pre-processed velocities"
  lines <- c(
    paste0("<sapflow> tree ", x$tree_id),
    paste0("  Input:   ", input)
  )
  if (!is.null(x$period)) {
    tz <- attr(x$period, "tzone") %||% ""
    lines <- c(lines, paste0(
      "  Period:  ", format(x$period[1], "%Y-%m-%d %H:%M"), " to ",
      format(x$period[2], "%Y-%m-%d %H:%M"), " ", tz,
      " (", format_count(x$n_pulses), " pulses)"))
  }
  if (length(x$methods) > 0) {
    lines <- c(lines, paste0("  Methods: ", paste(x$methods, collapse = ", "),
                             "; sensors: ", paste(x$sensors, collapse = ", ")))
  }
  lines <- c(lines,
    paste0("  Probe:   ", x$probe, "; wood: ", x$wood),
    paste0("  Steps:   ", paste(x$steps, collapse = " > "))
  )
  if (!is.null(x$flags)) {
    lines <- c(lines, paste0("  Flags:   ", paste(
      names(x$flags), format_count(as.integer(x$flags)), collapse = " | ")))
  }
  cat(lines, sep = "\n")
  invisible(x)
}

#' @export
#' @rdname sapflow
#' @param x A `sapflow` object.
print.sapflow <- function(x, ...) {
  print(summary(x))
  invisible(x)
}
