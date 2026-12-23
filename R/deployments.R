# Deployments: splitting one imported record at long gaps, a change of logger,
# or break points. A shared step after any reader, for raw heat pulse traces
# and for velocities.
# Drafted by the Antigravity CLI from a spec and reviewed.

#' Assign a deployment id to each timestamped record
#'
#' Groups records by logger serial number (with missing serials treated as one
#' group labelled `"deployment"`), sorts each group in time order, and starts a
#' new deployment at the first record, after any gap longer than `gap_hours`,
#' and at the first record on or after each break point when the previous record
#' was before it. Equal timestamps never split.
#'
#' @param datetime `POSIXct` vector of timestamps, in any order.
#' @param serial Character vector of logger serial numbers, same length as
#'   `datetime`; `NA` values are allowed.
#' @param gap_hours Positive numeric gap threshold in hours.
#' @param breaks Numeric vector of break times in seconds since the epoch; may
#'   be empty.
#'
#' @return Character vector of deployment ids in the original order of
#'   `datetime`. Taking `unique()` over the time-ordered result yields
#'   deployments in order of start time.
#'
#' @keywords internal
#' @noRd
assign_deployments <- function(datetime, serial, gap_hours, breaks) {
  n <- length(datetime)
  if (n == 0L) return(character(0))

  tz <- lubridate::tz(datetime)
  if (is.na(tz) || !nzchar(tz)) tz <- "UTC"

  ord <- order(datetime)
  dt <- datetime[ord]
  lab <- as.character(serial[ord])
  lab[is.na(lab) | !nzchar(lab)] <- "deployment"

  gap_sec <- gap_hours * 3600
  breaks <- breaks[is.finite(breaks)]

  key <- character(n)
  for (ser in unique(lab)) {
    idx <- which(lab == ser)
    t <- as.numeric(dt[idx])
    m <- length(t)
    new_dep <- rep(FALSE, m)
    new_dep[1L] <- TRUE
    if (m > 1L) {
      new_dep[-1L] <- diff(t) > gap_sec
      for (b in breaks) {
        new_dep[-1L] <- new_dep[-1L] | (t[-m] < b & t[-1L] >= b)
      }
    }
    key[idx] <- paste(ser, cumsum(new_dep), sep = "|")
  }

  keys <- unique(key)
  first <- match(keys, key)
  base_ids <- paste0(lab[first], "_", format(dt[first], "%Y%m%d", tz = tz))
  ids <- make.unique(base_ids, sep = "_")

  out <- character(n)
  out[ord] <- ids[match(key, keys)]
  out
}

#' Parse deployment break points into epoch seconds
#'
#' Converts user-supplied break date-times into numeric seconds since the epoch
#' in the working time zone.
#'
#' @param breaks `NULL`, empty, `POSIXt`, `Date`, or character vector of
#'   date-times.
#' @param tz Time zone name used when parsing character or `Date` inputs.
#'
#' @return Numeric vector of break times in seconds since the epoch.
#'
#' @keywords internal
#' @noRd
parse_deployment_breaks <- function(breaks, tz) {
  if (is.null(breaks) || length(breaks) == 0L) return(numeric(0))

  err <- "`breaks` must be date-times such as \"2024-03-01 12:00\"."
  if (inherits(breaks, "POSIXt")) {
    out <- as.numeric(as.POSIXct(breaks))
  } else if (is.character(breaks) || inherits(breaks, "Date")) {
    out <- tryCatch(
      as.numeric(as.POSIXct(as.character(breaks), tz = tz)),
      error = function(e) NA_real_
    )
  } else {
    stop(err, call. = FALSE)
  }

  if (anyNA(out)) stop(err, call. = FALSE)
  out
}

#' Resolve and validate the deployment gap threshold
#'
#' Uses `config_defaults()$deployments$gap_hours` (falling back to 168 hours,
#' one week) when `gap_hours` is `NULL`, and checks that the result is a
#' single finite positive number.
#'
#' @param gap_hours `NULL` or a single positive number of hours.
#'
#' @return Single positive numeric value (hours).
#'
#' @keywords internal
#' @noRd
deployment_gap_hours <- function(gap_hours) {
  if (is.null(gap_hours)) {
    gap_hours <- tryCatch(
      config_defaults()$deployments$gap_hours,
      error = function(e) NULL
    )
    if (is.null(gap_hours)) gap_hours <- 168
  }
  if (!is.numeric(gap_hours) || length(gap_hours) != 1L ||
      !is.finite(gap_hours) || gap_hours <= 0) {
    stop("`gap_hours` must be a single positive number of hours.", call. = FALSE)
  }
  as.numeric(gap_hours)
}

#' Extract timestamped pulse records from heat pulse data or a velocity table
#'
#' Normalises the two reader output structures into one table of timestamped
#' records, distinguishing real pulses from missing-pulse placeholder rows.
#'
#' @param x Heat pulse data (`heat_pulse_data` or list with `$measurements`) or
#'   a data frame with a `datetime` column.
#'
#' @return A `data.frame` with columns `row` (integer row index into
#'   `x$diagnostics` or `x`, or `NA_integer_` when derived from measurements),
#'   `pulse_id`, `datetime`, `serial`, and `real`.
#'
#' @keywords internal
#' @noRd
deployment_pulses <- function(x) {
  is_hp <- inherits(x, "heat_pulse_data") ||
    (is.list(x) && !is.data.frame(x) && is.data.frame(x$measurements))

  if (is_hp) {
    d <- x$diagnostics
    if (is.data.frame(d) && nrow(d) > 0L && "datetime" %in% names(d)) {
      ok <- which(!is.na(d$datetime))
      if (length(ok) == 0L) stop("`x` has no pulses.", call. = FALSE)
      serial <- if ("logger_serial" %in% names(d)) {
        as.character(d$logger_serial[ok])
      } else {
        rep(NA_character_, length(ok))
      }
      serial[!is.na(serial) & !nzchar(serial)] <- NA_character_
      real <- if ("is_missing_pulse" %in% names(d)) {
        !(d$is_missing_pulse[ok] %in% TRUE)
      } else {
        rep(TRUE, length(ok))
      }
      pid <- if ("pulse_id" %in% names(d)) d$pulse_id[ok] else rep(NA_integer_, length(ok))
      return(data.frame(
        row = ok,
        pulse_id = pid,
        datetime = d$datetime[ok],
        serial = serial,
        real = real,
        stringsAsFactors = FALSE
      ))
    }

    m <- x$measurements
    if (!is.data.frame(m) || nrow(m) == 0L ||
        !all(c("datetime", "pulse_id") %in% names(m))) {
      stop("`x` has no pulses.", call. = FALSE)
    }
    ok <- !is.na(m$datetime) & !is.na(m$pulse_id)
    if (!any(ok)) stop("`x` has no pulses.", call. = FALSE)
    m <- m[ok, , drop = FALSE]
    m <- m[order(m$datetime), , drop = FALSE]
    first <- !duplicated(m$pulse_id)
    n <- sum(first)
    serial <- if ("logger_serial" %in% names(m)) {
      as.character(m$logger_serial[first])
    } else {
      rep(NA_character_, n)
    }
    serial[!is.na(serial) & !nzchar(serial)] <- NA_character_
    return(data.frame(
      row = rep(NA_integer_, n),
      pulse_id = m$pulse_id[first],
      datetime = m$datetime[first],
      serial = serial,
      real = rep(TRUE, n),
      stringsAsFactors = FALSE
    ))
  }

  if (is.data.frame(x) && "datetime" %in% names(x)) {
    ok <- which(!is.na(x$datetime))
    if (length(ok) == 0L) stop("`x` has no pulses.", call. = FALSE)
    serial <- if ("logger_serial" %in% names(x)) {
      as.character(x$logger_serial[ok])
    } else {
      rep(NA_character_, length(ok))
    }
    serial[!is.na(serial) & !nzchar(serial)] <- NA_character_
    pid <- if ("pulse_id" %in% names(x)) x$pulse_id[ok] else rep(NA_integer_, length(ok))
    return(data.frame(
      row = ok,
      pulse_id = pid,
      datetime = x$datetime[ok],
      serial = serial,
      real = rep(TRUE, length(ok)),
      stringsAsFactors = FALSE
    ))
  }

  if (is.list(x) && !is.data.frame(x) && length(x) > 0L &&
      !is.null(names(x)) && all(vapply(x, is.data.frame, logical(1)))) {
    stop(
      "Choose one unit first: find_deployments() works on one table or one ",
      "heat pulse record, not a list of units (use read_velocity(select = ...)).",
      call. = FALSE
    )
  }

  stop("`x` must be heat pulse data or a velocity table from a sapfluxr reader.",
       call. = FALSE)
}

#' Assign deployment ids to real and placeholder pulse records
#'
#' Extracts records with `deployment_pulses()`, assigns deployment ids to the
#' real records via `assign_deployments()`, and maps any placeholder records to
#' the deployment whose real-record span contains their timestamp (or `NA` if
#' none does).
#'
#' @param x Heat pulse data or a velocity table.
#' @param gap_hours Positive gap threshold in hours, or `NULL` for the default.
#' @param breaks Optional break date-times.
#'
#' @return The `deployment_pulses(x)` data frame with an added `deployment_id`
#'   column.
#'
#' @keywords internal
#' @noRd
pulse_deployments <- function(x, gap_hours, breaks) {
  gap_hours <- deployment_gap_hours(gap_hours)
  pulses <- deployment_pulses(x)
  real_idx <- which(pulses$real)
  if (length(real_idx) == 0L) stop("`x` has no pulses.", call. = FALSE)

  tz <- lubridate::tz(pulses$datetime)
  if (is.na(tz) || !nzchar(tz)) tz <- "UTC"
  break_times <- parse_deployment_breaks(breaks, tz)

  dep_id <- rep(NA_character_, nrow(pulses))
  dep_id[real_idx] <- assign_deployments(
    pulses$datetime[real_idx],
    pulses$serial[real_idx],
    gap_hours = gap_hours,
    breaks = break_times
  )

  ph_idx <- which(!pulses$real)
  if (length(ph_idx) > 0L) {
    real_t <- as.numeric(pulses$datetime[real_idx])
    real_id <- dep_id[real_idx]
    real_ser <- pulses$serial[real_idx]
    ids <- unique(real_id[order(real_t)])
    starts <- vapply(ids, function(id) min(real_t[real_id == id]), numeric(1))
    ends <- vapply(ids, function(id) max(real_t[real_id == id]), numeric(1))
    dep_ser <- vapply(ids, function(id) {
      s <- real_ser[real_id == id]
      s <- s[!is.na(s)]
      if (length(s) > 0L) s[1L] else NA_character_
    }, character(1))

    ph_t <- as.numeric(pulses$datetime[ph_idx])
    for (j in seq_along(ph_idx)) {
      hit <- which(ph_t[j] >= starts & ph_t[j] <= ends)
      if (length(hit) > 1L && !is.na(pulses$serial[ph_idx[j]])) {
        ser_hit <- hit[!is.na(dep_ser[hit]) & dep_ser[hit] == pulses$serial[ph_idx[j]]]
        if (length(ser_hit) > 0L) hit <- ser_hit
      }
      if (length(hit) > 0L) dep_id[ph_idx[j]] <- ids[hit[1L]]
    }
  }

  pulses$deployment_id <- dep_id
  pulses
}

#' Find deployments in an imported sap flow record
#'
#' @description
#' Identifies the separate measurement campaigns (deployments) contained in one
#' imported record. A logger download file often spans more than one tree or
#' installation -- for example when a probe is moved between trees, restarted
#' after a battery outage, or concatenated from several loggers. Quality
#' control, zero-flow estimation, and wound correction should be run on one
#' deployment at a time.
#'
#' A new deployment starts whenever any of three rules is met:
#' \enumerate{
#'   \item a recording gap longer than `gap_hours` (default from the
#'     `deployments.gap_hours` setting, 168 hours or one week),
#'   \item a change in the logger serial number, or
#'   \item a user-supplied break point in `breaks` (for example a known
#'     reinstallation with no long gap).
#' }
#'
#' Placeholder rows added for missing pulses are not counted when calculating
#' deployment spans, pulse counts, intervals, or completeness. This function
#' inspects `x` and does not modify it.
#'
#' @param x Imported sap flow data: a `heat_pulse_data` object from
#'   [read_heat_pulse()] or a velocity table from [read_velocity()] (or any
#'   data frame with a `datetime` column). When a file
#'   held several probes, the reader returns a named list; give one of its
#'   elements, not the whole list.
#' @param gap_hours Positive numeric threshold in hours. Any gap between
#'   consecutive pulses longer than `gap_hours` starts a new deployment.
#'   `NULL` (default) uses the `deployments.gap_hours` setting (168 hours, one
#'   week).
#' @param breaks Optional break date-times (`POSIXct`, `Date`, or character
#'   strings such as `"2024-03-01 12:00"` interpreted in the data's time zone)
#'   at which to force a new deployment.
#'
#' @return A `data.frame` with one row per deployment, ordered by start time,
#'   containing:
#'   \describe{
#'     \item{`deployment_id`}{Character identifier (`<serial>_<YYYYMMDD>` or
#'       `deployment_<YYYYMMDD>`, made unique if needed).}
#'     \item{`logger_serial`}{Logger serial number, or `NA_character_` when
#'       unknown.}
#'     \item{`start`, `end`}{`POSIXct` timestamps of the first and last real
#'       pulses in the deployment.}
#'     \item{`n_days`}{Duration from `start` to `end` in days, rounded to
#'       0.1 days.}
#'     \item{`n_pulses`}{Integer count of unique real pulse timestamps.}
#'     \item{`interval_min`}{Modal pulse interval in minutes (rounded to
#'       0.1 minutes before taking the mode), or `NA_real_` when fewer than
#'       two pulses are present.}
#'     \item{`completeness_pct`}{Percentage of expected pulses observed (capped
#'       at 100), or `NA_real_` when `interval_min` is `NA`.}
#'     \item{`gap_before_hours`}{Time in hours from the previous deployment's
#'       `end` to this deployment's `start` (rounded to 2 decimal places), or
#'       `NA_real_` for the first deployment.}
#'   }
#'   Attributes `gap_hours` and `breaks` store the threshold and breaks used.
#'
#' @examples
#' t1 <- as.POSIXct("2024-03-01 00:00", tz = "UTC") + 3600 * (0:11)
#' t2 <- max(t1) + 10 * 86400 + 3600 * (0:11)  # a 10-day gap
#' times <- c(t1, t2)
#' vh <- data.frame(
#'   datetime = rep(times, each = 2),
#'   pulse_id = rep(seq_along(times), each = 2),
#'   method = "HRM",
#'   sensor_position = c("outer", "inner"),
#'   vh_raw_cm_hr = 5
#' )
#' find_deployments(vh)
#'
#' @seealso [select_deployment()], [read_heat_pulse()], [read_velocity()],
#'   [trim_to_days()]
#' @export
find_deployments <- function(x, gap_hours = NULL, breaks = NULL) {
  gap_used <- deployment_gap_hours(gap_hours)
  pulses <- pulse_deployments(x, gap_hours = gap_used, breaks = breaks)

  real <- pulses[pulses$real, , drop = FALSE]
  real <- real[order(real$datetime), , drop = FALSE]
  ids <- unique(real$deployment_id)

  n_dep <- length(ids)
  first_idx <- integer(n_dep)
  last_idx <- integer(n_dep)
  logger_serial <- rep(NA_character_, n_dep)
  n_pulses <- integer(n_dep)
  interval_min <- rep(NA_real_, n_dep)
  completeness_pct <- rep(NA_real_, n_dep)

  for (i in seq_len(n_dep)) {
    idx <- which(real$deployment_id == ids[i])
    first_idx[i] <- idx[1L]
    last_idx[i] <- idx[length(idx)]

    ser <- real$serial[idx]
    ser <- ser[!is.na(ser)]
    if (length(ser) > 0L) logger_serial[i] <- ser[1L]

    times <- unique(real$datetime[idx])
    n_pulses[i] <- length(times)
    if (n_pulses[i] >= 2L) {
      steps <- as.numeric(diff(times), units = "mins")
      steps <- steps[steps > 0]
      if (length(steps) > 0L) {
        tab <- table(round(steps, 1))
        iv <- as.numeric(names(tab)[which.max(tab)])
        interval_min[i] <- iv
        if (is.finite(iv) && iv > 0) {
          span_min <- as.numeric(difftime(times[n_pulses[i]], times[1L], units = "mins"))
          expected <- round(span_min / iv) + 1
          completeness_pct[i] <- min(100, round(100 * n_pulses[i] / expected, 1))
        }
      }
    }
  }

  starts <- real$datetime[first_idx]
  ends <- real$datetime[last_idx]
  n_days <- round(as.numeric(difftime(ends, starts, units = "days")), 1)
  gap_before <- if (n_dep > 1L) {
    c(NA_real_,
      round(as.numeric(difftime(starts[-1L], ends[-n_dep], units = "hours")), 2))
  } else {
    rep(NA_real_, n_dep)
  }

  out <- data.frame(
    deployment_id = ids,
    logger_serial = logger_serial,
    start = starts,
    end = ends,
    n_days = n_days,
    n_pulses = n_pulses,
    interval_min = interval_min,
    completeness_pct = completeness_pct,
    gap_before_hours = gap_before,
    stringsAsFactors = FALSE
  )
  attr(out, "gap_hours") <- gap_used
  attr(out, "breaks") <- breaks
  out
}

#' Select one deployment from an imported sap flow record
#'
#' @description
#' Restricts an imported heat pulse or velocity record to a single deployment
#' identified by [find_deployments()]. Use this after a reader
#' ([read_heat_pulse()] or [read_velocity()]) and before [sapflow()], so that
#' quality control, zero-flow anchors, and wound corrections apply to one
#' continuous installation on one tree.
#'
#' When `x` came from a sapfluxr reader, the chosen deployment is recorded in
#' its import call so [write_script()] writes `select_deployment()` directly
#' into the generated script's import lines. For ICT SFM1 velocity exports, each
#' deployment retains the logger settings (such as thermal diffusivity `k` and
#' wound coefficient) from the header section in which it began. For raw heat
#' pulse traces, the missing-pulse check is rerun on the kept deployment so its
#' gap report reflects that campaign rather than the whole file.
#'
#' @param x Imported sap flow data: a `heat_pulse_data` object from
#'   [read_heat_pulse()] or a velocity table from [read_velocity()] (or any
#'   data frame with a `datetime` column).
#' @param deployment_id Single character deployment id returned by
#'   [find_deployments()] with the same `gap_hours` and `breaks`.
#' @param gap_hours Positive numeric threshold in hours. Must match the value
#'   used in [find_deployments()]. `NULL` (default) uses the
#'   `deployments.gap_hours` setting (168 hours, one week).
#' @param breaks Optional break date-times (`POSIXct`, `Date`, or character
#'   strings in the data's time zone). Must match the value used in
#'   [find_deployments()].
#'
#' @return `x` restricted to the selected deployment, with the same class.
#'   Raw heat pulse records keep complete temperature traces and any
#'   missing-pulse placeholder rows that fall inside the deployment; velocity
#'   tables drop the `logger_serial` column and update their `sapfluxr_device`
#'   attribute.
#'
#' @examples
#' t1 <- as.POSIXct("2024-03-01 00:00", tz = "UTC") + 3600 * (0:11)
#' t2 <- max(t1) + 10 * 86400 + 3600 * (0:11)  # a 10-day gap
#' times <- c(t1, t2)
#' vh <- data.frame(
#'   datetime = rep(times, each = 2),
#'   pulse_id = rep(seq_along(times), each = 2),
#'   method = "HRM",
#'   sensor_position = c("outer", "inner"),
#'   vh_raw_cm_hr = 5
#' )
#' deps <- find_deployments(vh)
#' deps
#' second <- select_deployment(vh, deps$deployment_id[2])
#' nrow(second)
#'
#' @seealso [find_deployments()], [read_heat_pulse()], [read_velocity()],
#'   [sapflow()], [write_script()]
#' @export
select_deployment <- function(x, deployment_id, gap_hours = NULL, breaks = NULL) {
  if (!is.character(deployment_id) || length(deployment_id) != 1L ||
      is.na(deployment_id) || !nzchar(deployment_id)) {
    stop("`deployment_id` must be a single non-NA deployment id.", call. = FALSE)
  }

  pulses <- pulse_deployments(x, gap_hours = gap_hours, breaks = breaks)
  real <- pulses[pulses$real, , drop = FALSE]
  ids <- unique(real$deployment_id[order(real$datetime)])
  if (!deployment_id %in% ids) {
    stop(
      paste0("Deployment not found: ", deployment_id,
             ". Available: ", paste(ids, collapse = ", "), "."),
      call. = FALSE
    )
  }

  in_dep <- !is.na(pulses$deployment_id) & pulses$deployment_id == deployment_id
  kept <- pulses[in_dep, , drop = FALSE]
  kept_real <- kept[kept$real, , drop = FALSE]
  dep_start <- min(kept_real$datetime)
  ser_vals <- kept_real$serial[!is.na(kept_real$serial)]
  serial <- if (length(ser_vals) > 0L) ser_vals[1L] else NA_character_

  is_hp <- inherits(x, "heat_pulse_data") ||
    (is.list(x) && !is.data.frame(x) && is.data.frame(x$measurements))

  if (is_hp) {
    if (!all(is.na(pulses$row))) {
      keep <- rep(FALSE, nrow(x$diagnostics))
      keep[kept$row] <- TRUE
      out <- filter_heat_pulse_pulses(x, keep)
      kept_pids <- unique(out$diagnostics$pulse_id[!is.na(out$diagnostics$pulse_id)])
    } else {
      kept_pids <- unique(kept$pulse_id[!is.na(kept$pulse_id)])
      out <- x
      out$measurements <- x$measurements[
        x$measurements$pulse_id %in% kept_pids, , drop = FALSE
      ]
      if (!is.list(out$metadata)) out$metadata <- list()
      out$metadata$n_pulses <- length(kept_pids)
    }

    if (!is.list(out$metadata)) out$metadata <- list()
    out$metadata$deployment_id <- deployment_id
    if (is.data.frame(out$diagnostics) && "is_missing_pulse" %in% names(out$diagnostics)) {
      out$metadata$n_missing_pulses <- sum(out$diagnostics$is_missing_pulse %in% TRUE)
    }

    if (is.data.frame(out$measurements) && nrow(out$measurements) > 1L) {
      out$gap_detection <- tryCatch({
        g <- detect_and_fill_missing_pulse_timestamps(
          out$measurements,
          expected_interval_hours = NULL,
          max_gap_to_fill_hours = 24,
          verbose = FALSE
        )
        list(gap_report = g$gap_report, summary = g$summary)
      }, error = function(e) NULL)
    } else {
      out$gap_detection <- NULL
    }

    if (!is.na(serial)) {
      if (!is.list(out$metadata$device)) out$metadata$device <- list()
      out$metadata$device$serial <- serial
    }

    blocks <- out$metadata$device$blocks
    if (is.data.frame(blocks) && "block" %in% names(blocks)) {
      out$metadata$device$blocks <- blocks[blocks$block %in% kept_pids, , drop = FALSE]
    }
  } else {
    out <- x[kept$row, , drop = FALSE]
    if ("logger_serial" %in% names(out)) out$logger_serial <- NULL
    if (!inherits(out, "tbl_df")) rownames(out) <- NULL
    out <- copy_vh_attributes(x, out)

    device <- attr(out, "sapfluxr_device")
    if (is.list(device)) {
      device$unit <- deployment_id
      sec <- device$sections
      if (is.data.frame(sec) && nrow(sec) > 0L) {
        ser_match <- if (!is.na(serial) && "serial_number" %in% names(sec)) {
          !is.na(sec$serial_number) & sec$serial_number == serial
        } else {
          rep(TRUE, nrow(sec))
        }
        in_range <- if (all(c("start", "end") %in% names(sec))) {
          !is.na(sec$start) & !is.na(sec$end) &
            sec$start <= dep_start & dep_start <= sec$end
        } else {
          rep(FALSE, nrow(sec))
        }

        cand <- which(ser_match & in_range)
        if (length(cand) == 0L && !is.na(serial) && any(ser_match)) {
          cand <- which(ser_match)
        }
        if (length(cand) == 0L) cand <- seq_len(nrow(sec))
        if ("section" %in% names(sec)) cand <- cand[order(sec$section[cand])]
        pick <- cand[1L]

        fields <- c("serial_number", "instrument_name", "comment", "k",
                    "wound_coefficient", "vs_factor", "pulse_energy_j")
        for (f in intersect(fields, names(sec))) {
          val <- sec[[f]][pick]
          if (!is.na(val)) device[[f]] <- val
        }
        device$sections <- NULL
      } else {
        device$sections <- NULL
        if (!is.na(serial)) device$serial_number <- serial
      }
      attr(out, "sapfluxr_device") <- device
    }
  }

  breaks_arg <- if (!is.null(breaks) && length(breaks) > 0L) {
    trimws(format(breaks))
  } else {
    NULL
  }
  chain_call(
    x, out, "select_deployment",
    list(deployment_id, gap_hours = gap_hours, breaks = breaks_arg)
  )
}
