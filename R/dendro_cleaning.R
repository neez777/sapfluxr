# Dendrometer cleaning: sensor jumps, days when the sensor was not following
# the stem, and tree water deficit. An import-preparation step, chained after
# read_series() like apply_clock_offset() and trim_to_days().
# Drafted by the Antigravity CLI from a spec and reviewed.
# Design: knowledge_docs/function_reasoning/20261204_dendro_cleaning_reasoning.md

#' Default parameters for dendrometer cleaning
#'
#' Returns the \code{dendro} configuration block from \code{config_defaults()},
#' falling back to built-in defaults for any omitted fields.
#'
#' @return A named list of default dendrometer cleaning parameters:
#'   \code{resolution}, \code{jump_window_days}, \code{jump_k},
#'   \code{min_jump_steps}, \code{jump_group_hours}, \code{persistence_hours},
#'   \code{flat_steps}, \code{flat_days}, \code{settle_days}, and
#'   \code{settle_gap_days}.
#'
#' @keywords internal
#' @noRd
dendro_defaults <- function() {
  defaults <- list(
    resolution = NULL,
    jump_window_days = 3,
    jump_k = 4,
    min_jump_steps = 10,
    jump_group_hours = 2,
    persistence_hours = 24,
    flat_steps = 2,
    flat_days = 7,
    settle_days = 3,
    settle_gap_days = 2
  )
  cfg <- config_defaults()$dendro
  if (is.null(cfg)) {
    return(defaults)
  }
  for (nm in names(cfg)) {
    defaults[nm] <- list(cfg[[nm]])
  }
  defaults
}

#' Estimate sensor step resolution from a series
#'
#' Computes the smallest non-zero absolute difference between consecutive
#' non-\code{NA} values, ignoring numerical noise below \code{1e-9}.
#'
#' @param value Numeric vector of sensor readings (may contain \code{NA}).
#'
#' @return A single numeric value giving the estimated resolution in the units
#'   of \code{value}, or \code{NA_real_} if no non-zero difference exists.
#'
#' @keywords internal
#' @noRd
series_resolution <- function(value) {
  v <- value[!is.na(value)]
  if (length(v) < 2L) {
    return(NA_real_)
  }
  d <- abs(diff(as.numeric(v)))
  d <- d[is.finite(d) & d >= 1e-9]
  if (length(d) == 0L) {
    return(NA_real_)
  }
  min(d)
}

#' Detect persistent jump events in a dendrometer series
#'
#' Identifies sudden step changes (such as sensor resets or re-seatings) in a
#' sorted, non-\code{NA} dendrometer series by comparing each difference
#' against a rolling local scale, grouping nearby candidate changes, and
#' verifying that the shift persists after the event.
#'
#' @param t Numeric vector of timestamps in seconds since 1970-01-01 UTC,
#'   sorted in non-decreasing order.
#' @param v Numeric vector of dendrometer readings with no \code{NA} values,
#'   the same length as \code{t}.
#' @param resolution Positive numeric sensor resolution in the units of
#'   \code{v}.
#' @param jump_window_days Non-negative numeric half-width in calendar days
#'   used on each side of a day to compute the local 95th-percentile scale.
#' @param jump_k Numeric multiplier applied to the local scale to flag
#'   candidate changes.
#' @param min_jump_steps Numeric minimum change size expressed in multiples of
#'   \code{resolution}.
#' @param jump_group_hours Numeric maximum separation in hours between
#'   consecutive candidate changes for them to be grouped into one event.
#' @param persistence_hours Numeric window duration in hours before and after
#'   an event used to test whether the step persists.
#' @param tz Character string giving the site time zone used to assign readings
#'   to calendar days.
#'
#' @return A data frame with one row per individual change belonging to an
#'   accepted jump event and columns \code{index} (integer position of the
#'   later reading, \code{2..n}), \code{size} (numeric change \code{d}),
#'   \code{event} (integer event identifier), \code{event_time} (numeric
#'   timestamp of the later reading of the event's first change),
#'   \code{event_total} (numeric sum of the event's changes), and \code{shift}
#'   (numeric difference between post-event and pre-event medians). Returns a
#'   zero-row data frame if no events are accepted.
#'
#' @keywords internal
#' @noRd
dendro_jump_events <- function(t,
                               v,
                               resolution,
                               jump_window_days,
                               jump_k,
                               min_jump_steps,
                               jump_group_hours,
                               persistence_hours,
                               tz) {
  empty_events <- data.frame(
    index = integer(0),
    size = numeric(0),
    event = integer(0),
    event_time = numeric(0),
    event_total = numeric(0),
    shift = numeric(0),
    stringsAsFactors = FALSE
  )

  n <- length(t)
  if (n < 2L || is.na(resolution) || resolution <= 0) {
    return(empty_events)
  }

  dt <- diff(t)
  pos_dt <- dt[dt > 0]
  if (length(pos_dt) == 0L) {
    return(empty_events)
  }

  # Step 1: reporting interval as the most common positive difference (rounded to seconds)
  dt_round <- round(pos_dt)
  dt_round <- dt_round[dt_round > 0]
  if (length(dt_round) == 0L) {
    interval <- stats::median(pos_dt)
  } else {
    u_dt <- sort(unique(dt_round))
    counts <- tabulate(match(dt_round, u_dt))
    interval <- u_dt[which.max(counts)]
  }

  n_i <- pmax(1, round(dt / interval))
  d <- diff(v)
  abs_d <- abs(d)

  # Step 2: local scale per calendar day (95th percentile of |d| within window)
  day_d <- as.Date(as.POSIXct(t[-1L], origin = "1970-01-01", tz = tz), tz = tz)
  day_int <- as.integer(day_d)
  u_days <- sort(unique(day_int))
  by_day <- split(abs_d, factor(day_int, levels = u_days))
  n_days <- length(u_days)
  day_scale <- numeric(n_days)

  left <- 1L
  right <- 1L
  for (k in seq_len(n_days)) {
    d_k <- u_days[k]
    while (left <= n_days && u_days[left] < d_k - jump_window_days) {
      left <- left + 1L
    }
    while (right < n_days && u_days[right + 1L] <= d_k + jump_window_days) {
      right <- right + 1L
    }
    win_vals <- unlist(by_day[left:right], use.names = FALSE)
    day_scale[k] <- stats::quantile(win_vals, probs = 0.95, type = 7, names = FALSE)
  }
  day_scale <- pmax(day_scale, resolution)
  scale <- day_scale[match(day_int, u_days)]

  # Step 3: candidate step changes
  min_jump <- min_jump_steps * resolution
  cand <- which(abs_d > jump_k * scale * n_i & abs_d >= min_jump - 1e-9)
  if (length(cand) == 0L) {
    return(empty_events)
  }

  # Step 4: group candidates whose later-reading times are within jump_group_hours
  cand_t <- t[cand + 1L]
  group_sec <- jump_group_hours * 3600
  if (length(cand_t) > 1L) {
    new_group <- c(TRUE, diff(cand_t) > group_sec)
  } else {
    new_group <- TRUE
  }
  group_id <- cumsum(new_group)
  n_groups <- group_id[length(group_id)]

  # Step 5: persistence check per candidate event
  pers_sec <- persistence_hours * 3600
  accepted_rows <- vector("list", n_groups)
  ev_counter <- 0L

  for (g in seq_len(n_groups)) {
    ev_k <- cand[group_id == g]
    k_first <- ev_k[1L]
    k_last <- ev_k[length(ev_k)]

    t0 <- t[k_first]
    t1 <- t[k_last + 1L]

    # Exact index bounds for [t0 - pers_sec, t0] and [t1, t1 + pers_sec]
    b_lo <- findInterval(t0 - pers_sec, t, left.open = TRUE) + 1L
    b_hi <- findInterval(t0, t)
    before <- stats::median(v[b_lo:b_hi])

    a_lo <- findInterval(t1, t, left.open = TRUE) + 1L
    a_hi <- findInterval(t1 + pers_sec, t)
    after <- stats::median(v[a_lo:a_hi])

    total <- sum(d[ev_k])
    shift <- after - before
    tol <- 0.5 * max(abs(total), min_jump)

    # A spike that comes straight back has no lasting total: not a jump.
    if (abs(total) >= min_jump - 1e-9 && abs(shift - total) <= tol) {
      ev_counter <- ev_counter + 1L
      n_ev <- length(ev_k)
      accepted_rows[[ev_counter]] <- data.frame(
        index = as.integer(ev_k + 1L),
        size = as.numeric(d[ev_k]),
        event = rep(ev_counter, n_ev),
        event_time = rep(as.numeric(t[k_first + 1L]), n_ev),
        event_total = rep(as.numeric(total), n_ev),
        shift = rep(as.numeric(shift), n_ev),
        stringsAsFactors = FALSE
      )
    }
  }

  if (ev_counter == 0L) {
    return(empty_events)
  }

  out <- do.call(rbind, accepted_rows[seq_len(ev_counter)])
  rownames(out) <- NULL
  out
}

#' Summarise daily dendrometer behaviour and quality flags
#'
#' Computes daily swing and net change for each calendar day with at least two
#' non-\code{NA} readings, then flags periods where the sensor is not
#' responding (stuck flat) or still settling in after installation, a flat
#' spell, or a multi-day data gap.
#'
#' @param t Numeric vector of timestamps in seconds since 1970-01-01 UTC.
#' @param v Numeric vector of dendrometer readings (may contain \code{NA}),
#'   the same length as \code{t}.
#' @param tz Character string giving the site time zone used to define calendar
#'   days.
#' @param resolution Numeric sensor resolution in the units of \code{v} (may be
#'   \code{NA} for a completely constant series).
#' @param flat_steps Numeric maximum daily swing in multiples of
#'   \code{resolution} considered flat.
#' @param flat_days Integer minimum number of consecutive flat calendar days
#'   required to flag a \code{"not responding"} run.
#' @param settle_days Integer number of consecutive calendar days, together
#'   without a sustained trend, required to end a \code{"settling in"} period.
#' @param settle_gap_days Integer minimum number of consecutive calendar days
#'   with no readings that triggers a new \code{"settling in"} period.
#'
#' @return A data frame with one row per calendar day having at least two
#'   non-\code{NA} readings and columns \code{date} (\code{Date}),
#'   \code{swing} (numeric), \code{net} (numeric), \code{flag} (\code{"OK"} or
#'   \code{"SUSPECT"}), and \code{reason} (\code{NA_character_},
#'   \code{"not responding"}, or \code{"settling in"}).
#'
#' @keywords internal
#' @noRd
dendro_day_flags <- function(t,
                             v,
                             tz,
                             resolution,
                             flat_steps,
                             flat_days,
                             settle_days,
                             settle_gap_days) {
  empty_flags <- data.frame(
    date = as.Date(character(0)),
    swing = numeric(0),
    net = numeric(0),
    flag = character(0),
    reason = character(0),
    stringsAsFactors = FALSE
  )

  keep <- !is.na(v) & !is.na(t)
  t <- t[keep]
  v <- v[keep]
  if (length(t) < 2L) {
    return(empty_flags)
  }

  if (is.unsorted(t)) {
    ord <- order(t)
    t <- t[ord]
    v <- v[ord]
  }

  day_d <- as.Date(as.POSIXct(t, origin = "1970-01-01", tz = tz), tz = tz)
  day_int <- as.integer(day_d)
  u_days <- sort(unique(day_int))
  by_day <- split(v, factor(day_int, levels = u_days))
  valid <- lengths(by_day) >= 2L
  if (!any(valid)) {
    return(empty_flags)
  }

  by_day <- by_day[valid]
  d_int <- u_days[valid]
  dates <- as.Date(d_int, origin = "1970-01-01")
  m <- length(dates)

  swing <- vapply(
    by_day,
    function(x) max(x) - min(x),
    numeric(1),
    USE.NAMES = FALSE
  )
  net <- vapply(
    by_day,
    function(x) x[length(x)] - x[1L],
    numeric(1),
    USE.NAMES = FALSE
  )

  flat_limit <- if (is.na(resolution)) 1e-9 else flat_steps * resolution + 1e-9
  flat_day <- swing <= flat_limit

  # Runs of at least flat_days consecutive calendar days that are flat
  not_responding <- logical(m)
  f_idx <- which(flat_day)
  if (length(f_idx) > 0L) {
    f_days <- d_int[f_idx]
    run_start <- if (length(f_days) > 1L) c(TRUE, diff(f_days) != 1L) else TRUE
    run_id <- cumsum(run_start)
    run_len <- tabulate(run_id)[run_id]
    not_responding[f_idx[run_len >= flat_days]] <- TRUE
  }

  # The record has settled from day j when day j cycles (its net change is at
  # most half its swing) and days j to j + settle_days - 1 are consecutive,
  # each moves by more than the flat limit, and together show no sustained
  # trend: their net changes add up to at most half their combined swing. A
  # band bedding in ramps the same way day after day and fails; a stem that
  # swells on a wet day and shrinks on the next passes.
  begins_settled <- logical(m)
  if (settle_days <= 0L) {
    begins_settled[] <- TRUE
  } else if (m >= settle_days) {
    moving <- swing > flat_limit
    for (j in seq_len(m - settle_days + 1L)) {
      w <- j:(j + settle_days - 1L)
      if (all(moving[w]) && abs(net[j]) <= 0.5 * swing[j] &&
          d_int[w[length(w)]] - d_int[j] == settle_days - 1L &&
          abs(sum(net[w])) <= 0.5 * sum(swing[w])) {
        begins_settled[j] <- TRUE
      }
    }
  }

  # Settling start points: first day, day after a not-responding run, or after a gap
  is_start <- logical(m)
  is_start[1L] <- TRUE
  if (m > 1L) {
    for (j in 2L:m) {
      after_flat <- not_responding[j - 1L] && !not_responding[j]
      after_gap <- (d_int[j] - d_int[j - 1L] - 1L) >= settle_gap_days
      if (after_flat || after_gap) {
        is_start[j] <- TRUE
      }
    }
  }

  settling <- logical(m)
  in_settling <- FALSE
  for (j in seq_len(m)) {
    if (is_start[j]) {
      in_settling <- TRUE
    }
    if (in_settling) {
      if (begins_settled[j]) {
        in_settling <- FALSE
      } else if (!not_responding[j]) {
        settling[j] <- TRUE
      }
    }
  }

  flag <- rep("OK", m)
  reason <- rep(NA_character_, m)
  flag[not_responding] <- "SUSPECT"
  reason[not_responding] <- "not responding"
  flag[settling] <- "SUSPECT"
  reason[settling] <- "settling in"

  data.frame(
    date = dates,
    swing = swing,
    net = net,
    flag = flag,
    reason = reason,
    stringsAsFactors = FALSE
  )
}

#' Clean dendrometer time series and compute tree water deficit
#'
#' Detects and removes artificial step jumps (such as sensor resets, battery
#' swaps, or stem re-seatings) from dendrometer series, flags periods where the
#' sensor is stuck or still settling into the bark, and calculates tree water
#' deficit (TWD) from the cleaned, good-quality readings. Non-dendrometer rows
#' in the input table (for example soil moisture) are left untouched and
#' returned alongside the cleaned dendrometer rows.
#'
#' @param series A data frame or tibble containing auxiliary series with columns
#'   \code{datetime} (\code{POSIXct}, with \code{tzone} attribute set to the
#'   site time zone), \code{series} (character identifier), \code{variable}
#'   (character, including \code{"dendrometer"}), \code{value} (numeric, in
#'   series units such as um, may contain \code{NA}), and \code{unit}
#'   (character).
#' @param resolution Numeric sensor step resolution in the units of
#'   \code{value} (typically um). When \code{NULL} (the default), estimated
#'   separately for each dendrometer series from the smallest non-zero
#'   consecutive difference.
#' @param jump_k Numeric threshold multiplier (dimensionless) applied to the
#'   local daily scale when flagging candidate jumps. Defaults to the
#'   \code{dendro.jump_k} setting (\code{4}).
#' @param min_jump_steps Numeric minimum jump magnitude expressed in multiples
#'   of \code{resolution} (dimensionless steps). Defaults to the
#'   \code{dendro.min_jump_steps} setting (\code{10}).
#' @param jump_window_days Numeric half-window width in calendar days used on
#'   each side of a day to estimate the local scale of consecutive differences.
#'   Defaults to the \code{dendro.jump_window_days} setting (\code{3}).
#' @param flat_steps Numeric maximum daily swing expressed in multiples of
#'   \code{resolution} (dimensionless steps) classified as a flat day. Defaults
#'   to the \code{dendro.flat_steps} setting (\code{2}).
#' @param flat_days Integer minimum number of consecutive flat calendar days
#'   required to flag a sensor as \code{"not responding"}. Defaults to the
#'   \code{dendro.flat_days} setting (\code{7}): a stem in cool, wet weather can barely move
#'   for several days, while a stuck sensor stays flat for longer.
#' @param settle_days Integer number of consecutive calendar days, together
#'   without a sustained trend, required before a sensor is no longer flagged
#'   as \code{"settling in"}. Defaults to the
#'   \code{dendro.settle_days} setting (\code{3}).
#' @param keep_jumps Optional vector of \code{POSIXct} or character timestamps
#'   (parsed in \code{tz}) identifying real biological or deliberate jumps that
#'   should be retained rather than removed. Any detected jump event whose
#'   first-change time lies within 60 seconds of a supplied timestamp is kept
#'   uncorrected.
#' @param tz Optional character string giving the site time zone (for example
#'   \code{"Australia/Perth"} or \code{"UTC"}). Defaults to the \code{tzone}
#'   attribute of \code{series$datetime}, or \code{"UTC"} if unset.
#'
#' @return The input data frame or tibble in its original row order, preserving
#'   its class, with seven added columns:
#'   \describe{
#'     \item{\code{value_clean}}{Numeric cleaned reading in the original series
#'       units, with corrected jumps subtracted cumulatively (\code{NA} stays
#'       \code{NA}; unchanged for non-dendrometer rows).}
#'     \item{\code{twd}}{Numeric tree water deficit in the original series units
#'       (typically um), computed as \code{cummax(value_clean) - value_clean}
#'       over non-\code{NA}, \code{"OK"} dendrometer readings in time order,
#'       restarting after each flagged stretch or long gap (\code{NA}
#'       elsewhere).}
#'     \item{\code{jump}}{Numeric step change detected at each reading in
#'       accepted jump events (both removed and kept), and \code{0} elsewhere.}
#'     \item{\code{jump_removed}}{Logical indicating whether a detected jump at
#'       that reading was subtracted from \code{value_clean}.}
#'     \item{\code{resolution}}{Numeric resolution used for each dendrometer
#'       series (\code{NA} for non-dendrometer rows).}
#'     \item{\code{quality_flag}}{Character quality flag per reading:
#'       \code{"OK"} or \code{"SUSPECT"}.}
#'     \item{\code{flag_reason}}{Character explanation when
#'       \code{quality_flag} is \code{"SUSPECT"} (\code{"not responding"} or
#'       \code{"settling in"}), and \code{NA_character_} when \code{"OK"}.}
#'   }
#'
#' @details
#' Each dendrometer \code{series} identifier is processed independently in
#' chronological order:
#'
#' \strong{Jump detection and correction.} Consecutive differences between
#' non-\code{NA} readings are compared against a local daily scale (the 95th
#' percentile of absolute differences within \code{jump_window_days} on either
#' side, floored at \code{resolution}), scaled by the gap length in reporting
#' intervals. Differences exceeding both \code{jump_k} times the scaled local
#' spread and \code{min_jump_steps} resolution steps are grouped into events
#' when consecutive candidates fall within the configured grouping window. An
#' event is accepted only if the change in 24-hour median level across the
#' event matches the summed step size within tolerance, rejecting transient
#' spikes. Accepted events are subtracted cumulatively unless matched within
#' 60 seconds by \code{keep_jumps}.
#'
#' \strong{Daily quality flags.} Daily swing (maximum minus minimum) and net
#' change (last minus first) are calculated on \code{value_clean} for each
#' calendar day with at least two non-\code{NA} readings. Runs of at least
#' \code{flat_days} consecutive calendar days with swing within
#' \code{flat_steps * resolution} are flagged \code{"SUSPECT"} with reason
#' \code{"not responding"}. Following the start of the series, any
#' not-responding run, or a gap of at least the configured number of missing
#' calendar days, non-flat days are flagged \code{"SUSPECT"} with reason
#' \code{"settling in"} until \code{settle_days} consecutive days, the first
#' of which cycles (net change at most half its swing), each move by more than
#' the flat limit and together show no sustained trend (the sum of their net
#' changes is at most half the sum of their swings). A band
#' bedding in ramps the same way day after day; a stem that swells on a wet
#' day and shrinks on the next has settled.
#'
#' \strong{Tree water deficit (TWD).} TWD follows the zero-growth concept,
#' measuring reversible stem shrinkage below the historical running maximum
#' (\code{cummax(value_clean) - value_clean}). Only non-\code{NA} readings
#' flagged \code{"OK"} contribute to the running maximum so that settling drift
#' or flat-line artefacts do not bias subsequent TWD values. The running
#' maximum restarts after any flagged stretch and after a gap of at least the
#' configured number of days (\code{settle_gap_days}), because the band may
#' have been moved or reinstalled and levels either side cannot be compared.
#'
#' @seealso \code{\link{dendro_jumps}} to extract a summary table of detected
#'   jump events.
#'
#' @export
#'
#' @examples
#' t0 <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
#' dt <- seq(t0, by = "15 min", length.out = 10L * 96L)
#' hrs <- as.numeric(difftime(dt, t0, units = "hours"))
#' val <- round(1000 + 20 * cos(2 * pi * hrs / 24) + 0.1 * hrs)
#' val[seq(5L * 96L + 49L, length(val))] <-
#'   val[seq(5L * 96L + 49L, length(val))] + 40
#'
#' dendro_tbl <- tibble::tibble(
#'   datetime = dt,
#'   series = "tree_01",
#'   variable = "dendrometer",
#'   value = val,
#'   unit = "um"
#' )
#'
#' cleaned <- clean_dendro(dendro_tbl)
#' dendro_jumps(cleaned)
clean_dendro <- function(series,
                         resolution = NULL,
                         jump_k = NULL,
                         min_jump_steps = NULL,
                         jump_window_days = NULL,
                         flat_steps = NULL,
                         flat_days = NULL,
                         settle_days = NULL,
                         keep_jumps = NULL,
                         tz = NULL) {
  if (!is.data.frame(series)) {
    stop("`series` must be a data frame or tibble.", call. = FALSE)
  }
  req_cols <- c("datetime", "series", "variable", "value")
  missing_cols <- setdiff(req_cols, names(series))
  if (length(missing_cols) > 0L) {
    stop(
      "Missing required column(s) in `series`: ",
      paste(missing_cols, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  is_dendro <- !is.na(series$variable) & series$variable == "dendrometer"
  if (!any(is_dendro)) {
    stop(
      "No dendrometer rows found in `series` (expected `variable == \"dendrometer\"`).",
      call. = FALSE
    )
  }

  tz_argument <- tz
  if (is.null(tz)) {
    dt_tz <- attr(series$datetime, "tzone")
    if (!is.null(dt_tz) && length(dt_tz) >= 1L && nzchar(dt_tz[1L])) {
      tz <- dt_tz[1L]
    } else {
      tz <- "UTC"
    }
  }

  defs <- dendro_defaults()
  res_use <- if (is.null(resolution)) defs$resolution else resolution
  jump_k_use <- if (is.null(jump_k)) defs$jump_k else jump_k
  min_jump_steps_use <- if (is.null(min_jump_steps)) defs$min_jump_steps else min_jump_steps
  jump_window_days_use <- if (is.null(jump_window_days)) defs$jump_window_days else jump_window_days
  flat_steps_use <- if (is.null(flat_steps)) defs$flat_steps else flat_steps
  flat_days_use <- if (is.null(flat_days)) defs$flat_days else flat_days
  settle_days_use <- if (is.null(settle_days)) defs$settle_days else settle_days
  jump_group_hours_use <- defs$jump_group_hours
  persistence_hours_use <- defs$persistence_hours
  settle_gap_days_use <- defs$settle_gap_days

  keep_sec <- numeric(0)
  if (!is.null(keep_jumps)) {
    if (inherits(keep_jumps, "POSIXct")) {
      keep_dt <- keep_jumps
    } else if (inherits(keep_jumps, "POSIXlt")) {
      keep_dt <- as.POSIXct(keep_jumps)
    } else if (is.character(keep_jumps)) {
      keep_dt <- as.POSIXct(keep_jumps, tz = tz)
    } else {
      stop("`keep_jumps` must be POSIXct or character timestamps.", call. = FALSE)
    }
    if (any(is.na(keep_dt))) {
      stop("Could not parse all timestamps in `keep_jumps`.", call. = FALSE)
    }
    keep_sec <- as.numeric(keep_dt)
  }

  n_rows <- nrow(series)
  value_clean <- as.numeric(series$value)
  twd <- rep(NA_real_, n_rows)
  jump <- rep(0, n_rows)
  jump_removed <- rep(FALSE, n_rows)
  res_col <- rep(NA_real_, n_rows)
  quality_flag <- rep("OK", n_rows)
  flag_reason <- rep(NA_character_, n_rows)

  dendro_rows <- which(is_dendro)
  s_vals <- series$series[dendro_rows]
  if (any(is.na(s_vals))) {
    stop("Dendrometer rows must not have NA values in `series`.", call. = FALSE)
  }
  row_groups <- split(dendro_rows, s_vals)

  for (idx_orig in row_groups) {
    t_all <- as.numeric(series$datetime[idx_orig])
    ord <- order(t_all)
    idx <- idx_orig[ord]
    t_s <- t_all[ord]
    v_s <- as.numeric(series$value[idx])
    n_s <- length(idx)

    res_s <- if (is.null(res_use)) series_resolution(v_s) else as.numeric(res_use)
    res_col[idx] <- res_s

    valid_pos <- which(!is.na(v_s) & !is.na(t_s))
    v_clean_s <- v_s
    jump_s <- rep(0, n_s)
    jump_rem_s <- rep(FALSE, n_s)

    if (length(valid_pos) >= 2L && !is.na(res_s)) {
      ev <- dendro_jump_events(
        t = t_s[valid_pos],
        v = v_s[valid_pos],
        resolution = res_s,
        jump_window_days = jump_window_days_use,
        jump_k = jump_k_use,
        min_jump_steps = min_jump_steps_use,
        jump_group_hours = jump_group_hours_use,
        persistence_hours = persistence_hours_use,
        tz = tz
      )

      if (nrow(ev) > 0L) {
        full_pos <- valid_pos[ev$index]
        jump_s[full_pos] <- ev$size

        if (length(keep_sec) > 0L) {
          ev_kept <- vapply(
            ev$event_time,
            function(et) any(abs(keep_sec - et) <= 60),
            logical(1)
          )
        } else {
          ev_kept <- rep(FALSE, nrow(ev))
        }

        removed_flag <- !ev_kept
        jump_rem_s[full_pos] <- removed_flag

        corr_change <- rep(0, n_s)
        corr_change[full_pos[removed_flag]] <- ev$size[removed_flag]
        cum_corr <- cumsum(corr_change)
        v_clean_s[valid_pos] <- v_s[valid_pos] - cum_corr[valid_pos]
      }
    }

    day_flags <- dendro_day_flags(
      t = t_s,
      v = v_clean_s,
      tz = tz,
      resolution = res_s,
      flat_steps = flat_steps_use,
      flat_days = flat_days_use,
      settle_days = settle_days_use,
      settle_gap_days = settle_gap_days_use
    )

    qflag_s <- rep("OK", n_s)
    freason_s <- rep(NA_character_, n_s)
    if (nrow(day_flags) > 0L) {
      reading_dates <- as.Date(
        as.POSIXct(t_s, origin = "1970-01-01", tz = tz),
        tz = tz
      )
      m_day <- match(reading_dates, day_flags$date)
      matched <- !is.na(m_day)
      qflag_s[matched] <- day_flags$flag[m_day[matched]]
      freason_s[matched] <- day_flags$reason[m_day[matched]]
    }

    twd_s <- rep(NA_real_, n_s)
    ok_idx <- which(!is.na(v_clean_s) & qflag_s == "OK")
    if (length(ok_idx) > 0L) {
      v_ok <- v_clean_s[ok_idx]
      # The running maximum restarts after a flagged stretch or a long gap:
      # the band may have been moved or reinstalled, so levels on either side
      # cannot be compared.
      n_flagged <- cumsum(qflag_s != "OK")[ok_idx]
      long_gap <- diff(t_s[ok_idx]) >= settle_gap_days_use * 86400
      new_segment <- c(TRUE, diff(n_flagged) > 0L | long_gap)
      segment <- cumsum(new_segment)
      twd_s[ok_idx] <- stats::ave(v_ok, segment, FUN = cummax) - v_ok
    }

    value_clean[idx] <- v_clean_s
    twd[idx] <- twd_s
    jump[idx] <- jump_s
    jump_removed[idx] <- jump_rem_s
    quality_flag[idx] <- qflag_s
    flag_reason[idx] <- freason_s
  }

  out <- series
  out$value_clean <- value_clean
  out$twd <- twd
  out$jump <- jump
  out$jump_removed <- jump_removed
  out$resolution <- res_col
  out$quality_flag <- quality_flag
  out$flag_reason <- flag_reason

  if (!is.null(attr(series, "sapfluxr_call"))) {
    attr(out, "sapfluxr_call") <- attr(series, "sapfluxr_call")
  }
  class(out) <- class(series)

  out <- chain_call(
    series,
    out,
    "clean_dendro",
    list(
      resolution = resolution,
      jump_k = jump_k,
      min_jump_steps = min_jump_steps,
      jump_window_days = jump_window_days,
      flat_steps = flat_steps,
      flat_days = flat_days,
      settle_days = settle_days,
      keep_jumps = if (!is.null(keep_jumps)) {
        format(as.POSIXct(keep_jumps, tz = tz), "%Y-%m-%d %H:%M:%S")
      },
      tz = tz_argument
    )
  )

  out
}

#' Jumps found by clean_dendro()
#'
#' Lists the sensor jumps [clean_dendro()] found: one row per jump, with its
#' size and whether it was removed. A jump made of several changes close
#' together (a site visit often moves the band more than once) is one row.
#'
#' @param series A series table returned by [clean_dendro()].
#' @return A tibble with one row per jump: `series`, `datetime` (the first
#'   reading after the jump began; give it to `keep_jumps` to keep that
#'   jump), `size` (the total change, in the series' units, for example um)
#'   and `removed` (whether it was taken out of `value_clean`).
#' @seealso [clean_dendro()]
#' @export
#'
#' @examples
#' t0 <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
#' dt <- seq(t0, by = "15 min", length.out = 10L * 96L)
#' hrs <- as.numeric(difftime(dt, t0, units = "hours"))
#' val <- round(1000 + 20 * cos(2 * pi * hrs / 24))
#' later <- seq(5L * 96L + 49L, length(val))
#' val[later] <- val[later] + 40
#' dendro_tbl <- data.frame(datetime = dt, series = "tree_01",
#'                          variable = "dendrometer", value = val, unit = "um")
#' dendro_jumps(clean_dendro(dendro_tbl))
dendro_jumps <- function(series) {
  if (!is.data.frame(series) || !"jump" %in% names(series)) {
    stop("`series` has no `jump` column: run clean_dendro() first.", call. = FALSE)
  }
  no_time <- series$datetime[0]
  empty <- tibble::tibble(series = character(), datetime = no_time,
                          size = numeric(), removed = logical())
  idx <- which(!is.na(series$jump) & series$jump != 0)
  if (length(idx) == 0L) return(empty)
  idx <- idx[order(as.character(series$series[idx]), series$datetime[idx])]
  ids <- as.character(series$series[idx])
  times <- as.numeric(series$datetime[idx])
  # Changes of one series within the grouping window are one jump, as in
  # clean_dendro().
  gap <- dendro_defaults()$jump_group_hours * 3600
  new_event <- c(TRUE, ids[-1] != ids[-length(ids)] | diff(times) > gap)
  event <- cumsum(new_event)
  first <- idx[new_event]
  # Computed before tibble(), where the new `series` column would mask the
  # argument of the same name.
  first_series <- as.character(series$series[first])
  first_time <- series$datetime[first]
  size <- as.numeric(tapply(series$jump[idx], event, sum))
  removed <- as.logical(tapply(series$jump_removed[idx], event, all))
  tibble::tibble(series = first_series, datetime = first_time,
                 size = size, removed = removed)
}
