# Per-pulse heat pulse maths for every pulse at once, as matrices with one row
# per pulse and one column per sample, replacing a per-pulse loop. Reasoning:
# knowledge_docs/function_reasoning/20261215_velocity_matrix_maths_reasoning.md

#' Arrange raw heat pulse measurements into per-group trace matrices
#'
#' Orders measurement rows stably by `pulse_id` (dropping missing `pulse_id`
#' values, or keeping rows as given when already sorted with no `NA`), detects
#' each pulse's sampling interval `dt`, marks pulses without pre-pulse samples
#' as failed, and packs the remaining pulses into groups that share the same
#' `(n, dt, pre_rows, short_rows)` so each group's four sensor traces form
#' rectangular matrices (one row per pulse, one column per sample).
#'
#' @param measurements Data frame with `datetime` (`POSIXct`), `pulse_id`,
#'   `do`, `di`, `uo` and `ui`.
#' @param pre_pulse Numeric pre-pulse duration in seconds.
#' @param short_window Numeric short baseline window duration in seconds.
#'
#' @return List with `pulse_id` (integer), `datetime` (`POSIXct`, first sample
#'   of each pulse), `dt` (numeric), `pre_rows` (integer), `short_rows`
#'   (integer), `failed` (logical), and `groups` (list of lists with `pulses`,
#'   `n`, `dt`, `pre_rows`, `short_rows` and `traces = list(do, di, uo, ui)`).
#'
#' @keywords internal
#' @noRd
pulse_traces <- function(measurements, pre_pulse, short_window) {
  ids <- measurements$pulse_id
  o <- if (anyNA(ids) || is.unsorted(ids)) {
    ord <- order(ids)
    ord[!is.na(ids[ord])]
  }
  pick <- function(v) if (is.null(o)) v else v[o]

  runs <- rle(as.integer(pick(ids)))
  n_rows <- as.integer(runs$lengths)
  ends <- cumsum(n_rows)
  starts <- ends - n_rows + 1L
  n_pulses <- length(runs$values)
  dt_first <- pick(measurements$datetime)[starts]

  if (n_pulses == 0L) {
    return(list(
      pulse_id = integer(0L),
      datetime = dt_first,
      dt = numeric(0L),
      pre_rows = integer(0L),
      short_rows = integer(0L),
      failed = logical(0L),
      groups = list()
    ))
  }

  time <- as.numeric(pick(measurements$datetime))
  nd <- pmin(4L, pmax(0L, n_rows - 1L))
  k <- rep(1:4, each = n_pulses)
  avail <- matrix(k <= nd, nrow = n_pulses, ncol = 4L)
  idx <- rep(starts, 4L) + k
  diffs <- matrix(NA_real_, nrow = n_pulses, ncol = 4L)
  diffs[avail] <- time[idx[avail]] - time[idx[avail] - 1L]

  has_na <- rowSums(avail & is.na(diffs)) > 0L
  valid <- nd >= 1L & !has_na
  d1 <- diffs[, 1L]
  same <- valid & rowSums(avail & (diffs != d1), na.rm = TRUE) == 0L
  other <- valid & !same

  dt <- rep(1, n_pulses)
  dt[same] <- d1[same]
  if (any(other)) {
    dt[other] <- apply(
      diffs[other, , drop = FALSE], 1L, stats::median, na.rm = TRUE
    )
  }
  dt[is.na(dt) | !(dt > 0)] <- 1

  pre_rows <- as.integer(round(pre_pulse / dt))
  short_rows <- pmax(1L, as.integer(round(short_window / dt)))
  failed <- pre_rows < 1L

  ok <- which(!failed)
  groups <- if (length(ok) == 0L) {
    list()
  } else {
    do_v <- as.numeric(pick(measurements$do))
    di_v <- as.numeric(pick(measurements$di))
    uo_v <- as.numeric(pick(measurements$uo))
    ui_v <- as.numeric(pick(measurements$ui))

    key <- paste(
      n_rows[ok], sprintf("%.17g", dt[ok]), pre_rows[ok], short_rows[ok],
      sep = "|"
    )
    splits <- split(ok, factor(key, levels = unique(key)))

    unname(lapply(splits, function(pulses) {
      p1 <- pulses[1L]
      ng <- n_rows[p1]
      nr <- length(pulses)
      row_idx <- rep(starts[pulses], each = ng) + seq.int(0L, ng - 1L)
      list(
        pulses = pulses,
        n = ng,
        dt = dt[p1],
        pre_rows = pre_rows[p1],
        short_rows = short_rows[p1],
        traces = list(
          do = matrix(do_v[row_idx], nrow = nr, ncol = ng, byrow = TRUE),
          di = matrix(di_v[row_idx], nrow = nr, ncol = ng, byrow = TRUE),
          uo = matrix(uo_v[row_idx], nrow = nr, ncol = ng, byrow = TRUE),
          ui = matrix(ui_v[row_idx], nrow = nr, ncol = ng, byrow = TRUE)
        )
      )
    }))
  }

  list(
    pulse_id = as.integer(runs$values),
    datetime = dt_first,
    dt = dt,
    pre_rows = pre_rows,
    short_rows = short_rows,
    failed = failed,
    groups = groups
  )
}

#' Pre-pulse baseline temperature per pulse
#'
#' Computes one background temperature per row of a raw temperature matrix `T`,
#' reproducing `calculate_baseline()` in vectorised form over pulses.
#'
#' @param T Numeric matrix of raw temperatures (rows = pulses, columns =
#'   samples).
#' @param method Character baseline method: `"mean_30s"`, `"mean_3s"` or
#'   `"slope_intercept"`.
#' @param pre_rows Integer number of pre-pulse samples shared by the group.
#' @param short_rows Integer number of samples in the short pre-pulse window.
#'
#' @return Numeric vector of length `nrow(T)` containing one baseline per
#'   pulse (`NaN` when all pre-pulse samples are missing).
#'
#' @keywords internal
#' @noRd
row_baseline <- function(T, method, pre_rows, short_rows) {
  allowed <- c("mean_30s", "mean_3s", "slope_intercept")
  if (!is.character(method) || length(method) != 1L || !method %in% allowed) {
    stop(
      "Baseline method is not recognised. Must be one of: ",
      paste(allowed, collapse = ", "), ".",
      call. = FALSE
    )
  }

  end_row <- min(as.integer(pre_rows), ncol(T))
  if (end_row < 1L) {
    return(rep(NaN, nrow(T)))
  }

  if (method == "mean_30s") {
    return(rowMeans(T[, seq_len(end_row), drop = FALSE], na.rm = TRUE))
  }

  if (method == "mean_3s") {
    start_col <- max(1L, end_row - as.integer(short_rows) + 1L)
    return(rowMeans(T[, seq.int(start_col, end_row), drop = FALSE], na.rm = TRUE))
  }

  y <- T[, seq_len(end_row), drop = FALSE]
  valid <- !is.na(y)
  cnt <- rowSums(valid)

  x <- matrix(
    as.numeric(seq_len(end_row)),
    nrow = nrow(y),
    ncol = end_row,
    byrow = TRUE
  )
  x[!valid] <- NA_real_

  xbar <- rowMeans(x, na.rm = TRUE)
  ybar <- rowMeans(y, na.rm = TRUE)
  dx <- x - xbar
  dy <- y - ybar
  sxx <- rowSums(dx * dx, na.rm = TRUE)
  sxy <- rowSums(dx * dy, na.rm = TRUE)

  slope <- sxy / sxx
  intercept <- ybar - slope * xbar
  out <- intercept + slope * pre_rows

  short <- cnt < 2L
  out[short] <- ybar[short]
  out
}

#' Post-pulse temperature rises per pulse
#'
#' Subtracts each pulse's baseline temperature from its trace and masks the
#' pre-pulse columns (`1..pre_rows`) to `NA`.
#'
#' @param T Numeric matrix of raw temperatures (rows = pulses).
#' @param baseline Numeric vector of baseline temperatures, one per row.
#' @param pre_rows Integer number of pre-pulse columns to mask.
#'
#' @return Numeric matrix of the same dimensions as `T`.
#'
#' @keywords internal
#' @noRd
row_rises <- function(T, baseline, pre_rows) {
  D <- T - baseline
  pre_bound <- min(max(0L, as.integer(pre_rows)), ncol(T))
  if (pre_bound > 0L) {
    D[, seq_len(pre_bound)] <- NA_real_
  }
  D
}

#' HRM measurement window columns and bounds
#'
#' Selects the 1-based sample columns whose time after pulse onset lies in
#' `[hrm_start + offset - dt / 2, hrm_end + offset - dt / 2)`.
#'
#' @param n Integer number of samples per pulse.
#' @param pre_rows Integer number of pre-pulse samples.
#' @param dt Numeric sampling interval in seconds.
#' @param hrm_start Numeric HRM window start in seconds.
#' @param hrm_end Numeric HRM window end in seconds.
#' @param offset Numeric timing offset in seconds (`tp_1` for `"pulse_end"`,
#'   `0` for `"pulse_start"`).
#'
#' @return List with `cols` (integer vector of 1-based column indices),
#'   `start` and `end` (numeric times in seconds, or `NA_real_` when empty).
#'
#' @keywords internal
#' @noRd
hrm_window <- function(n, pre_rows, dt, hrm_start, hrm_end, offset) {
  tp <- (seq_len(n) - 1L - pre_rows) * dt
  lo <- (hrm_start + offset) - dt / 2
  hi <- (hrm_end + offset) - dt / 2
  cols <- which(tp >= lo & tp < hi)

  if (length(cols) == 0L) {
    return(list(cols = integer(0L), start = NA_real_, end = NA_real_))
  }

  list(cols = cols, start = tp[cols[1L]], end = tp[cols[length(cols)]])
}

#' Heat ratio method (HRM) temperature rise ratio per pulse
#'
#' Computes the downstream-to-upstream temperature rise ratio over the HRM
#' window columns for every pulse, reproducing `calc_hrm_ratios_buf()`.
#'
#' @param down Numeric matrix of downstream temperature rises (rows = pulses).
#' @param up Numeric matrix of upstream temperature rises (rows = pulses).
#' @param cols Integer vector of 1-based window column indices.
#' @param averaging Character averaging mode: `"ratio_of_means"` or
#'   `"mean_of_ratios"`.
#'
#' @return Numeric vector of HRM ratios, one per row (`NA_real_` where
#'   undefined).
#'
#' @keywords internal
#' @noRd
hrm_ratio <- function(down, up, cols, averaging) {
  if (!is.character(averaging) || length(averaging) != 1L ||
      !averaging %in% c("ratio_of_means", "mean_of_ratios")) {
    stop(
      "`averaging` must be \"ratio_of_means\" or \"mean_of_ratios\".",
      call. = FALSE
    )
  }

  nr <- nrow(down)
  if (nr == 0L || length(cols) == 0L) {
    return(rep(NA_real_, nr))
  }

  d <- down[, cols, drop = FALSE]
  u <- up[, cols, drop = FALSE]
  ok <- is.finite(d) & is.finite(u)

  if (averaging == "ratio_of_means") {
    d[!ok] <- NA_real_
    u[!ok] <- NA_real_
    mean_d <- rowMeans(d, na.rm = TRUE)
    mean_u <- rowMeans(u, na.rm = TRUE)
    ratio <- mean_d / mean_u
    ratio[is.na(mean_u) | mean_u == 0 | !is.finite(ratio)] <- NA_real_
    return(ratio)
  }

  r <- matrix(NA_real_, nrow = nr, ncol = length(cols))
  usable <- ok & u != 0
  r[usable] <- d[usable] / u[usable]
  r[!is.finite(r) | r <= 0] <- NA_real_

  ratio <- rowMeans(r, na.rm = TRUE)
  ratio[!is.finite(ratio)] <- NA_real_
  ratio
}

#' Peak temperature rise and time to peak per pulse
#'
#' Finds the first maximum value and its time after pulse onset in each row of
#' `D`, ignoring `NA` values and returning `-Inf` at column 1 for all-`NA` rows.
#'
#' @param D Numeric matrix of temperature rises (rows = pulses).
#' @param pre_rows Integer number of pre-pulse samples.
#' @param dt Numeric sampling interval in seconds.
#'
#' @return List with numeric vectors `value` (peak rises) and `time` (times to
#'   peak in seconds).
#'
#' @keywords internal
#' @noRd
peak <- function(D, pre_rows, dt) {
  nr <- nrow(D)
  if (nr == 0L) {
    return(list(value = numeric(0L), time = numeric(0L)))
  }
  if (ncol(D) == 0L) {
    return(list(value = rep(-Inf, nr), time = rep(-pre_rows * dt, nr)))
  }

  Dm <- D
  Dm[is.na(Dm)] <- -Inf
  idx <- max.col(Dm, ties.method = "first")
  value <- Dm[cbind(seq_len(nr), idx)]
  time <- (idx - 1L - pre_rows) * dt
  list(value = value, time = time)
}

#' Sub-sample refined time to peak temperature rise per pulse
#'
#' Locates the first finite maximum among columns `pre_rows + 2 .. ncol(D)`
#' and refines its position by three-point parabolic interpolation using its
#' immediate neighbours, clamped to `[-0.5, 0.5]` samples, reproducing
#' `refine_peak_time_buf()`.
#'
#' @param D Numeric matrix of temperature rises (rows = pulses).
#' @param pre_rows Integer number of pre-pulse samples.
#' @param dt Numeric sampling interval in seconds.
#'
#' @return Numeric vector of refined peak times in seconds (`NA_real_` where no
#'   finite candidate exists).
#'
#' @keywords internal
#' @noRd
refined_peak_time <- function(D, pre_rows, dt) {
  nr <- nrow(D)
  n <- ncol(D)
  if (nr == 0L || n < pre_rows + 2L) {
    return(rep(NA_real_, nr))
  }

  start_col <- max(1L, as.integer(pre_rows) + 2L)
  cand <- D[, seq.int(start_col, n), drop = FALSE]
  has_finite <- rowSums(is.finite(cand)) > 0L

  cand[!is.finite(cand)] <- -Inf
  i <- start_col - 1L + max.col(cand, ties.method = "first")

  delta <- numeric(nr)
  interior <- has_finite & i > 1L & i < n
  if (any(interior)) {
    rows <- which(interior)
    ic <- i[rows]
    y_prev <- D[cbind(rows, ic - 1L)]
    y_peak <- D[cbind(rows, ic)]
    y_next <- D[cbind(rows, ic + 1L)]
    denom <- (y_prev - 2 * y_peak) + y_next
    fit <- is.finite(y_prev) & is.finite(y_next) &
      is.finite(denom) & denom < 0
    if (any(fit)) {
      d <- (y_prev[fit] - y_next[fit]) / (2 * denom[fit])
      delta[rows[fit]] <- pmin(0.5, pmax(-0.5, d))
    }
  }

  out <- rep(NA_real_, nr)
  out[has_finite] <- (i[has_finite] - 1L - pre_rows + delta[has_finite]) * dt
  out
}

#' Post-pulse Savitzky-Golay smoothing across pulse rows
#'
#' Applies a centred Savitzky-Golay linear filter to columns
#' `pre_rows + 1 .. ncol(D)` of every row in `D`, reproducing
#' `smooth_after_pulse()` and `stats::filter(x, rev(coefs), sides = 2)`.
#' Positions outside the filter support or affected by `NA` retain their
#' original values.
#'
#' @param D Numeric matrix of temperature rises (rows = pulses).
#' @param pre_rows Integer number of pre-pulse columns left untouched.
#' @param coefs Numeric vector of Savitzky-Golay filter coefficients.
#'
#' @return Numeric matrix of the same dimensions as `D`.
#'
#' @keywords internal
#' @noRd
smooth_rows <- function(D, pre_rows, coefs) {
  n <- ncol(D)
  nf <- length(coefs)
  pre_r <- as.integer(pre_rows)
  m <- n - pre_r

  if (nrow(D) == 0L || nf == 0L || pre_r < 0L || m < nf) {
    return(D)
  }

  f <- rev(coefs)
  nshift <- nf %/% 2L
  out_cols <- seq.int(nf - nshift, m - nshift)
  X <- D[, seq.int(pre_r + 1L, n), drop = FALSE]

  z <- matrix(0, nrow = nrow(D), ncol = length(out_cols))
  for (j in seq_len(nf)) {
    z <- z + f[j] * X[, out_cols + nshift - j + 1L, drop = FALSE]
  }

  orig <- X[, out_cols, drop = FALSE]
  na_z <- is.na(z)
  z[na_z] <- orig[na_z]

  out <- D
  out[, pre_r + out_cols] <- z
  out
}

#' Per-pulse heat pulse ratios and times to peak from trace groups
#'
#' Computes pre-pulse temperatures, HRM ratios and windows, unsmoothed MHR
#' ratios, peak times and refined peak times, and optional Savitzky-Golay
#' smoothed MHR ratios and peak times across all non-failed pulse groups.
#'
#' @param traces List returned by `pulse_traces()`.
#' @param baseline Character baseline method (`"mean_30s"`, `"mean_3s"` or
#'   `"slope_intercept"`).
#' @param hrm_averaging Character HRM averaging mode (`"ratio_of_means"` or
#'   `"mean_of_ratios"`).
#' @param hrm_timing Character HRM window timing origin (`"pulse_end"` or
#'   `"pulse_start"`).
#' @param hrm_start Numeric HRM window start in seconds.
#' @param hrm_end Numeric HRM window end in seconds.
#' @param tp_1 Numeric heat pulse duration in seconds.
#' @param sg `NULL` or list with `window_s` and `order` for Savitzky-Golay
#'   smoothing.
#'
#' @return Data frame with two rows per non-failed pulse (`"outer"` then
#'   `"inner"`), ordered by position in `traces$pulse_id`.
#'
#' @keywords internal
#' @noRd
trace_quantities <- function(traces, baseline, hrm_averaging, hrm_timing,
                             hrm_start, hrm_end, tp_1, sg = NULL) {
  if (!is.character(hrm_timing) || length(hrm_timing) != 1L ||
      !hrm_timing %in% c("pulse_end", "pulse_start")) {
    stop(
      "`hrm_timing` must be \"pulse_end\" or \"pulse_start\".",
      call. = FALSE
    )
  }

  if (length(traces$groups) == 0L) {
    return(data.frame(
      pulse = integer(0L),
      sensor_position = character(0L),
      prepulse_temp = numeric(0L),
      hrm_ratio = numeric(0L),
      hrm_window_start = numeric(0L),
      hrm_window_end = numeric(0L),
      mhr_ratio = numeric(0L),
      tm_down = numeric(0L),
      tm_up = numeric(0L),
      tm_down_fine = numeric(0L),
      tm_up_fine = numeric(0L),
      mhr_ratio_sg = numeric(0L),
      tm_down_sg = numeric(0L),
      tm_up_sg = numeric(0L),
      tm_down_fine_sg = numeric(0L),
      tm_up_fine_sg = numeric(0L),
      stringsAsFactors = FALSE
    ))
  }

  offset <- if (hrm_timing == "pulse_end") tp_1 else 0

  peak_mhr <- function(D_do, D_di, D_uo, D_ui, pre_rows, dt) {
    p_do <- peak(D_do, pre_rows, dt)
    p_di <- peak(D_di, pre_rows, dt)
    p_uo <- peak(D_uo, pre_rows, dt)
    p_ui <- peak(D_ui, pre_rows, dt)

    valid <- is.finite(p_do$value) & p_do$value > 0 &
      is.finite(p_di$value) & p_di$value > 0 &
      is.finite(p_uo$value) & p_uo$value > 0 &
      is.finite(p_ui$value) & p_ui$value > 0

    np <- nrow(D_do)
    mhr_o <- rep(NA_real_, np)
    mhr_i <- rep(NA_real_, np)
    mhr_o[valid] <- p_do$value[valid] / p_uo$value[valid]
    mhr_i[valid] <- p_di$value[valid] / p_ui$value[valid]

    list(
      mhr = c(mhr_o, mhr_i),
      tm_down = c(p_do$time, p_di$time),
      tm_up = c(p_uo$time, p_ui$time),
      tm_down_fine = c(
        refined_peak_time(D_do, pre_rows, dt),
        refined_peak_time(D_di, pre_rows, dt)
      ),
      tm_up_fine = c(
        refined_peak_time(D_uo, pre_rows, dt),
        refined_peak_time(D_ui, pre_rows, dt)
      )
    )
  }

  parts <- lapply(traces$groups, function(g) {
    pulses <- g$pulses
    np <- length(pulses)
    tr <- g$traces

    b_do <- row_baseline(tr$do, baseline, g$pre_rows, g$short_rows)
    b_di <- row_baseline(tr$di, baseline, g$pre_rows, g$short_rows)
    b_uo <- row_baseline(tr$uo, baseline, g$pre_rows, g$short_rows)
    b_ui <- row_baseline(tr$ui, baseline, g$pre_rows, g$short_rows)

    D_do <- row_rises(tr$do, b_do, g$pre_rows)
    D_di <- row_rises(tr$di, b_di, g$pre_rows)
    D_uo <- row_rises(tr$uo, b_uo, g$pre_rows)
    D_ui <- row_rises(tr$ui, b_ui, g$pre_rows)

    pre_outer <- rowMeans(cbind(b_do, b_uo), na.rm = TRUE)
    pre_inner <- rowMeans(cbind(b_di, b_ui), na.rm = TRUE)

    win <- hrm_window(g$n, g$pre_rows, g$dt, hrm_start, hrm_end, offset)
    hrm_outer <- hrm_ratio(D_do, D_uo, win$cols, hrm_averaging)
    hrm_inner <- hrm_ratio(D_di, D_ui, win$cols, hrm_averaging)

    raw_pk <- peak_mhr(D_do, D_di, D_uo, D_ui, g$pre_rows, g$dt)

    sg_pk <- if (is.null(sg)) {
      na_v <- rep(NA_real_, 2L * np)
      list(
        mhr = na_v,
        tm_down = na_v,
        tm_up = na_v,
        tm_down_fine = na_v,
        tm_up_fine = na_v
      )
    } else {
      coefs <- sg_coefficients(
        sg_window_points(sg$window_s, g$dt, sg$order),
        sg$order
      )
      peak_mhr(
        smooth_rows(D_do, g$pre_rows, coefs),
        smooth_rows(D_di, g$pre_rows, coefs),
        smooth_rows(D_uo, g$pre_rows, coefs),
        smooth_rows(D_ui, g$pre_rows, coefs),
        g$pre_rows,
        g$dt
      )
    }

    list(
      pulse = c(pulses, pulses),
      sensor_position = c(rep("outer", np), rep("inner", np)),
      prepulse_temp = c(pre_outer, pre_inner),
      hrm_ratio = c(hrm_outer, hrm_inner),
      hrm_window_start = rep(win$start, 2L * np),
      hrm_window_end = rep(win$end, 2L * np),
      mhr_ratio = raw_pk$mhr,
      tm_down = raw_pk$tm_down,
      tm_up = raw_pk$tm_up,
      tm_down_fine = raw_pk$tm_down_fine,
      tm_up_fine = raw_pk$tm_up_fine,
      mhr_ratio_sg = sg_pk$mhr,
      tm_down_sg = sg_pk$tm_down,
      tm_up_sg = sg_pk$tm_up,
      tm_down_fine_sg = sg_pk$tm_down_fine,
      tm_up_fine_sg = sg_pk$tm_up_fine
    )
  })

  cols <- names(parts[[1L]])
  combined <- lapply(cols, function(nm) {
    unlist(lapply(parts, `[[`, nm), use.names = FALSE)
  })
  names(combined) <- cols

  out <- as.data.frame(combined, stringsAsFactors = FALSE)
  ord <- order(out$pulse, out$sensor_position != "outer")
  out <- out[ord, , drop = FALSE]
  rownames(out) <- NULL
  out
}
