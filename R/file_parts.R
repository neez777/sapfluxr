# Split logger files: discovering and combining numbered file parts

#' Parse numbered part names from file paths
#'
#' Extracts the stem, part number and file extension from paths whose file
#' names follow a numbered part pattern such as `SFM1B70P_part1.bin` or
#' `tree-Part12.txt.gz`.
#'
#' @param paths Character vector of file paths.
#' @return A `data.frame` with columns `path`, `dir`, `stem`, `part` (integer),
#'   `ext`, and `key`. Non-matching paths have `NA` in `stem`, `part`, `ext`,
#'   and `key`.
#' @keywords internal
#' @noRd
parse_file_parts <- function(paths) {
  paths <- as.character(paths)
  n <- length(paths)
  if (n == 0L) {
    return(data.frame(
      path = character(0),
      dir = character(0),
      stem = character(0),
      part = integer(0),
      ext = character(0),
      key = character(0),
      stringsAsFactors = FALSE
    ))
  }

  dirs <- dirname(paths)
  base <- basename(paths)
  pattern <- "^(.+?)[_ .-]part[_ -]?([0-9]+)((?:\\.[A-Za-z0-9]+)*)$"
  m <- regexec(pattern, base, ignore.case = TRUE, perl = TRUE)
  caps <- regmatches(base, m)

  stem <- rep(NA_character_, n)
  part <- rep(NA_integer_, n)
  ext <- rep(NA_character_, n)
  key <- rep(NA_character_, n)

  for (i in seq_len(n)) {
    if (length(caps[[i]]) == 4L) {
      p_num <- suppressWarnings(as.integer(caps[[i]][3L]))
      if (!is.na(p_num)) {
        stem[i] <- caps[[i]][2L]
        part[i] <- p_num
        ext[i] <- caps[[i]][4L]
      }
    }
  }

  matched <- !is.na(part)
  if (any(matched)) {
    norm_dir <- normalizePath(dirs[matched], winslash = "/", mustWork = FALSE)
    key[matched] <- tolower(paste0(norm_dir, "|", stem[matched], "|", ext[matched]))
  }

  data.frame(
    path = paths,
    dir = dirs,
    stem = stem,
    part = part,
    ext = ext,
    key = key,
    stringsAsFactors = FALSE
  )
}

#' Format integer part numbers for messages
#'
#' Formats an integer vector as `"3"`, `"3 and 5"`, or `"2, 3 and 5"`.
#'
#' @param x Integer vector of part numbers.
#' @return Character scalar.
#' @keywords internal
#' @noRd
format_part_numbers <- function(x) {
  x <- as.character(x)
  n <- length(x)
  if (n == 0L) return("")
  if (n == 1L) return(x)
  if (n == 2L) return(paste(x[1L], "and", x[2L]))
  paste0(paste(x[-n], collapse = ", "), " and ", x[n])
}

#' Identify missing part numbers in a set of parsed file parts
#'
#' For each distinct file group in `info`, compares the observed part numbers
#' against `1:max(part)` and returns any missing numbers.
#'
#' @param info A `data.frame` returned by `parse_file_parts()`.
#' @return A named list of integer vectors of missing part numbers, named by
#'   `<stem><ext>` (e.g. `"SFM1B70P.bin"`), keeping only groups with gaps.
#' @keywords internal
#' @noRd
missing_part_numbers <- function(info) {
  out <- stats::setNames(list(), character(0))
  if (!is.data.frame(info) || nrow(info) == 0L) {
    return(out)
  }

  matched <- info[!is.na(info$key) & !is.na(info$part), , drop = FALSE]
  if (nrow(matched) == 0L) {
    return(out)
  }

  keys <- unique(matched$key)
  res <- list()
  labels <- character(0)

  for (k in keys) {
    rows <- matched[matched$key == k, , drop = FALSE]
    present <- rows$part
    expected <- seq_len(max(present))
    miss <- setdiff(expected, present)
    if (length(miss) > 0L) {
      res[[length(res) + 1L]] <- as.integer(miss)
      labels <- c(labels, paste0(rows$stem[1L], rows$ext[1L]))
    }
  }

  names(res) <- labels
  res
}

#' Find all parts of a split logger file
#'
#' Loggers sometimes save a long record across several numbered files such as
#' `SFM1B70P_part1.bin`, `SFM1B70P_part2.bin`, and so on. Given one part, this
#' function locates all matching parts in the same folder and returns their
#' paths ordered by part number. If `file` does not follow a recognised part
#' naming pattern, it is returned unchanged.
#'
#' @param file Single character string giving the path to an existing file.
#' @return Character vector of file paths in part-number order, or `file`
#'   unchanged when its name is not a numbered part. Warns if any part numbers
#'   between 1 and the highest part number are missing from the folder.
#' @seealso [read_heat_pulse()]
#' @examples
#' f1 <- file.path(tempdir(), "x_part1.txt")
#' f2 <- file.path(tempdir(), "x_part2.txt")
#' writeLines("a", f1)
#' writeLines("b", f2)
#' find_file_parts(f1)
#' unlink(c(f1, f2))
#' @export
find_file_parts <- function(file) {
  if (!is.character(file) || length(file) != 1L || is.na(file) || !nzchar(file)) {
    stop("`file` must be a single non-empty character string.", call. = FALSE)
  }
  if (!file.exists(file) || dir.exists(file)) {
    stop("File not found: ", file, call. = FALSE)
  }

  target <- parse_file_parts(file)
  if (is.na(target$key)) {
    return(file)
  }

  folder <- dirname(file)
  entries <- list.files(
    folder,
    all.files = startsWith(basename(file), "."),
    no.. = TRUE,
    full.names = FALSE
  )
  cand_paths <- file.path(folder, entries)
  cand_paths <- cand_paths[!dir.exists(cand_paths)]

  info <- parse_file_parts(cand_paths)
  sib <- info[!is.na(info$key) & info$key == target$key, , drop = FALSE]

  if (anyDuplicated(sib$part)) {
    dup_nums <- sort(unique(sib$part[duplicated(sib$part)]))
    dup_files <- basename(sib$path[sib$part %in% dup_nums])
    stop(
      "Duplicate part number(s) (",
      format_part_numbers(dup_nums),
      ") found in ",
      folder,
      ": ",
      paste(dup_files, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  sib <- sib[order(sib$part), , drop = FALSE]

  gaps <- missing_part_numbers(sib)
  if (length(gaps) > 0L) {
    for (nm in names(gaps)) {
      warning(
        sprintf(
          "Part(s) %s of '%s' not found in %s.",
          format_part_numbers(gaps[[nm]]),
          nm,
          folder
        ),
        call. = FALSE
      )
    }
  }

  file.path(folder, basename(sib$path))
}

#' Combine heat pulse data read from multiple files
#'
#' Joins a list of `heat_pulse_data` objects read from separate files into one
#' chronological record, removing overlapping pulses, renumbering pulse ids,
#' and re-running missing-pulse detection, gap detection, and validation.
#'
#' @param parts List of `heat_pulse_data` objects, each read by
#'   `read_heat_pulse()`.
#' @param files Character vector of file paths corresponding to `parts`.
#' @return A `heat_pulse_data` object (without a `sapfluxr_call` attribute).
#' @keywords internal
#' @noRd
combine_heat_pulse_files <- function(parts, files) {
  if (length(parts) == 0L || length(parts) != length(files)) {
    stop("`parts` and `files` must have the same non-zero length.", call. = FALSE)
  }

  set_posixct_tzone <- function(df, tz) {
    if (!is.data.frame(df) || is.null(tz)) return(df)
    for (col in names(df)) {
      if (inherits(df[[col]], "POSIXct")) {
        attr(df[[col]], "tzone") <- tz
      }
    }
    df
  }

  make_pulse_key <- function(part_idx, pulse_id) {
    n <- length(pulse_id)
    if (n == 0L) return(character(0))
    # Whole-number ids (as every reader gives) make an exact numeric key,
    # much faster than pasting millions of strings.
    if (is.numeric(pulse_id)) {
      ok <- !is.na(pulse_id)
      if (all(pulse_id[ok] == round(pulse_id[ok])) &&
          all(abs(pulse_id[ok]) < 2^31)) {
        return(as.numeric(part_idx) * 2^32 + as.numeric(pulse_id))
      }
    }
    out <- rep(NA_character_, n)
    ok <- !is.na(pulse_id)
    if (any(ok)) {
      id_chr <- if (is.numeric(pulse_id)) {
        format(pulse_id[ok], scientific = FALSE, trim = TRUE)
      } else {
        as.character(pulse_id[ok])
      }
      out[ok] <- paste(part_idx[ok], id_chr, sep = ":")
    }
    out
  }

  part_serial <- function(p) {
    dev_ser <- if (is.list(p$metadata) && is.list(p$metadata$device)) {
      p$metadata$device$serial
    } else {
      NULL
    }
    if (!is.null(dev_ser) && length(dev_ser) >= 1L) {
      s <- trimws(as.character(dev_ser[1L]))
      if (!is.na(s) && nzchar(s)) return(s)
    }
    d <- p$diagnostics
    if (is.data.frame(d) && "logger_serial" %in% names(d)) {
      s <- trimws(as.character(d$logger_serial))
      s <- s[!is.na(s) & nzchar(s)]
      if (length(s) > 0L) return(s[1L])
    }
    NA_character_
  }

  # All parts must share the same format.
  formats <- vapply(parts, function(p) {
    fmt <- if (is.list(p$metadata)) p$metadata$format else NULL
    if (is.null(fmt) || length(fmt) != 1L || is.na(fmt) || !nzchar(as.character(fmt))) {
      "unknown"
    } else {
      as.character(fmt)
    }
  }, character(1))
  uniq_formats <- unique(formats)
  if (length(uniq_formats) > 1L) {
    stop(
      "Cannot combine files of different formats (",
      paste(uniq_formats, collapse = ", "),
      "). Read them separately.",
      call. = FALSE
    )
  }

  # All parts with a known serial must come from the same logger.
  serials <- vapply(parts, part_serial, character(1))
  non_na_serials <- unique(serials[!is.na(serials)])
  if (length(non_na_serials) >= 2L) {
    stop(
      "The files come from different loggers (",
      paste(non_na_serials, collapse = ", "),
      "). Read them separately.",
      call. = FALSE
    )
  }

  # Preserve the time zone label from the first part's diagnostics.
  first_tz <- NULL
  if (is.data.frame(parts[[1L]]$diagnostics) &&
      "datetime" %in% names(parts[[1L]]$diagnostics) &&
      inherits(parts[[1L]]$diagnostics$datetime, "POSIXct")) {
    first_tz <- attr(parts[[1L]]$diagnostics$datetime, "tzone")
  }
  if (is.null(first_tz) || length(first_tz) == 0L || is.na(first_tz[1L])) {
    first_tz <- "UTC"
  } else {
    first_tz <- first_tz[1L]
  }

  n_parts <- length(parts)
  has_missing_col <- FALSE
  diag_list <- vector("list", n_parts)
  meas_list <- vector("list", n_parts)
  file_n_pulses <- integer(n_parts)
  file_first_num <- rep(NA_real_, n_parts)
  file_last_num <- rep(NA_real_, n_parts)

  # Drop placeholder rows from each part before combining.
  for (i in seq_len(n_parts)) {
    d <- parts[[i]]$diagnostics
    m <- parts[[i]]$measurements

    if (is.data.frame(d) && "is_missing_pulse" %in% names(d)) {
      has_missing_col <- TRUE
      is_ph <- d$is_missing_pulse %in% TRUE
      ph_pids <- unique(d$pulse_id[is_ph & !is.na(d$pulse_id)])
      real_pids <- unique(d$pulse_id[!is_ph & !is.na(d$pulse_id)])
      only_ph_pids <- setdiff(ph_pids, real_pids)
      d <- d[!is_ph, , drop = FALSE]
      d$is_missing_pulse <- NULL
      if (length(only_ph_pids) > 0L && is.data.frame(m) && nrow(m) > 0L &&
          "pulse_id" %in% names(m)) {
        m <- m[!(m$pulse_id %in% only_ph_pids), , drop = FALSE]
      }
    }

    file_n_pulses[i] <- nrow(d)
    if (nrow(d) > 0L && "datetime" %in% names(d)) {
      dt_ok <- d$datetime[!is.na(d$datetime)]
      if (length(dt_ok) > 0L) {
        dt_num <- as.numeric(dt_ok)
        file_first_num[i] <- min(dt_num)
        file_last_num[i] <- max(dt_num)
      }
    }

    d$source_file <- rep(basename(files[i]), nrow(d))
    d$.part_idx <- rep(as.integer(i), nrow(d))
    d$.orig_pulse_id <- d$pulse_id
    diag_list[[i]] <- d

    m$.part_idx <- rep(as.integer(i), nrow(m))
    m$.orig_pulse_id <- m$pulse_id
    meas_list[[i]] <- m
  }

  diag_all <- dplyr::bind_rows(diag_list)
  meas_all <- dplyr::bind_rows(meas_list)

  # Order pulses chronologically and drop overlaps with earlier files.
  if (nrow(diag_all) > 0L) {
    ord <- order(diag_all$datetime, diag_all$.part_idx)
    diag_all <- diag_all[ord, , drop = FALSE]
    if (!inherits(diag_all, "tbl_df")) rownames(diag_all) <- NULL

    dup <- !is.na(diag_all$datetime) & duplicated(diag_all$datetime)
    n_dropped <- sum(dup)
    if (n_dropped > 0L) {
      diag_all <- diag_all[!dup, , drop = FALSE]
      if (!inherits(diag_all, "tbl_df")) rownames(diag_all) <- NULL
      message(sprintf("Dropped %d pulse(s) found in more than one file.", n_dropped))
    }

    diag_all$pulse_id <- seq_len(nrow(diag_all))
  } else {
    diag_all$pulse_id <- integer(0)
  }

  pulse_map <- data.frame(
    .part_idx = diag_all$.part_idx,
    .orig_pulse_id = diag_all$.orig_pulse_id,
    pulse_id = diag_all$pulse_id,
    stringsAsFactors = FALSE
  )

  diag_key <- make_pulse_key(diag_all$.part_idx, diag_all$.orig_pulse_id)
  if (nrow(meas_all) > 0L) {
    meas_key <- make_pulse_key(meas_all$.part_idx, meas_all$.orig_pulse_id)
    hit <- match(meas_key, diag_key, incomparables = NA_character_)
    keep_m <- !is.na(hit)
    meas_all <- meas_all[keep_m, , drop = FALSE]
    meas_all$pulse_id <- diag_all$pulse_id[hit[keep_m]]
    if (nrow(meas_all) > 0L) {
      meas_all <- meas_all[order(meas_all$pulse_id, meas_all$datetime), , drop = FALSE]
    }
    if (!inherits(meas_all, "tbl_df")) rownames(meas_all) <- NULL
  }

  diag_all$.part_idx <- NULL
  diag_all$.orig_pulse_id <- NULL
  meas_all$.part_idx <- NULL
  meas_all$.orig_pulse_id <- NULL

  # Re-detect missing pulses when any part carried is_missing_pulse.
  missing_pulse_info <- NULL
  if (has_missing_col) {
    missing_pulse_info <- detect_missing_pulses(diag_all)
    if (missing_pulse_info$total_missing > 0) {
      original_diagnostics <- diag_all
      diag_all <- insert_missing_pulse_rows(diag_all, missing_pulse_info)
      meas_all <- apply_pulse_ids_to_measurements(
        meas_all,
        original_diagnostics,
        diag_all
      )
      real_diag <- diag_all[!diag_all$is_missing_pulse, , drop = FALSE]
      pulse_map$pulse_id <- real_diag$pulse_id[match(
        as.numeric(original_diagnostics$datetime),
        as.numeric(real_diag$datetime)
      )]
    } else {
      diag_all$is_missing_pulse <- FALSE
    }
  }

  diag_all <- set_posixct_tzone(diag_all, first_tz)
  meas_all <- set_posixct_tzone(meas_all, first_tz)

  # Combine device metadata and per-block headers when present.
  devices <- lapply(parts, function(p) {
    if (is.list(p$metadata)) p$metadata$device else NULL
  })
  dev_present <- vapply(devices, is.list, logical(1))
  device <- NULL
  if (any(dev_present)) {
    device <- devices[[which(dev_present)[1L]]]

    block_list <- list()
    for (i in seq_len(n_parts)) {
      dev_i <- devices[[i]]
      if (is.list(dev_i) && is.data.frame(dev_i$blocks)) {
        blk <- dev_i$blocks
        blk$source_file <- rep(basename(files[i]), nrow(blk))
        blk$.part_idx <- rep(as.integer(i), nrow(blk))
        block_list[[length(block_list) + 1L]] <- blk
      }
    }

    if (length(block_list) > 0L) {
      blocks_all <- dplyr::bind_rows(block_list)
      pm_key <- make_pulse_key(pulse_map$.part_idx, pulse_map$.orig_pulse_id)
      blk_key <- make_pulse_key(blocks_all$.part_idx, blocks_all$block)
      hit <- match(blk_key, pm_key, incomparables = NA_character_)
      keep_b <- !is.na(hit)
      blocks_all <- blocks_all[keep_b, , drop = FALSE]
      blocks_all$block <- pulse_map$pulse_id[hit[keep_b]]
      blocks_all$.part_idx <- NULL
      if (nrow(blocks_all) > 0L) {
        blocks_all <- blocks_all[order(blocks_all$block), , drop = FALSE]
      }
      if (!inherits(blocks_all, "tbl_df")) rownames(blocks_all) <- NULL
      device$blocks <- blocks_all

      if ("sample_rate_hz" %in% names(blocks_all)) {
        rates <- blocks_all$sample_rate_hz
        rates <- rates[is.finite(rates)]
        if (length(rates) > 0L) {
          device$sample_rate_hz <- stats::median(rates)
        }
      }
    }

    skipped_vals <- unlist(lapply(devices, function(d) {
      if (is.list(d) && !is.null(d$skipped_blocks)) as.integer(d$skipped_blocks) else NULL
    }))
    if (length(skipped_vals) > 0L) {
      device$skipped_blocks <- as.integer(sum(skipped_vals, na.rm = TRUE))
    }

    dur_vals <- unlist(lapply(devices, function(d) {
      if (is.list(d) && !is.null(d$heat_pulse_duration)) {
        as.numeric(d$heat_pulse_duration)
      } else {
        NULL
      }
    }))
    dur_vals <- dur_vals[is.finite(dur_vals)]
    if (length(dur_vals) > 0L) {
      dur_range <- range(dur_vals)
      if (dur_range[2L] - dur_range[1L] > 1e-6) {
        med_dur <- stats::median(dur_vals)
        warning(
          sprintf(
            "Heat pulse duration differs across files (%g to %g s); using the median (%g s).",
            dur_range[1L], dur_range[2L], med_dur
          ),
          call. = FALSE
        )
        device$heat_pulse_duration <- med_dur
      } else {
        device$heat_pulse_duration <- dur_vals[1L]
      }
    }
  }

  # Assemble combined metadata.
  meta <- if (is.list(parts[[1L]]$metadata)) parts[[1L]]$metadata else list()
  sizes <- vapply(seq_len(n_parts), function(i) {
    sz <- if (is.list(parts[[i]]$metadata)) parts[[i]]$metadata$file_size else NULL
    if (!is.null(sz) && length(sz) == 1L && is.finite(sz)) {
      as.numeric(sz)
    } else if (file.exists(files[i])) {
      as.numeric(file.info(files[i])$size)
    } else {
      NA_real_
    }
  }, numeric(1))
  sizes_mb <- vapply(seq_len(n_parts), function(i) {
    mb <- if (is.list(parts[[i]]$metadata)) parts[[i]]$metadata$file_size_mb else NULL
    if (!is.null(mb) && length(mb) == 1L && is.finite(mb)) {
      as.numeric(mb)
    } else if (!is.na(sizes[i])) {
      sizes[i] / 1e6
    } else {
      NA_real_
    }
  }, numeric(1))

  n_missing <- if ("is_missing_pulse" %in% names(diag_all)) {
    sum(diag_all$is_missing_pulse %in% TRUE)
  } else {
    0L
  }

  meta$file_path <- files
  meta$file_name <- basename(files)
  meta$file_size <- if (all(is.na(sizes))) NA_real_ else sum(sizes, na.rm = TRUE)
  meta$file_size_mb <- if (all(is.na(sizes_mb))) NA_real_ else sum(sizes_mb, na.rm = TRUE)
  meta$n_pulses <- nrow(diag_all)
  meta$n_missing_pulses <- n_missing
  meta$n_pulses_original <- nrow(diag_all) - n_missing
  meta$n_measurements <- nrow(meas_all)
  if (!is.null(device)) {
    meta$device <- device
  }
  meta$files <- data.frame(
    file = basename(files),
    n_pulses = file_n_pulses,
    first = as.POSIXct(file_first_num, origin = "1970-01-01", tz = first_tz),
    last = as.POSIXct(file_last_num, origin = "1970-01-01", tz = first_tz),
    stringsAsFactors = FALSE
  )

  result <- list(
    diagnostics = diag_all,
    measurements = meas_all,
    metadata = meta
  )
  if (has_missing_col) {
    result$missing_pulse_info <- missing_pulse_info
  }
  class(result) <- c("heat_pulse_data", "list")

  if (is.data.frame(result$measurements) && nrow(result$measurements) > 1L &&
      "datetime" %in% names(result$measurements)) {
    result$gap_detection <- tryCatch({
      g <- detect_and_fill_missing_pulse_timestamps(
        result$measurements,
        expected_interval_hours = NULL,
        max_gap_to_fill_hours = 24,
        verbose = FALSE
      )
      list(gap_report = g$gap_report, summary = g$summary)
    }, error = function(e) NULL)
  } else {
    result$gap_detection <- NULL
  }

  result$validation <- tryCatch(
    validate_heat_pulse_data(result),
    error = function(e) NULL
  )

  result
}
