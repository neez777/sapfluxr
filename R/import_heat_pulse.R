# Heat pulse data import: format detection and the raw-temperature readers

# Import required packages
#' @importFrom dplyr bind_rows filter select mutate group_by summarise slice ungroup
#' @importFrom tools file_path_sans_ext
#' @importFrom progressr progressor
NULL

#' Detect if running in Shiny environment
#' @return Logical indicating if in Shiny
#' @keywords internal
#' @noRd
is_shiny <- function() {
  !is.null(shiny::getDefaultReactiveDomain())
}

#' Display message in console or Shiny UI
#' @param msg Character string message to display
#' @param type Type of notification for Shiny ("default", "message", "warning", "error")
#' @param duration Duration in seconds for Shiny notification (NULL for auto)
#' @keywords internal
#' @noRd
show_message <- function(msg, type = "message", duration = NULL) {
  if (is_shiny()) {
    # In Shiny, use showNotification
    if (requireNamespace("shiny", quietly = TRUE)) {
      # Remove emoji from Shiny notifications for cleaner display
      # Use iconv instead of regex to avoid Windows Unicode issues
      clean_msg <- iconv(msg, to = "ASCII//TRANSLIT", sub = "")
      clean_msg <- trimws(clean_msg)

      shiny::showNotification(
        clean_msg,
        type = type,
        duration = duration
      )
    }
  } else {
    # In the console, use a message so it can be suppressed
    message(msg, appendLF = FALSE)
  }
}

#' Read Heat Pulse Data from ICT SFM1x Sensors
#'
#' Imports and parses raw heat pulse temperature data from ICT SFM1x sensors using character-based chunking.
#' Handles malformed JSON where entire datasets are on single lines.
#'
#' Progress reporting works in both command-line and Shiny applications. In console,
#' progress messages are displayed via \code{cat()}. In Shiny applications, status
#' messages automatically appear as \code{shiny::showNotification()} popups. Progress
#' bars work through the \code{progressr} package and must be wrapped in
#' \code{progressr::with_progress({})}.
#'
#' @param file_path Character string specifying the path to the data file
#' @param format Character string specifying format. Auto-detected if NULL. Currently ict_current, ict_legacy, csv, sft_csv (Sap Flow Tool export) & sfm_bin (SFM binary .bin file).
#' @param validate_data Logical indicating whether to validate imported data (default: TRUE)
#' @param trim_incomplete_days Logical indicating whether to remove first/last days if incomplete (default: FALSE)
#' @param chunk_size Integer specifying characters per chunk (default: auto-sized)
#' @param show_progress Logical indicating whether to show progress (default: TRUE)
#' @param timezone IANA timezone string (e.g., \code{"Australia/Perth"}) to apply to
#'   imported datetime values. Many loggers record local time but write files with a
#'   UTC-format timestamp (Z suffix). Supply the site timezone here and the datetime
#'   column will be re-labelled with \code{lubridate::force_tz()}, preserving the
#'   clock values while correcting the timezone attribute. Leave \code{NULL} (default)
#'   to keep the UTC label applied by the parser.
#' @param ... Additional arguments passed to specific import functions
#'
#' @return A list containing:
#'   \item{diagnostics}{Data frame with sensor diagnostics}
#'   \item{measurements}{Data frame with temperature measurements and timestamps}
#'   \item{metadata}{List containing file information and processing parameters}
#'
#' @examples
#' \dontrun{
#' # Basic usage in R console (with progress bar)
#' progressr::with_progress({
#'   heat_pulse_data <- read_heat_pulse_data("data/tree1_data.txt")
#' })
#'
#' # Usage in Shiny application - notifications appear automatically
#' server <- function(input, output, session) {
#'   observeEvent(input$import_button, {
#'     # Status messages will show as Shiny notifications
#'     # Progress bar updates automatically
#'     progressr::with_progress({
#'       heat_pulse_data <- read_heat_pulse_data(input$file$datapath)
#'     })
#'   })
#' }
#'
#' # Without progress reporting
#' heat_pulse_data <- read_heat_pulse_data("data/tree1_data.txt", show_progress = FALSE)
#'
#' # Specify format explicitly
#' heat_pulse_data <- read_heat_pulse_data("data/tree1_data.txt", format = "ict_current")
#'
#' # Trim incomplete first/last days (recommended for daily aggregations)
#' heat_pulse_data <- read_heat_pulse_data(
#'   "data/tree1_data.txt",
#'   trim_incomplete_days = TRUE
#' )
#' }
#'
#' @seealso [sapflow()], [calc_velocity()]
#' @keywords internal
#' @noRd
read_heat_pulse_data <- function(file_path,
                                 format = NULL,
                                 validate_data = TRUE,
                                 trim_incomplete_days = FALSE,
                                 chunk_size = NULL,
                                 show_progress = NULL,
                                 timezone = NULL,
                                 ...) {

  # Check file exists
  if (!file.exists(file_path)) {
    stop("File not found: ", file_path)
  }

  # Compressed files (gzip, bzip2, xz) are read from a decompressed copy.
  original_path <- file_path
  file_path <- decompressed_copy(file_path)
  if (!identical(file_path, original_path)) on.exit(unlink(file_path), add = TRUE)

  # Get file info
  file_info <- file.info(file_path)
  file_size_mb <- file_info$size / 1e6

  # Set defaults
  if (is.null(show_progress)) {
    show_progress <- TRUE  # Always show progress by default
  }

  if (is.null(chunk_size)) {
    # Character chunk size (only used for files > 100MB)
    # For files < 100MB, entire file is read at once for maximum speed
    chunk_size <- if (file_size_mb < 10) {
      100000  # 100KB chunks (if needed)
    } else if (file_size_mb < 100) {
      500000  # 500KB chunks (if needed)
    } else if (file_size_mb < 500) {
      5000000 # 5MB chunks for large files (100-500MB)
    } else {
      10000000 # 10MB chunks for very large files (>500MB)
    }
  }

  if (show_progress) {
    show_message(sprintf("|>.....| Reading heat pulse data: %s (%.1f MB)\n",
                        basename(original_path), file_size_mb))
  }

  # Auto-detect format using first 3000 characters
  if (is.null(format)) {
    format <- detect_format(file_path)
    if (show_progress) {
      show_message(sprintf("|=.....| Auto-detected format: %s\n", format))
    }
  }

  # Import based on format
  result <- switch(format,
                   "ict_current" = read_ict_current(file_path, chunk_size, show_progress, ...),
                   "ict_legacy" = read_ict_legacy(file_path, chunk_size, show_progress, ...),
                   "csv" = read_csv_format(file_path, show_progress, ...),
                   "sft_csv" = read_sft_csv_format(file_path, show_progress, ...),
                   "sfm_bin" = read_sfm_bin_format(file_path, show_progress, ...),
                   stop("Unsupported format: ", format)
  )
  device <- result$device
  result$device <- NULL

  # Add metadata
  result$metadata <- list(
    file_path = original_path,
    file_name = basename(original_path),
    format = format,
    import_time = Sys.time(),
    file_size = file_info$size,
    file_size_mb = file_size_mb,
    n_pulses = nrow(result$diagnostics),
    n_pulses_original = if (!is.null(result$missing_pulse_info)) {
      nrow(result$diagnostics) - result$missing_pulse_info$total_missing
    } else {
      nrow(result$diagnostics)
    },
    n_missing_pulses = if (!is.null(result$missing_pulse_info)) {
      result$missing_pulse_info$total_missing
    } else {
      0
    },
    n_measurements = nrow(result$measurements),
    chunk_size = chunk_size,
    r_version = R.version.string,
    package_version = tryCatch(utils::packageVersion("sapFluxR"),
                               error = function(e) "dev")
  )
  if (!is.null(device)) result$metadata$device <- device

  class(result) <- c("heat_pulse_data", "list")

  # Detect and fill missing pulses BEFORE validation
  # This ensures completeness calculations are accurate
  if (nrow(result$measurements) > 1 && "datetime" %in% names(result$measurements)) {
    if (show_progress) {
      show_message("|====>.| Detecting missing pulses...\n")
    }

    tryCatch({
      gap_detection_result <- detect_and_fill_missing_pulse_timestamps(
        measurements = result$measurements,
        expected_interval_hours = NULL,  # Auto-detect
        max_gap_to_fill_hours = 24,
        verbose = show_progress
      )

      # Update measurements with filled gaps
      result$measurements <- gap_detection_result$measurements_complete

      # Store gap detection results
      result$gap_detection <- list(
        gap_report = gap_detection_result$gap_report,
        summary = gap_detection_result$summary
      )

      # Report gap findings
      if (show_progress && !is.null(gap_detection_result$gap_report) && nrow(gap_detection_result$gap_report) > 0) {
        n_gaps <- nrow(gap_detection_result$gap_report)
        n_filled <- gap_detection_result$summary$n_filled
        show_message(sprintf("[WARN] Found %d gap(s), filled %d missing pulse(s) with interpolated timestamps\n",
                            n_gaps, n_filled))
      }

    }, error = function(e) {
      if (show_progress) {
        show_message(sprintf("[WARN] Gap detection failed: %s\n", e$message))
        message("    ERROR details: ", e$message)
        message("    ERROR call: ", paste(deparse(e$call), collapse = " "))
      }
      # Store empty gap detection on error
      result$gap_detection <- NULL
    })
  }

  # Trim incomplete days if requested (AFTER gap detection, BEFORE validation)
  if (trim_incomplete_days && nrow(result$measurements) > 0 && "datetime" %in% names(result$measurements)) {
    if (show_progress) {
      show_message("|=====.|  Trimming incomplete days...\n")
    }

    trimmed <- trim_incomplete_days(
      measurements = result$measurements,
      diagnostics = result$diagnostics,
      verbose = show_progress
    )

    # Update result with trimmed data
    result$measurements <- trimmed$measurements
    result$diagnostics <- trimmed$diagnostics

    # Update metadata to reflect trimming
    result$metadata$incomplete_days_trimmed <- TRUE
    result$metadata$n_pulses <- nrow(result$diagnostics)
    result$metadata$n_measurements <- nrow(result$measurements)
  }

  # Validate if requested (now runs AFTER gap detection and trimming)
  if (validate_data) {
    if (show_progress) {
      show_message("|=====>| Validating data structure and ranges...\n")
    }
    validation_result <- validate_heat_pulse_data(result)
    if (!validation_result$valid) {
      warning("Data validation issues found: ",
              paste(validation_result$issues, collapse = "; "))
    }
    result$validation <- validation_result
  }

  # Re-label datetime timezone if requested.
  # Use force_tz() — changes the tz attribute without shifting clock values.
  # This is the correct fix when the logger records local time but the file
  # carries a UTC-format timestamp (Z suffix).
  if (!is.null(timezone) && nzchar(timezone)) {
    if ("datetime" %in% names(result$measurements) &&
        inherits(result$measurements$datetime, "POSIXct")) {
      result$measurements$datetime <-
        lubridate::force_tz(result$measurements$datetime, timezone)
    }
    if ("datetime" %in% names(result$diagnostics) &&
        inherits(result$diagnostics$datetime, "POSIXct")) {
      result$diagnostics$datetime <-
        lubridate::force_tz(result$diagnostics$datetime, timezone)
    }
    result$metadata$timezone <- timezone
  }

  if (show_progress) {
    summary_msg <- sprintf("|======| Import complete: %s pulses, %s measurements",
                          format(nrow(result$diagnostics), big.mark = ","),
                          format(nrow(result$measurements), big.mark = ","))

    if (nrow(result$measurements) > 0 && "datetime" %in% names(result$measurements)) {
      valid_times <- !is.na(result$measurements$datetime)
      if (any(valid_times)) {
        time_range <- range(result$measurements$datetime[valid_times])
        duration_days <- as.numeric(difftime(time_range[2], time_range[1], units = "days"))
        summary_msg <- sprintf("%s (%.1f days)\n", summary_msg, duration_days)
      } else {
        summary_msg <- paste0(summary_msg, "\n")
      }
    } else {
      summary_msg <- paste0(summary_msg, "\n")
    }

    show_message(summary_msg, type = "message")
  }

  return(result)
}

#' Decompressed copy of a compressed file
#'
#' Logger files are often stored compressed. The ICT parsers read bytes
#' directly, so a gzip, bzip2 or xz file is decompressed to a temporary file
#' first.
#'
#' @param path Path to the file.
#' @return `path` when the file is not compressed, otherwise the path of a
#'   temporary decompressed copy (the caller deletes it).
#' @keywords internal
#' @noRd
decompressed_copy <- function(path) {
  magic <- readBin(path, "raw", n = 6L)
  starts <- function(bytes) {
    length(magic) >= length(bytes) && all(magic[seq_along(bytes)] == bytes)
  }
  compressed <- starts(as.raw(c(0x1f, 0x8b))) ||
    starts(charToRaw("BZh")) ||
    starts(as.raw(c(0xfd, 0x37, 0x7a, 0x58, 0x5a, 0x00)))
  if (!compressed) return(path)

  out <- tempfile(fileext = ".txt")
  input <- gzfile(path, "rb")
  on.exit(close(input), add = TRUE)
  output <- file(out, "wb")
  on.exit(close(output), add = TRUE)
  repeat {
    chunk <- readBin(input, "raw", n = 1e7)
    if (length(chunk) == 0L) break
    writeBin(chunk, output)
  }
  out
}

#' Format detection using first 3000 characters
#'
#' @param file_path Path to data file
#' @return Character string indicating format
#' @keywords internal
#' @noRd
detect_format <- function(file_path) {

  # Read first 3000 characters
  #con <- file(file_path, "r")
  con <- file(file_path, "rb")
  on.exit(close(con))

  #sample_text <- readChar(con, nchars = 3000)

  # Read as raw bytes first
  raw_bytes <- readBin(con, "raw", n = 3000)

  # SFM binary raw-temperature files (Sap Flow Tool .bin) contain NUL bytes,
  # so they are recognised by their start token before any text handling.
  if (is_sfm_bin(raw_bytes)) {
    return("sfm_bin")
  }

  # Convert to character
  sample_text <- rawToChar(raw_bytes)

  # Logger-summary exports (processed pulses, no raw temperature traces) are
  # not heat_pulse_data. Checked on bytes, before any text handling, because
  # these files use a single-byte degree symbol.
  if (grepl("#SFM_R", sample_text, fixed = TRUE, useBytes = TRUE)) {
    stop("'", basename(file_path), "' is a logger-summary export (processed ",
         "pulses with no raw temperature traces). Use read_vh_summary() instead.",
         call. = FALSE)
  }

  # Check if file is empty or contains only whitespace
  if (nchar(sample_text) == 0 || nchar(trimws(sample_text)) == 0) {
    stop("File appears to be empty")
  }

  # Check for Sap Flow Tool CSV export format
  # Identified by "Exported from Sap Flow Tool" header or column names containing
  # OuterDownstream/OuterUpstream/InnerDownstream/InnerUpstream
  first_lines <- strsplit(sample_text, "\n")[[1]][1:5]
  if (length(first_lines) > 2) {
    if (grepl("Exported from Sap Flow Tool", first_lines[1], ignore.case = TRUE) ||
        (grepl("OuterDownstream", first_lines[3], ignore.case = TRUE) &&
         grepl("InnerUpstream", first_lines[3], ignore.case = TRUE))) {
      return("sft_csv")
    }
  }

  # Check for CSV format (tab or comma delimited with headers)
  if (length(first_lines) > 1) {
    header <- first_lines[1]
    if (grepl("Date.*Time.*Pulse_ID.*DO.*DI.*UO.*UI", header, ignore.case = TRUE) ||
        grepl("datetime.*pulse.*do.*di.*uo.*ui", header, ignore.case = TRUE) ||
        (grepl("\t", header) && grepl("(do|di|uo|ui)", header, ignore.case = TRUE))) {
      return("csv")
    }
  }

  # Check for ICT Legacy format (nested JSON with "Rdg" and "T" arrays)
  if (grepl('"Rdg".*\\[.*"k".*"v"', sample_text)) {
    return("ict_legacy")
  }

  # Check for ICT Current format (simpler JSON with direct fields)
  if (grepl('"date".*"bv".*"bc".*"bt"', sample_text) ||
      grepl('"date".*:\\s*"\\d{4}-\\d{2}-\\d{2}', sample_text)) {
    return("ict_current")
  }

  # Default to current if has JSON-like structure
  if (grepl('\\{.*"date"', sample_text)) {
    return("ict_current")
  }

  stop("Unable to detect format for file: ", basename(file_path))
}

#' Read ICT Current format
#'
#' The whole file is read as bytes and parsed in R by
#' `parse_ict_current_bytes()`. Missing pulses are then given placeholder
#' diagnostics rows so that pulse ids run without breaks.
#'
#' @param file_path Path to data file
#' @param chunk_size Not used; kept for the shared reader signature.
#' @param show_progress Show progress updates
#' @param ... Additional arguments
#' @keywords internal
#' @noRd
read_ict_current <- function(file_path, chunk_size, show_progress, ...) {

  if (show_progress) {
    show_message("|=>....| Reading file...\n")
  }
  bytes <- readBin(file_path, "raw", n = file.info(file_path)$size)

  if (show_progress) {
    show_message("|===>..| Parsing data...\n")
  }
  result <- parse_ict_current_bytes(bytes, show_progress)
  rm(bytes)

  diagnostics <- result$diagnostics
  measurements <- result$measurements

  # Missing pulses get placeholder diagnostics rows, so pulse_id is the same
  # sequence in diagnostics and measurements.
  missing_info <- detect_missing_pulses(diagnostics)

  if (missing_info$total_missing > 0) {
    if (show_progress) {
      show_message(sprintf(
        "Found %d missing pulses in %d gaps. Inserting placeholders...\n",
        missing_info$total_missing, missing_info$n_gaps
      ))
    }
    original_diagnostics <- diagnostics
    diagnostics <- insert_missing_pulse_rows(diagnostics, missing_info)
    measurements <- apply_pulse_ids_to_measurements(measurements, original_diagnostics, diagnostics)
  } else {
    diagnostics$is_missing_pulse <- FALSE
  }

  list(
    diagnostics = diagnostics,
    measurements = measurements,
    missing_pulse_info = missing_info
  )
}

#' Parse ICT current-format bytes into diagnostics and measurements
#'
#' Pure base-R parser for ICT SFM1x current-format files held in memory as a
#' raw vector. Replaces the C++ record parser while keeping the same output
#' structure and pulse-length behaviour.
#'
#' @param bytes Raw vector containing the full ICT file contents (as returned
#'   by \code{readBin()}).
#' @param show_progress Logical indicating whether to emit progress messages
#'   via \code{show_message()} (default: \code{FALSE}).
#'
#' @return A named list of two plain data frames:
#'   \describe{
#'     \item{diagnostics}{One row per pulse with columns \code{pulse_id}
#'       (integer), \code{datetime} (POSIXct UTC), \code{batt_volt},
#'       \code{batt_current}, \code{batt_temp}, \code{external_volt}, and
#'       \code{external_current} (double).}
#'     \item{measurements}{One row per temperature sample with columns
#'       \code{pulse_id} (integer), \code{datetime} (POSIXct UTC), \code{do},
#'       \code{di}, \code{uo}, and \code{ui} (double).}
#'   }
#'
#' @keywords internal
#' @noRd
parse_ict_current_bytes <- function(bytes, show_progress = FALSE) {
  starts <- grepRaw('{"date":"', bytes, fixed = TRUE, all = TRUE)
  n_pulses <- length(starts)

  if (n_pulses == 0L) {
    return(list(
      diagnostics = create_empty_diagnostics(),
      measurements = create_empty_measurements()
    ))
  }

  if (show_progress) {
    show_message(sprintf(
      "Found %s pulses, parsing timestamps...\n",
      format(n_pulses, big.mark = ",")
    ))
  }

  n_bytes <- length(bytes)

  # Dates sit directly after the 9-byte '{"date":"' prefix; cap the slice at
  # 40 bytes so we never decode full records just to read timestamps.
  date_slices <- vapply(starts, function(s) {
    from <- s + 9L
    if (from > n_bytes) return("")
    rawToChar(bytes[from:min(from + 39L, n_bytes)])
  }, character(1))
  date_strs <- sub('"[\\s\\S]*', "", date_slices, perl = TRUE)
  pulse_times <- as.POSIXct(date_strs, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")

  # A pulse header ends at the first '{' of its temperature objects. Headers
  # are short, so look in a window after each start instead of every byte.
  next_starts <- c(starts[-1L], n_bytes + 1L)
  window <- 256L
  pos <- outer(seq_len(window), starts, "+")
  pos[pos > n_bytes] <- n_bytes
  hit <- which(bytes[pos] == as.raw(0x7b))
  col <- (hit - 1L) %/% window + 1L
  first <- !duplicated(col)
  next_brace <- rep(NA_integer_, n_pulses)
  next_brace[col[first]] <- starts[col[first]] + (hit[first] - 1L) %% window + 1L
  if (anyNA(next_brace)) {
    # A header longer than the window: search the whole file. The sentinel
    # n_bytes + 1L keeps findInterval() + 1L in bounds.
    braces <- c(which(bytes == as.raw(0x7b)), n_bytes + 1L)
    next_brace <- braces[findInterval(starts, braces) + 1L]
  }
  header_ends <- pmin(next_brace, next_starts)

  headers <- vapply(seq_len(n_pulses), function(i) {
    rawToChar(bytes[starts[i]:(header_ends[i] - 1L)])
  }, character(1))

  diagnostics <- data.frame(
    pulse_id = seq_len(n_pulses),
    datetime = pulse_times,
    batt_volt = header_value(headers, "bv"),
    batt_current = header_value(headers, "bc"),
    batt_temp = header_value(headers, "bt"),
    external_volt = header_value(headers, "ev"),
    external_current = header_value(headers, "ec"),
    stringsAsFactors = FALSE
  )

  # Every byte that is not part of a number becomes a space, through a
  # 256-entry lookup table. One pass over the whole file is faster than
  # chunks, at the cost of a transient integer copy (4 bytes per byte).
  numeric_byte <- as.integer(charToRaw("0123456789.-"))
  lookup <- rep(as.raw(32L), 256L)
  lookup[numeric_byte + 1L] <- as.raw(numeric_byte)
  bytes <- lookup[as.integer(bytes) + 1L]

  # Blank the headers so dates and diagnostics are not read as temperatures,
  # then mark each record's start with "Inf".
  bytes[sequence(header_ends - starts, from = starts)] <- as.raw(32L)
  inf_bytes <- charToRaw("Inf")
  bytes[starts] <- inf_bytes[1L]
  bytes[starts + 1L] <- inf_bytes[2L]
  bytes[starts + 2L] <- inf_bytes[3L]

  con <- rawConnection(bytes)
  on.exit(close(con), add = TRUE)
  nums <- tryCatch(
    scan(con, what = double(), quiet = TRUE),
    error = function(e) {
      stop(
        "Could not read the temperatures in this ICT file: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  b <- which(is.infinite(nums))
  if (length(b) != n_pulses) {
    stop(
      "Could not read the temperatures in this ICT file: unexpected record marker count",
      call. = FALSE
    )
  }
  cnt <- diff(c(b, length(nums) + 1L)) - 1L

  # Inspect up to the first 20 pulses because the first pulse can be truncated.
  n_meas <- max(cnt[seq_len(min(20L, n_pulses))]) %/% 4L
  if (n_meas < 1L) {
    stop(
      "Invalid data structure: insufficient temperature measurements",
      call. = FALSE
    )
  }

  n_vals_per_pulse <- 4L * n_meas
  take <- pmin(cnt, n_vals_per_pulse)
  vals <- rep(NA_real_, n_pulses * n_vals_per_pulse)
  dest <- sequence(take, from = (seq_len(n_pulses) - 1L) * n_vals_per_pulse + 1L)
  src <- sequence(take, from = b + 1L)
  vals[dest] <- nums[src]
  mat <- matrix(vals, ncol = 4L, byrow = TRUE)

  measurements <- data.frame(
    pulse_id = rep(seq_len(n_pulses), each = n_meas),
    datetime = rep(pulse_times, each = n_meas) + rep(seq_len(n_meas) - 1L, times = n_pulses),
    do = mat[, 1L],
    di = mat[, 2L],
    uo = mat[, 3L],
    ui = mat[, 4L],
    stringsAsFactors = FALSE
  )

  if (show_progress) {
    show_message(sprintf(
      "Successfully parsed %s pulses with %s measurements\n",
      format(nrow(diagnostics), big.mark = ","),
      format(nrow(measurements), big.mark = ",")
    ))
  }

  list(
    diagnostics = diagnostics,
    measurements = measurements
  )
}

#' Extract a numeric diagnostic value from ICT pulse headers
#'
#' @param text Character vector of pulse header substrings.
#' @param key Character scalar naming the JSON key to extract (e.g. \code{"bv"}).
#'
#' @return Double vector of the same length as \code{text}, with \code{NA_real_}
#'   where \code{key} is absent or non-numeric.
#'
#' @keywords internal
#' @noRd
header_value <- function(text, key) {
  out <- rep(NA_real_, length(text))
  if (length(text) == 0L) {
    return(out)
  }
  pattern <- paste0(
    '"', key, '"\\s*:\\s*\\K[+-]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?'
  )
  m <- regexpr(pattern, text, perl = TRUE)
  found <- !is.na(m) & m > 0L
  if (any(found)) {
    len <- attr(m, "match.length")
    out[found] <- as.numeric(substr(text[found], m[found], m[found] + len[found] - 1L))
  }
  out
}

#' Read ICT Legacy format
#'
#' @param file_path Path to data file
#' @param chunk_size Characters per chunk
#' @param show_progress Show progress updates
#' @param ... Additional arguments
#' @keywords internal
#' @noRd
read_ict_legacy <- function(file_path, chunk_size, show_progress, ...) {

  if (show_progress) {
    show_message("???? Reading ICT legacy format...\n")
  }

  # Read file content
  con <- file(file_path, "rb")
  on.exit(close(con))

  file_content <- readBin(con, "raw", n = file.info(file_path)$size)
  file_content <- rawToChar(file_content)

  # Extract Rdg sections with nested structure
  # This format has "Rdg" arrays with key-value pairs and "T" arrays for temperatures

  # Find all Rdg blocks
  rdg_pattern <- '\\{"Rdg":\\[([^\\]]+)\\]'
  rdg_matches <- gregexpr(rdg_pattern, file_content, perl = TRUE)

  if (rdg_matches[[1]][1] == -1) {
    stop("No 'Rdg' sections found in legacy format")
  }

  # Extract and process each Rdg block
  # Note: This would need full implementation based on actual legacy format structure

  warning("Legacy format parsing needs full implementation for your specific format")

  return(list(
    diagnostics = create_empty_diagnostics(),
    measurements = create_empty_measurements()
  ))
}

#' Read CSV format (tab or comma delimited)
#'
#' @param file_path Path to data file
#' @param show_progress Show progress updates
#' @param ... Additional arguments
#' @keywords internal
#' @noRd
read_csv_format <- function(file_path, show_progress, ...) {

  if (show_progress) {
    show_message("???? Reading CSV/tab-delimited format...\n")
  }

  # Detect delimiter
  first_line <- readLines(file_path, n = 1)
  delimiter <- if (grepl("\t", first_line)) {
    "\t"
  } else {
    ","
  }

  if (show_progress) {
    show_message(sprintf("Detected delimiter: %s\n",
                        if(delimiter == "\t") "tab" else "comma"))
  }

  # Read the CSV file
  data <- readr::read_delim(
    file_path,
    delim = delimiter,
    show_col_types = FALSE,
    progress = show_progress
  )

  # Standardise column names
  names(data) <- tolower(names(data))
  names(data) <- gsub("\\.", "_", names(data))

  # Check for required columns
  required_cols <- c("do", "di", "uo", "ui")
  missing_cols <- setdiff(required_cols, names(data))

  if (length(missing_cols) > 0) {
    stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
  }

  # Handle datetime column (various possible names)
  datetime_col <- NULL
  possible_datetime <- c("datetime", "date_time", "timestamp", "date", "time")

  for (col in possible_datetime) {
    if (col %in% names(data)) {
      datetime_col <- col
      break
    }
  }

  # If separate date and time columns, combine them
  if (is.null(datetime_col) && all(c("date", "time") %in% names(data))) {
    data$datetime <- as.POSIXct(paste(data$date, data$time))
    datetime_col <- "datetime"
  }

  if (is.null(datetime_col)) {
    stop("No datetime column found in CSV")
  }

  # Rename datetime column if needed
  if (datetime_col != "datetime") {
    names(data)[names(data) == datetime_col] <- "datetime"
  }

  # Ensure datetime is POSIXct
  if (!inherits(data$datetime, "POSIXct")) {
    data$datetime <- as.POSIXct(data$datetime)
  }

  # Add pulse_id if missing
  if (!"pulse_id" %in% names(data)) {
    # Assume new pulse every 30 minutes (1800 seconds)
    time_diffs <- c(0, diff(as.numeric(data$datetime)))
    data$pulse_id <- cumsum(time_diffs > 1800) + 1
  }

  # Separate diagnostics and measurements
  diagnostic_cols <- intersect(names(data),
                               c("pulse_id", "datetime", "batt_volt", "batt_v", "batteryvoltage",
                                 "batt_current", "batt_c", "batterycurrent",
                                 "batt_temp", "batt_t", "batterytemperature",
                                 "external_volt", "ext_v", "externalvoltage",
                                 "external_current", "ext_c", "externalcurrent"))

  measurement_cols <- c("pulse_id", "datetime", "do", "di", "uo", "ui")

  # Create diagnostics (one per pulse)
  if (length(diagnostic_cols) > 2) {
    diagnostics <- data %>%
      dplyr::select(dplyr::all_of(diagnostic_cols)) %>%
      dplyr::group_by(pulse_id) %>%
      dplyr::slice(1) %>%
      dplyr::ungroup()

    # Standardise column names
    names(diagnostics) <- gsub("batt_v$|batteryvoltage", "batt_volt", names(diagnostics))
    names(diagnostics) <- gsub("batt_c$|batterycurrent", "batt_current", names(diagnostics))
    names(diagnostics) <- gsub("batt_t$|batterytemperature", "batt_temp", names(diagnostics))
    names(diagnostics) <- gsub("ext_v$|externalvoltage", "external_volt", names(diagnostics))
    names(diagnostics) <- gsub("ext_c$|externalcurrent", "external_current", names(diagnostics))

  } else {
    # Create minimal diagnostics
    diagnostics <- data %>%
      dplyr::group_by(pulse_id) %>%
      dplyr::summarise(
        datetime = dplyr::first(datetime),
        .groups = "drop"
      )
  }

  # Create measurements
  measurements <- data %>%
    dplyr::select(dplyr::all_of(measurement_cols))

  return(list(
    diagnostics = as.data.frame(diagnostics),
    measurements = as.data.frame(measurements)
  ))
}

#' Read Sap Flow Tool CSV export format
#'
#' Imports temperature signal data exported from ICT International's Sap Flow
#' Tool software. This format is produced when users export raw signal data
#' from BIN files recorded by SFM1x sensors.
#'
#' The Sap Flow Tool CSV has a 3-line header:
#' \itemize{
#'   \item Line 1: Export metadata (software version, export date)
#'   \item Line 2: Device name repeated for each column
#'   \item Line 3: Column descriptions with sensor positions and units
#' }
#'
#' Data is recorded at 0.5-second intervals with columns for OuterDownstream,
#' OuterUpstream, InnerDownstream, and InnerUpstream temperature readings.
#' Pulses are identified by time gaps between measurement blocks.
#'
#' @param file_path Path to data file
#' @param show_progress Show progress updates
#' @param ... Additional arguments (currently unused)
#' @return A list with diagnostics and measurements data frames
#' @keywords internal
#' @noRd
read_sft_csv_format <- function(file_path, show_progress, ...) {

  if (show_progress) {
    show_message("Reading Sap Flow Tool CSV export...\n")
  }

  # --- Parse the 3-line header ---
  header_lines <- readLines(file_path, n = 3, warn = FALSE)

  # Line 1: "Exported from Sap Flow Tool (1.6.0) on 5/03/2026 at 8:46 PM"
  sft_version <- NULL
  if (grepl("Sap Flow Tool", header_lines[1])) {
    version_match <- regmatches(header_lines[1],
                                regexpr("\\([0-9.]+\\)", header_lines[1]))
    if (length(version_match) > 0) {
      sft_version <- gsub("[()]", "", version_match)
    }
  }

  # Line 3: column descriptions e.g. "dd/MM/yyyy hh:mm:ss.zzz,DOY,0_OuterDownstream(DegC),..."
  col_desc_line <- header_lines[3]
  col_descriptions <- strsplit(col_desc_line, ",")[[1]]
  # Remove trailing empty element from trailing comma
  col_descriptions <- col_descriptions[nzchar(trimws(col_descriptions))]

  # Map Sap Flow Tool column names to standard names
  # Expected pattern: 0_OuterDownstream(DegC), 1_OuterUpstream(DegC),
  #                   2_InnerDownstream(DegC), 3_InnerUpstream(DegC)
  n_data_cols <- length(col_descriptions)
  col_names <- character(n_data_cols)
  col_names[1] <- "datetime"
  col_names[2] <- "doy"

  # Map sensor position columns
  for (i in seq_along(col_descriptions)) {
    desc <- tolower(col_descriptions[i])
    if (grepl("outerdownstream", desc)) {
      col_names[i] <- "do"
    } else if (grepl("outerupstream", desc)) {
      col_names[i] <- "uo"
    } else if (grepl("innerdownstream", desc)) {
      col_names[i] <- "di"
    } else if (grepl("innerupstream", desc)) {
      col_names[i] <- "ui"
    }
  }

  # Check all four sensor columns were found
  required <- c("do", "uo", "di", "ui")
  missing <- setdiff(required, col_names)
  if (length(missing) > 0) {
    stop("Could not identify sensor columns in Sap Flow Tool CSV. ",
         "Missing: ", paste(missing, collapse = ", "), ". ",
         "Column descriptions found: ", paste(col_descriptions, collapse = ", "))
  }

  if (show_progress) {
    show_message(sprintf("  Sap Flow Tool version: %s\n",
                          if (!is.null(sft_version)) sft_version else "unknown"))
    show_message(sprintf("  Sensor columns: %s\n",
                          paste(col_descriptions[col_names %in% required],
                                collapse = ", ")))
  }

  # --- Read the data ---
  # Skip 3 header lines, read as CSV
  # Sap Flow Tool CSV lines have a trailing comma, creating an extra empty column.
  # We must provide a name for it or readr/read.csv will segfault or error.
  read_col_names <- c(col_names, "sft_trailing")

  data <- readr::read_csv(
    file_path,
    skip = 3,
    col_names = read_col_names,
    col_types = readr::cols(
      datetime = readr::col_character(),
      doy = readr::col_double(),
      sft_trailing = readr::col_skip(),
      .default = readr::col_double()
    ),
    show_col_types = FALSE,
    progress = show_progress
  )

  if (show_progress) {
    show_message(sprintf("  Read %s rows\n", format(nrow(data), big.mark = ",")))
  }

  # --- Parse datetime ---
  # Format: dd/MM/yyyy HH:mm:ss.fff
  data$datetime <- as.POSIXct(data$datetime, format = "%d/%m/%Y %H:%M:%OS")

  n_na_times <- sum(is.na(data$datetime))
  if (n_na_times > 0) {
    warning(sprintf("%d datetime values could not be parsed", n_na_times))
  }

  # Remove rows with NA datetimes
  if (n_na_times > 0) {
    data <- data[!is.na(data$datetime), ]
  }

  # --- Identify pulses ---
  # Pulses are groups of continuous 0.5s readings separated by large time gaps
  # Typical pattern: ~5-6 min of data at 0.5s, then ~25 min gap, repeating every 30 min
  time_diffs <- c(0, diff(as.numeric(data$datetime)))

  # A new pulse starts when the time gap exceeds a threshold

  # Use median of non-zero diffs to find the recording interval (0.5s),
  # then define a gap as anything much larger than that
  recording_interval <- stats::median(time_diffs[time_diffs > 0 & time_diffs < 10])
  gap_threshold <- max(recording_interval * 10, 30)  # At least 30 seconds

  data$pulse_id <- cumsum(time_diffs > gap_threshold) + 1L

  n_pulses <- max(data$pulse_id)

  if (show_progress) {
    show_message(sprintf("  Identified %s pulses (recording interval: %.1fs, gap threshold: %.0fs)\n",
                          format(n_pulses, big.mark = ","),
                          recording_interval, gap_threshold))
  }

  # --- Create diagnostics (one row per pulse, minimal since SFT has no battery data) ---
  diagnostics <- data %>%
    dplyr::group_by(pulse_id) %>%
    dplyr::summarise(
      datetime = dplyr::first(datetime),
      .groups = "drop"
    )

  # --- Create measurements ---
  measurements <- data %>%
    dplyr::select(dplyr::all_of(c("pulse_id", "datetime", "do", "di", "uo", "ui")))

  return(list(
    diagnostics = as.data.frame(diagnostics),
    measurements = as.data.frame(measurements)
  ))
}

#' Start tokens of Sap Flow Tool binary raw-temperature files
#'
#' @return Named list of 4-byte raw vectors: `old` (revisions R1-0 to R1-3),
#'   `new` (R1-4 to R1-6, followed by a revision byte) and `end` (block end).
#' @keywords internal
#' @noRd
sfm_bin_tokens <- function() {
  list(
    old = as.raw(c(0xFF, 0xEF, 0xCD, 0xAB)),
    new = as.raw(c(0xFF, 0xAA, 0xFE, 0xCD)),
    end = as.raw(c(0xAB, 0xCD, 0xEF, 0xFF))
  )
}

#' Is a file a Sap Flow Tool binary raw-temperature file?
#'
#' @param bytes Raw vector holding at least the first four bytes of the file.
#' @return `TRUE` when the bytes begin with an SFM binary start token.
#' @keywords internal
#' @noRd
is_sfm_bin <- function(bytes) {
  tok <- sfm_bin_tokens()
  starts <- function(p) length(bytes) >= 4L && all(bytes[1:4] == p)
  starts(tok$old) || starts(tok$new)
}

#' Read an SFM binary raw-temperature file
#'
#' Decodes the binary `.bin` files that ICT International SFM1 sap flow
#' meters (firmware revisions R1-0 to R1-6) store and that Sap Flow Tool opens.
#' The file is a sequence of blocks, one per heat pulse. Each block holds a
#' header (record count, start time, sample rate, description, serial) and
#' 17-byte records of four XOR-scrambled 32-bit floats: the raw thermistor
#' temperatures in degrees C. No ratios are stored.
#'
#' The record order is inner downstream, outer downstream, inner upstream,
#' outer upstream; this was checked against Sap Flow Tool's own CSV export.
#' See `knowledge_docs/function_reasoning/261207_read_sfm_bin_reasoning.md`.
#'
#' @param path Path to the `.bin` file.
#' @return A list with `values` (data frame of `block`, `datetime`, `do`, `di`,
#'   `uo`, `ui`, times as logger wall-clock labelled UTC), `blocks` (one row
#'   per block: offset, start, records, sample rate, description, serial and
#'   any extra header values as `header_value_<i>`), `revision` and
#'   `skipped_blocks`.
#' @keywords internal
#' @noRd
read_sfm_bin <- function(path) {
  b <- readBin(path, "raw", n = file.size(path))
  n <- length(b)
  if (n == 0L) stop("No data in the raw temperature file.", call. = FALSE)

  tok <- sfm_bin_tokens()
  head4 <- function(x, p) length(x) >= 4L && all(x[1:4] == p)
  if (head4(b, tok$old)) {
    rev <- "R1-0123"
  } else if (head4(b, tok$new)) {
    rev <- switch(as.character(if (n >= 5L) as.integer(b[5]) else NA_integer_),
                  "14" = "R1-4", "15" = "R1-5", "16" = "R1-6", NA_character_)
    if (is.na(rev)) {
      stop("Unknown SFM binary revision byte; this file format is not supported.",
           call. = FALSE)
    }
  } else {
    stop("Not an SFM binary raw-temperature file (unknown start token).",
         call. = FALSE)
  }
  start_tok <- if (rev == "R1-0123") tok$old else tok$new

  overhead <- c("R1-0123" = 52L, "R1-4" = 58L, "R1-5" = 66L, "R1-6" = 114L)[[rev]]
  n_extra <- c("R1-0123" = 0L, "R1-4" = 0L, "R1-5" = 2L, "R1-6" = 5L)[[rev]]
  rec_key <- as.integer(charToRaw("ikfYQCYg8IDGrcUq"))

  # Positions where the four bytes `p` start: candidates for the first byte,
  # narrowed byte by byte.
  find4 <- function(x, p) {
    m <- length(x) - 3L
    if (m < 1L) return(integer(0))
    i <- which(x == p[1])
    i <- i[i <= m]
    for (k in 2:4) i <- i[x[i + (k - 1L)] == p[k]]
    i
  }

  # Size of the block starting at `pos`, or NA if no complete, well-formed
  # block starts there.
  block_size <- function(pos) {
    if (pos + 7L > n || !all(b[pos:(pos + 3L)] == start_tok)) return(NA_integer_)
    count <- if (rev == "R1-0123") {
      as.integer(b[pos + 4L])
    } else {
      as.integer(b[pos + 5L]) * 256L + as.integer(b[pos + 6L])
    }
    size <- count * 17L + overhead
    last <- pos + size - 1L
    if (count == 0L || last > n || !all(b[(last - 3L):last] == tok$end)) {
      return(NA_integer_)
    }
    size
  }

  unscramble_text <- function(raw, k0) {
    d <- bitwXor(as.integer(raw), (k0 + seq_along(raw) - 1L) %% 256L)
    cut <- match(0L, d, nomatch = length(d) + 1L) - 1L
    if (cut < 1L) return("")
    s <- rawToChar(as.raw(d[seq_len(cut)]))
    Encoding(s) <- "latin1"
    trimws(gsub("\\s+", " ", enc2utf8(s)))
  }

  parse_block <- function(blk) {
    p <- if (rev == "R1-0123") 6L else 8L
    count <- (length(blk) - overhead) %/% 17L
    year <- as.integer(blk[p]) * 256L + as.integer(blk[p + 1L])
    dt <- as.integer(blk[(p + 2L):(p + 6L)])
    p <- p + 7L
    start <- as.POSIXct(
      sprintf("%04d-%02d-%02d %02d:%02d:%02d", year, dt[1], dt[2], dt[3], dt[4], dt[5]),
      tz = "UTC", format = "%Y-%m-%d %H:%M:%S"
    )
    if (is.na(start)) stop("Invalid date in block header.", call. = FALSE)

    f32 <- function(k) {
      readBin(blk[p:(p + 4L * k - 1L)], "numeric", size = 4, n = k, endian = "little")
    }
    extras <- numeric(0)
    if (n_extra > 0L) {
      extras <- f32(n_extra)
      p <- p + 4L * n_extra
    }
    rate <- 1
    if (rev != "R1-0123") {
      rate <- f32(1L)
      p <- p + 4L
      # A damaged rate (some blocks hold FF FF FF FF) is set from the file's
      # other blocks once they are all read.
      if (!is.finite(rate) || rate <= 0 || rate > 1000) rate <- NA_real_
    }

    desc <- unscramble_text(blk[p:(p + 27L)], 0xAA)
    p <- p + 28L
    serial <- unscramble_text(blk[p:(p + 7L)], 0xC6)
    p <- p + 8L
    desc2 <- serial2 <- NA_character_
    if (rev == "R1-6") {
      desc2 <- unscramble_text(blk[p:(p + 27L)], 0xCE)
      p <- p + 28L
      serial2 <- unscramble_text(blk[p:(p + 7L)], 0xEA)
      p <- p + 8L
    }

    # Each record: one salt byte, then 16 bytes XORed with the fixed key and
    # the salt. Matrices are row = record, column = byte.
    m <- matrix(as.integer(blk[p:(p + 17L * count - 1L)]), nrow = count, byrow = TRUE)
    salt <- m[, 1]
    keym <- matrix(rec_key, nrow = count, ncol = 16L, byrow = TRUE)
    # bitwXor() drops dimensions; all three vectors are column-major, and the
    # salt (one per record) recycles down each byte column.
    dec <- matrix(
      bitwXor(bitwXor(as.vector(m[, 2:17, drop = FALSE]), as.vector(keym)),
              rep(salt, 16L)),
      nrow = count
    )
    vals <- matrix(
      readBin(as.raw(t(dec)), "numeric", size = 4, n = 4L * count, endian = "little"),
      ncol = 4L, byrow = TRUE
    )

    # Plain values only: the tables are built once, after every block is
    # read (joining a small data frame per block took most of the time).
    list(vals = vals, start = as.numeric(start), count = count, rate = rate,
         extras = extras, desc = desc, serial = serial,
         desc2 = desc2, serial2 = serial2)
  }

  # Walk the blocks by their stated size; after a damaged block, resume at
  # the next start token that directly follows an end marker.
  ends <- find4(b, tok$end)
  resync <- find4(b, start_tok)
  resync <- resync[(resync - 4L) %in% ends]
  out <- list()
  offsets <- integer(0)
  skipped <- 0L
  pos <- 1L
  while (pos <= n) {
    size <- block_size(pos)
    if (is.na(size)) {
      if (pos == 1L) {
        stop("Could not read the first data block of the SFM binary file.",
             call. = FALSE)
      }
      skipped <- skipped + 1L
      nxt <- resync[resync > pos]
      if (length(nxt) == 0L) break
      pos <- nxt[1]
      next
    }
    out[[length(out) + 1L]] <- parse_block(b[pos:(pos + size - 1L)])
    offsets <- c(offsets, pos - 1L)
    pos <- pos + size
  }

  field <- function(name, type) vapply(out, function(o) o[[name]], type)
  counts <- field("count", integer(1))
  starts <- field("start", numeric(1))
  rates <- field("rate", numeric(1))

  # Blocks with a damaged sample rate take the rate of the file's other
  # blocks.
  bad_rate <- which(is.na(rates))
  if (length(bad_rate) > 0L) {
    good <- rates[-bad_rate]
    file_rate <- if (length(good) > 0L) stats::median(good) else 1
    rates[bad_rate] <- file_rate
    warning(sprintf(paste0(
      "%d block(s) in '%s' had no valid sample rate and were given the ",
      "file's usual rate of %g Hz."), length(bad_rate), basename(path), file_rate),
      call. = FALSE)
  }

  vals <- do.call(rbind, lapply(out, `[[`, "vals"))
  values <- data.frame(
    block = rep.int(seq_along(out), counts),
    datetime = .POSIXct(rep.int(starts, counts) +
                          (sequence(counts) - 1L) / rep.int(rates, counts), tz = "UTC"),
    do = vals[, 2],
    di = vals[, 1],
    uo = vals[, 4],
    ui = vals[, 3]
  )

  blocks <- data.frame(
    block = seq_along(out), offset = offsets,
    start = .POSIXct(starts, tz = "UTC"), records = counts, sample_rate_hz = rates,
    description = field("desc", character(1)), serial = field("serial", character(1)),
    description2 = field("desc2", character(1)), serial2 = field("serial2", character(1)),
    stringsAsFactors = FALSE
  )
  # R1-5 and R1-6 headers carry extra floats, kept as header_value_1, ...
  # R1-5: battery and external supply voltages. R1-6: battery and external
  # supply voltages, heat pulse duration (s), battery temperature (deg C)
  # and external supply current (mA). read_sfm_bin_format() labels them.
  for (i in seq_len(n_extra)) {
    blocks[[paste0("header_value_", i)]] <- vapply(out, function(o) o$extras[i], numeric(1))
  }

  list(values = values, blocks = blocks, revision = rev, skipped_blocks = skipped)
}

#' Read an SFM binary file into heat pulse data
#'
#' Each block of an SFM `.bin` file is one heat pulse, so the block number
#' becomes `pulse_id`.
#'
#' @param file_path Path to the `.bin` file.
#' @param show_progress Show progress updates.
#' @param ... Unused.
#' @return A list with `diagnostics` (one row per pulse, with the block's
#'   `logger_serial`; for R1-5 files also `batt_volt` and `external_volt`;
#'   for R1-6 files also `batt_volt`, `external_volt`,
#'   `heat_pulse_duration_s`, `battery_temp_c` and `external_current_ma`),
#'   `measurements` and `device` (serial, description, revision, sample rate,
#'   `heat_pulse_duration` when recorded, and the per-block header table).
#' @keywords internal
#' @noRd
read_sfm_bin_format <- function(file_path, show_progress, ...) {
  if (show_progress) show_message("Reading SFM binary raw-temperature file...\n")
  raw <- read_sfm_bin(file_path)

  if (raw$skipped_blocks > 0L) {
    warning(sprintf("%d damaged block(s) in '%s' could not be read and were skipped.",
                    raw$skipped_blocks, basename(file_path)), call. = FALSE)
  }

  v <- raw$values
  measurements <- data.frame(
    pulse_id = v$block, datetime = v$datetime,
    do = v$do, di = v$di, uo = v$uo, ui = v$ui
  )
  blocks <- raw$blocks
  diagnostics <- data.frame(pulse_id = blocks$block, datetime = blocks$start)
  # The serial in each block header, so find_deployments() can split a file
  # that joins downloads from more than one logger.
  serial <- trimws(as.character(blocks$serial))
  diagnostics$logger_serial <- ifelse(is.na(serial) | !nzchar(serial), NA_character_, serial)
  # R1-5 headers carry two supply voltages before the sample rate: the
  # internal battery (about 4.1 V, a single lithium cell) and the external or
  # solar supply (about 13.5 V). R1-6 headers carry five 32-bit floats: those
  # two voltages, the heat pulse duration (s), battery temperature (deg C) and
  # external supply current (mA).
  heat_pulse_duration <- NULL
  if (identical(raw$revision, "R1-5")) {
    diagnostics$batt_volt <- blocks$header_value_1
    diagnostics$external_volt <- blocks$header_value_2
  } else if (identical(raw$revision, "R1-6")) {
    diagnostics$batt_volt <- signif(blocks$header_value_1, 6)
    diagnostics$external_volt <- signif(blocks$header_value_2, 6)
    diagnostics$heat_pulse_duration_s <- signif(blocks$header_value_3, 6)
    diagnostics$battery_temp_c <- signif(blocks$header_value_4, 6)
    diagnostics$external_current_ma <- signif(blocks$header_value_5, 6)

    dur <- diagnostics$heat_pulse_duration_s
    dur <- dur[is.finite(dur)]
    if (length(dur) > 0L) {
      dur_range <- range(dur)
      if (dur_range[2] - dur_range[1] <= 1e-6) {
        heat_pulse_duration <- dur[1]
      } else {
        heat_pulse_duration <- stats::median(dur)
        warning(sprintf(
          "Heat pulse duration in '%s' varies across blocks (%g to %g s); using the median (%g s).",
          basename(file_path), dur_range[1], dur_range[2], heat_pulse_duration
        ), call. = FALSE)
      }
    }
  }

  first_non_empty <- function(x) {
    x <- x[!is.na(x) & nzchar(x)]
    if (length(x) == 0L) NA_character_ else x[1]
  }
  device <- list(
    manufacturer = "ICT International",
    model = "SFM1",
    serial = first_non_empty(blocks$serial),
    description = first_non_empty(blocks$description),
    file_revision = raw$revision,
    sample_rate_hz = stats::median(blocks$sample_rate_hz),
    skipped_blocks = raw$skipped_blocks,
    blocks = blocks
  )
  if (!is.null(heat_pulse_duration)) {
    device$heat_pulse_duration <- heat_pulse_duration
  }

  if (show_progress) {
    show_message(sprintf("  Read %s pulses (revision %s, serial %s)\n",
                         format(nrow(diagnostics), big.mark = ","),
                         raw$revision, device$serial))
  }

  list(diagnostics = diagnostics, measurements = measurements, device = device)
}

#' Create empty diagnostics data frame
#' @return Empty data frame with correct structure
#' @keywords internal
#' @noRd
create_empty_diagnostics <- function() {
  data.frame(
    pulse_id = integer(0),
    datetime = as.POSIXct(character(0)),
    batt_volt = numeric(0),
    batt_current = numeric(0),
    batt_temp = numeric(0),
    external_volt = numeric(0),
    external_current = numeric(0),
    stringsAsFactors = FALSE
  )
}

#' Create empty measurements data frame
#' @return Empty data frame with correct structure
#' @keywords internal
#' @noRd
create_empty_measurements <- function() {
  data.frame(
    pulse_id = integer(0),
    datetime = as.POSIXct(character(0)),
    do = numeric(0),
    di = numeric(0),
    uo = numeric(0),
    ui = numeric(0),
    stringsAsFactors = FALSE
  )
}

#' Fix Clock Drift in Device-Collected Data
#'
#' Corrects clock drift in device-collected data by applying a linear correction
#' based on a single calibration point observed when the device is connected to
#' a laptop or known accurate time source.
#'
#' @details
#' This function assumes that:
#' \itemize{
#'   \item The device clock was accurate at the start of the dataset
#'   \item Clock drift accumulated linearly over time
#'   \item A single calibration point is available (observed when connecting device)
#' }
#'
#' The correction is calculated as:
#' \deqn{corrected\_time = device\_time + (drift \times proportion\_elapsed)}
#'
#' Where \code{drift} is the total drift at calibration, and \code{proportion_elapsed}
#' is the fraction of time elapsed from dataset start to each measurement.
#'
#' **Important:** Original device timestamps are preserved in a new column called
#' \code{device_datetime} so you can always revert the correction if needed.
#'
#' @param data A heat_pulse_data object from read_heat_pulse_data() or a data frame containing the raw data
#' @param device_time_col Character string naming the column containing device
#'   timestamps (default: "datetime")
#' @param observed_device_time POSIXct timestamp showing what the device clock
#'   displayed at calibration point
#' @param observed_actual_time POSIXct timestamp showing the actual correct time
#'   at calibration point
#'
#' @return The input data frame with:
#'   \itemize{
#'     \item Original timestamps preserved in \code{device_datetime} column
#'     \item Corrected timestamps in the original \code{device_time_col} column
#'     \item Correction metadata stored as attributes on the corrected column
#'   }
#'
#' @section Attributes:
#' The corrected timestamp column will have the following attributes:
#' \describe{
#'   \item{drift_corrected}{Logical TRUE indicating correction was applied}
#'   \item{total_drift_seconds}{Numeric total drift in seconds at calibration}
#'   \item{calibration_date}{POSIXct actual time at calibration}
#' }
#'
#' @section Warnings:
#' \itemize{
#'   \item If correction has already been applied, the function returns data
#'         unchanged with a warning
#'   \item If any timestamps are later than the calibration point, a warning is
#'         issued that correction is being extrapolated
#' }
#'
#' @examples
#' # A logger read every 30 min for a day. When it was collected its clock
#' # showed 08:05, but the true time was 08:00: it had gained 5 minutes.
#' logged <- data.frame(
#'   datetime = seq(as.POSIXct("2025-01-15 08:00", tz = "UTC"),
#'                  by = "30 min", length.out = 49),
#'   air_temp_c = 20 + 5 * sin(seq(0, 2 * pi, length.out = 49))
#' )
#' fixed <- fix_clock_drift(logged,
#'   observed_device_time = as.POSIXct("2025-01-16 08:05", tz = "UTC"),
#'   observed_actual_time = as.POSIXct("2025-01-16 08:00", tz = "UTC"))
#'
#' # The drift is spread linearly over the record; the logged times are kept
#' # in device_datetime.
#' tail(fixed, 3)
#'
#' @family data preprocessing functions
#' @export
fix_clock_drift <- function(data,
                            device_time_col = "datetime",
                            observed_device_time,
                            observed_actual_time) {
  out <- drift_correct(data, device_time_col, observed_device_time,
                       observed_actual_time)
  chain_call(data, out, "fix_clock_drift", list(
    device_time_col = if (!identical(device_time_col, "datetime")) device_time_col,
    observed_device_time = observed_device_time,
    observed_actual_time = observed_actual_time))
}

#' Linear clock drift correction (the work behind fix_clock_drift())
#' @inheritParams fix_clock_drift
#' @keywords internal
#' @noRd
drift_correct <- function(data,
                          device_time_col = "datetime",
                          observed_device_time,
                          observed_actual_time) {

  # Handle heat_pulse_data objects
  if (inherits(data, "heat_pulse_data")) {
    # Apply correction to measurements
    if (!is.null(data$measurements) && nrow(data$measurements) > 0) {
      data$measurements <- drift_correct(
        data = data$measurements,
        device_time_col = device_time_col,
        observed_device_time = observed_device_time,
        observed_actual_time = observed_actual_time
      )
    }

    # Apply correction to diagnostics
    if (!is.null(data$diagnostics) && nrow(data$diagnostics) > 0) {
      data$diagnostics <- drift_correct(
        data = data$diagnostics,
        device_time_col = device_time_col,
        observed_device_time = observed_device_time,
        observed_actual_time = observed_actual_time
      )
    }

    # Update metadata to indicate correction was applied
    if (!is.null(data$metadata)) {
      data$metadata$clock_drift_corrected <- TRUE
      data$metadata$drift_correction_time <- Sys.time()
    }

    # Ensure class is preserved (especially for multiple_heat_pulse_data)
    original_class <- class(data)
    class(data) <- original_class

    return(data)
  }

  # Input validation for data frames
  if (!is.data.frame(data)) {
    stop("'data' must be a data frame or heat_pulse_data object")
  }

  if (!is.character(device_time_col) || length(device_time_col) != 1) {
    stop("'device_time_col' must be a single character string")
  }

  if (!device_time_col %in% names(data)) {
    stop("Column '", device_time_col, "' not found in data")
  }

  if (!inherits(observed_device_time, "POSIXct")) {
    stop("'observed_device_time' must be a POSIXct object")
  }

  if (!inherits(observed_actual_time, "POSIXct")) {
    stop("'observed_actual_time' must be a POSIXct object")
  }

  # Check if correction already applied
  has_device_datetime <- "device_datetime" %in% names(data)
  has_drift_attr <- !is.null(attr(data[[device_time_col]], "drift_corrected"))

  if (has_device_datetime && has_drift_attr) {
    warning(
      "Clock drift correction appears to have already been applied to this dataset. ",
      "Original timestamps are in 'device_datetime' column."
    )
    return(data)
  }

  # Convert device_time_col to POSIXct if needed
  if (!inherits(data[[device_time_col]], "POSIXct")) {
    data[[device_time_col]] <- as.POSIXct(data[[device_time_col]])
  }

  # Preserve original timestamps
  data$device_datetime <- data[[device_time_col]]

  # Get dataset start time (assume device was accurate at start)
  dataset_start <- min(data[[device_time_col]], na.rm = TRUE)

  # Calculate total drift at calibration point
  total_drift_seconds <- as.numeric(
    difftime(observed_actual_time, observed_device_time, units = "secs")
  )

  # Calculate time span from start to calibration
  total_time_span <- as.numeric(
    difftime(observed_device_time, dataset_start, units = "secs")
  )

  if (total_time_span <= 0) {
    stop(
      "Calibration point must be after the dataset start time. ",
      "Dataset start: ", format(dataset_start), ", ",
      "Calibration: ", format(observed_device_time)
    )
  }

  # Check for extrapolation beyond calibration point
  max_device_time <- max(data[[device_time_col]], na.rm = TRUE)
  if (max_device_time > observed_device_time) {
    n_extrapolated <- sum(data[[device_time_col]] > observed_device_time, na.rm = TRUE)
    warning(
      "Clock drift correction is being extrapolated beyond the calibration point. ",
      n_extrapolated, " timestamp(s) are later than the calibration point. ",
      "Correction accuracy may be reduced for these points."
    )
  }

  # Calculate proportional correction for each timestamp
  time_from_start <- as.numeric(
    difftime(data[[device_time_col]], dataset_start, units = "secs")
  )

  proportion_elapsed <- time_from_start / total_time_span

  # Apply linear drift correction
  correction_seconds <- total_drift_seconds * proportion_elapsed

  # Create corrected timestamps
  corrected_times <- data[[device_time_col]] + correction_seconds

  # Replace original column with corrected times
  data[[device_time_col]] <- corrected_times

  # Add metadata attributes to corrected column
  attr(data[[device_time_col]], "drift_corrected") <- TRUE
  attr(data[[device_time_col]], "total_drift_seconds") <- total_drift_seconds
  attr(data[[device_time_col]], "calibration_date") <- observed_actual_time

  return(data)
}
