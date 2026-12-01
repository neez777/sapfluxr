# Import of logger-summary exports: files in which the logger has already
# calculated the heat pulse velocity (and the HRM temperature ratio) for each
# pulse. They hold no raw temperature traces, so they enter the pipeline at
# `vh_results` and never pass through read_heat_pulse_data() or
# calc_heat_pulse_velocity().
#
# ICT SFM1 exports (#SFM_R1-4 / CFMT_2E2C) are the first supported format.
# Further formats add a parse_*() function that returns the same intermediate
# structure (see parse_ict_sfm1_summary()) and a branch in read_vh_summary().

#' Detect a logger-summary file format
#'
#' Looks at the first lines of a file to decide whether it is a processed
#' logger-summary export that [read_vh_summary()] can read.
#'
#' @param file_path Path to a file.
#'
#' @return A format string (currently `"ict_sfm1_summary"`), or `NA_character_`
#'   when the file is not a recognised logger-summary export.
#'
#' @examples
#' f <- tempfile(fileext = ".csv")
#' writeLines(c("Date,Time,DO,DI,UO,UI", "01/01/2024,00:00:00,20,20,20,20"), f)
#' detect_vh_summary_format(f)
#'
#' @keywords internal
#' @noRd
detect_vh_summary_format <- function(file_path) {
  if (!is.character(file_path) || length(file_path) != 1L || is.na(file_path) ||
      !file.exists(file_path)) {
    return(NA_character_)
  }

  head_lines <- tryCatch(
    readLines(file_path, n = 40L, warn = FALSE, encoding = "latin1"),
    error = function(e) character(0)
  )
  head_lines <- trimws(sfm1_ascii(head_lines))

  has_marker <- any(grepl("^#SFM_R", head_lines))
  has_layout <- any(grepl("^CFMT_", head_lines)) ||
    any(grepl("^#DATA_START", head_lines))

  if (has_marker && has_layout) "ict_sfm1_summary" else NA_character_
}

#' Strip non-ASCII bytes from lines read as Windows-1252
#'
#' Logger exports use a single-byte encoding for the degree symbol. Column and
#' header matching only needs ASCII, so everything else is dropped.
#'
#' @param x Character vector.
#' @return ASCII-only character vector with no `NA`.
#' @keywords internal
#' @noRd
sfm1_ascii <- function(x) {
  x <- iconv(x, from = "latin1", to = "ASCII", sub = "")
  x[is.na(x)] <- ""
  x
}

#' Read a logger-summary export into a vh_results object
#'
#' Reads files in which the logger has already calculated a heat pulse
#' velocity for every pulse (for example the processed CSV export from an ICT
#' SFM1 logger). These files contain the logger's HRM temperature ratio and
#' velocity but no raw temperature traces, so the result enters the analysis
#' pipeline at the `vh_results` stage: spacing correction, wound correction,
#' flux density, radial integration and aggregation all work as normal, while
#' the HPV calculation step and pulse-trace viewing are not available.
#'
#' @details
#' **What is read.** The logger's *uncorrected* HRM velocity is used. The
#' logger's own "Corrected" and "Sap Flow" columns are never used: they depend
#' on header settings (wounding coefficient, sapwood area, Vs factor) that are
#' ICT factory defaults on most loggers and are not specific to your tree.
#' The original columns are kept in `attr(x, "source_records")` for audit.
#'
#' **Deployments.** A single export often holds several unrelated campaigns,
#' possibly on different trees. The data are split into deployments wherever
#' there is a gap longer than `gap_hours`, wherever the logger serial number
#' changes, and at any `extra_breaks`. Each pulse carries a `deployment_id`
#' (`<serial>_<YYYYMMDD of first pulse>`). Use [summarise_deployments()] to
#' review them and [select_deployment()] to analyse one at a time; quality
#' control and corrections should be run per deployment.
#'
#' **Invalid values.** Values that cannot be used are set to `NA` (velocity
#' and `temp_ratio`) and flagged in `quality_flag`, so later steps cannot use
#' them. When several conditions apply the order of precedence is
#' `CALC_FAILED`, then `DATA_ILLOGICAL`, then `CALC_EXTREME`.
#' \describe{
#'   \item{`CALC_FAILED`}{The logger reported no velocity, or its diagnostic
#'     message names this sensor (for example "temp rise insufficient: inner").}
#'   \item{`DATA_ILLOGICAL`}{A thermistor reading (or its baseline) lies
#'     outside `temp_range`, indicating a failed thermistor.}
#'   \item{`CALC_EXTREME`}{The logger's floor value of -22.220 cm/hr, which is
#'     a clamp rather than a measurement.}
#'   \item{`DATA_SUSPECT`}{An off-schedule pulse (for example a manual test
#'     pulse). The value is kept.}
#' }
#'
#' **Diffusivity.** By default velocities are the logger's values, calculated
#' with the thermal diffusivity in the file header. Supply `diffusivity` (or a
#' non-standard `probe_spacing`) to recalculate velocities from the logger's
#' temperature ratio, `Vh = (k / x) * ln(ratio) * 3600`.
#'
#' **Pre-pulse temperature.** `prepulse_temp_c` is the mean of the
#' `Max - Rise` baselines of the plausible thermistors on each sensor. It is
#' used by the dynamic Becker and Edwards flux conversion.
#'
#' @param file_path Path to the export file.
#' @param format `"auto"` (default) to detect the format, or a format name
#'   returned by the format detection.
#' @param diffusivity Thermal diffusivity in cm^2/s. `NULL` (default) keeps the
#'   logger's own velocities; a number recalculates them from the ratio.
#' @param probe_spacing Probe spacing in cm (default 0.5). A value other than
#'   0.5 recalculates velocities from the ratio.
#' @param timezone Time zone the logger clock was set to. Clock values are
#'   relabelled with this zone, not shifted. Default `"UTC"`.
#' @param date_format `"auto"` (default), `"dmy"` or `"mdy"`. Automatic
#'   detection looks for a value above 12 in the first or second position and
#'   assumes day/month/year when the order is ambiguous.
#' @param gap_hours Gaps longer than this many hours start a new deployment
#'   (default 48).
#' @param extra_breaks Optional date-times (character, `Date` or `POSIXct`)
#'   at which to force a new deployment, for example a known reinstallation.
#' @param temp_range Plausible thermistor range in degrees C. Readings outside
#'   it mark the sensor as failed for that pulse. Default `c(-10, 50)`.
#' @param verbose Print a short summary of what was read.
#'
#' @return A `vh_results` data frame with two rows (outer and inner sensor)
#'   per pulse, the standard `vh_results` columns plus `deployment_id`, and
#'   these attributes in addition to the usual calculation attributes:
#'   `data_source` (`"logger_summary"`), `source_format`, `source_file`,
#'   `source_metadata` (list of parsed header fields, one per section in the
#'   file), `deployments` (one row per deployment), `source_records` (the
#'   logger's original values, one row per pulse) and `temp_range`.
#'
#' @seealso [summarise_deployments()], [select_deployment()],
#'   the format detection, [calc_velocity()] (to recalculate with a new k)
#'
#' @examples
#' \dontrun{
#' x <- read_vh_summary("SFM1_download.CSV", timezone = "Australia/Perth")
#' summarise_deployments(x)
#' d <- select_deployment(x, "SFM1MB06_20230717")
#' }
#'
#' @keywords internal
#' @noRd
read_vh_summary <- function(file_path,
                            format = "auto",
                            diffusivity = NULL,
                            probe_spacing = 0.5,
                            timezone = "UTC",
                            date_format = c("auto", "dmy", "mdy"),
                            gap_hours = 48,
                            extra_breaks = NULL,
                            temp_range = c(-10, 50),
                            verbose = TRUE) {

  date_format <- match.arg(date_format)

  if (!is.character(file_path) || length(file_path) != 1L || is.na(file_path) ||
      !file.exists(file_path)) {
    stop("File not found: ", paste(file_path, collapse = ", "), call. = FALSE)
  }
  if (!is.null(diffusivity) &&
      (!is.numeric(diffusivity) || length(diffusivity) != 1L ||
       is.na(diffusivity) || diffusivity <= 0)) {
    stop("diffusivity must be NULL or a single positive number", call. = FALSE)
  }
  if (!is.numeric(probe_spacing) || length(probe_spacing) != 1L ||
      is.na(probe_spacing) || probe_spacing <= 0) {
    stop("probe_spacing must be a single positive number", call. = FALSE)
  }
  if (!is.numeric(gap_hours) || length(gap_hours) != 1L ||
      is.na(gap_hours) || gap_hours <= 0) {
    stop("gap_hours must be a single positive number", call. = FALSE)
  }
  if (!is.numeric(temp_range) || length(temp_range) != 2L ||
      anyNA(temp_range) || temp_range[1] >= temp_range[2]) {
    stop("temp_range must be c(lower, upper) with lower < upper", call. = FALSE)
  }
  if (!is.character(timezone) || length(timezone) != 1L || is.na(timezone)) {
    stop("timezone must be a single time zone name", call. = FALSE)
  }

  known_formats <- "ict_sfm1_summary"
  if (!is.character(format) || length(format) != 1L ||
      !(format %in% c("auto", known_formats))) {
    stop("format must be \"auto\" or one of: ",
         paste(known_formats, collapse = ", "), call. = FALSE)
  }
  if (identical(format, "auto")) format <- detect_vh_summary_format(file_path)
  if (is.na(format)) {
    stop("Unable to detect a logger-summary format for file: ",
         basename(file_path),
         ". For raw temperature traces use read_heat_pulse_data().",
         call. = FALSE)
  }

  parsed <- switch(format,
    ict_sfm1_summary = parse_ict_sfm1_summary(file_path),
    stop("Unsupported format: ", format, call. = FALSE)
  )

  assemble_vh_summary(
    parsed, format = format, source_file = basename(file_path),
    diffusivity = diffusivity, probe_spacing = probe_spacing,
    timezone = timezone, date_format = date_format, gap_hours = gap_hours,
    extra_breaks = extra_breaks, temp_range = temp_range, verbose = verbose
  )
}

# ---- ICT SFM1 parser ---------------------------------------------------------

#' Parse the header block of one SFM1 summary section
#'
#' @param header_lines Lines between `#SFM_R` and `#DATA_START`.
#' @return Named list of header fields.
#' @keywords internal
#' @noRd
parse_sfm1_header <- function(header_lines) {
  fields <- function(key) {
    hit <- grep(paste0("^[[:space:]]*", key), header_lines, ignore.case = TRUE, value = TRUE)
    if (length(hit) == 0L) return(character(0))
    trimws(strsplit(hit[1L], ",", fixed = TRUE)[[1L]])
  }
  txt <- function(key) {
    f <- fields(key)
    if (length(f) >= 2L && nzchar(f[2L])) f[2L] else NA_character_
  }
  num <- function(key) suppressWarnings(as.numeric(txt(key)))
  pair <- function(key) {
    f <- fields(key)
    c(outer = suppressWarnings(as.numeric(f[2L])),
      inner = suppressWarnings(as.numeric(f[4L])))
  }

  list(
    serial_number = txt("Serial Number:"),
    app_serial = txt("APP Serial #:"),
    app_version = txt("APP Ver:"),
    com_version = txt("COM Ver:"),
    instrument_name = txt("Instrument Name:"),
    comment = txt("Comment:"),
    asymmetry_multiplier = pair("Base-line asymmetry multiplier"),
    asymmetry_offset = pair("Base-line asymmetry offset"),
    thermal_diffusivity = num("Thermal diffusivity:"),
    wounding_coefficient = num("Wounding coefficient:"),
    vs_factor = num("Vs factor:"),
    sapwood_area_1_cm2 = num("Corrected sap flow sapwood area 1:"),
    sapwood_area_2_cm2 = num("Corrected sap flow sapwood area 2:"),
    pulse_energy_j = num("Pulse Energy:")
  )
}

#' Column-name patterns for SFM1 summary exports
#'
#' Matched against lower-case, ASCII-only column names, so the degree symbol
#' and trailing spaces in the logger's headers do not matter.
#'
#' @return Named character vector: output name -> regular expression.
#' @keywords internal
#' @noRd
sfm1_column_patterns <- function() {
  c(date_raw = "^date", time_raw = "^time",
    uncorrected_out_cm_hr = "^uncorrected out", uncorrected_in_cm_hr = "^uncorrected in",
    corrected_out_cm_hr = "^corrected out", corrected_in_cm_hr = "^corrected in",
    sap_flow_out_kg_hr = "^sap flow out", sap_flow_in_kg_hr = "^sap flow in",
    max_td_out_c = "^max td out", max_tu_out_c = "^max tu out",
    rise_td_out_c = "^rise td out", rise_tu_out_c = "^rise tu out",
    ratio_out = "^ratio out",
    max_td_in_c = "^max td in", max_tu_in_c = "^max tu in",
    rise_td_in_c = "^rise td in", rise_tu_in_c = "^rise tu in",
    ratio_in = "^ratio in",
    pulse_duration_s = "^pulse duration",
    battery_v = "^internal battery voltage",
    battery_temp_c = "^internal battery temperature",
    external_power_present = "^external power supply present",
    external_v = "^external power supply voltage",
    external_ma = "^external power supply current",
    diagnostic_message = "^diagnostic")
}

#' Turn the data lines of one SFM1 section into a record table
#'
#' @param data_lines Character vector of data rows.
#' @param col_names Lower-case ASCII column names from the section header.
#' @param meta Parsed header list for the section.
#' @param section Section index within the file.
#' @return Data frame with one row per pulse, or `NULL` when there are no rows.
#' @keywords internal
#' @noRd
sfm1_section_records <- function(data_lines, col_names, meta, section) {
  if (length(data_lines) == 0L) return(NULL)

  patterns <- sfm1_column_patterns()
  required <- c("date_raw", "time_raw", "uncorrected_out_cm_hr",
                "uncorrected_in_cm_hr", "ratio_out", "ratio_in")
  col_index <- vapply(patterns, function(p) {
    j <- grep(p, col_names)[1L]
    if (is.na(j)) NA_integer_ else j
  }, integer(1))
  absent <- required[is.na(col_index[required])]
  if (length(absent) > 0L) {
    stop("SFM1 summary section ", section, " is missing required column(s): ",
         paste(absent, collapse = ", "), call. = FALSE)
  }

  parts <- strsplit(data_lines, ",", fixed = TRUE)
  cell <- function(j) {
    trimws(vapply(parts, function(p) if (length(p) >= j) p[j] else "", character(1)))
  }

  out <- lapply(names(patterns), function(nm) {
    if (is.na(col_index[[nm]])) rep(NA_character_, length(parts)) else cell(col_index[[nm]])
  })
  names(out) <- names(patterns)
  df <- as.data.frame(out, stringsAsFactors = FALSE)

  text_cols <- c("date_raw", "time_raw", "external_power_present", "diagnostic_message")
  for (nm in setdiff(names(df), text_cols)) {
    df[[nm]] <- suppressWarnings(as.numeric(df[[nm]]))
  }
  df$external_power_present <- ifelse(
    is.na(df$external_power_present), NA, grepl("^present", tolower(df$external_power_present)))
  df$diagnostic_message[is.na(df$diagnostic_message)] <- ""

  df$section <- section
  df$serial_number <- if (is.na(meta$serial_number)) "unknown" else meta$serial_number
  df$logger_k <- meta$thermal_diffusivity
  df$raw_line <- trimws(data_lines)
  df
}

#' Parse an ICT SFM1 summary export (#SFM_R1-4 / CFMT_2E2C)
#'
#' Reads every header + data section in the file (a file can hold several
#' appended downloads), tolerating a Windows-1252 degree symbol, a leading
#' blank line, text such as "USB" in numeric power fields, and trailing spaces
#' in headers and values.
#'
#' @param file_path Path to the export.
#' @return `list(records, metadata)`: one row per pulse across all sections,
#'   and a list of parsed header fields (one element per section).
#' @keywords internal
#' @noRd
parse_ict_sfm1_summary <- function(file_path) {
  lines <- sfm1_ascii(readLines(file_path, warn = FALSE, encoding = "latin1"))
  trimmed <- trimws(lines)

  starts <- which(grepl("^#SFM_R", trimmed))
  if (length(starts) == 0L) {
    stop("No '#SFM_R' header found in ", basename(file_path), call. = FALSE)
  }
  ends <- c(starts[-1L] - 1L, length(lines))

  meta <- vector("list", length(starts))
  recs <- vector("list", length(starts))

  for (s in seq_along(starts)) {
    seg <- lines[starts[s]:ends[s]]
    seg_trim <- trimws(seg)

    marker <- which(grepl("^#DATA_START", seg_trim))[1L]
    if (is.na(marker)) {
      warning("Section ", s, " of ", basename(file_path),
              " has no '#DATA_START' marker and was skipped.", call. = FALSE)
      next
    }

    meta[[s]] <- parse_sfm1_header(seg[seq_len(marker - 1L)])
    meta[[s]]$section <- s

    after <- seq_along(seg)[seq_along(seg) > marker]
    header_at <- after[nzchar(seg_trim[after])][1L]
    if (is.na(header_at)) next
    col_names <- tolower(trimws(strsplit(seg[header_at], ",", fixed = TRUE)[[1L]]))

    body <- if (header_at < length(seg)) seg[(header_at + 1L):length(seg)] else character(0)
    data_lines <- body[grepl("^[[:space:]]*[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}[[:space:]]*,", body)]
    meta[[s]]$n_rows <- length(data_lines)

    recs[[s]] <- sfm1_section_records(data_lines, col_names, meta[[s]], s)
  }

  records <- do.call(rbind, recs[!vapply(recs, is.null, logical(1))])
  list(records = records, metadata = meta)
}

# ---- helpers shared by logger-summary parsers -----------------------------------

#' Decide whether dates are day/month/year or month/day/year
#' @keywords internal
#' @noRd
detect_sfm_date_order <- function(date_raw, verbose = TRUE) {
  parts <- strsplit(date_raw, "/", fixed = TRUE)
  first <- suppressWarnings(as.integer(vapply(parts, function(p) p[1L], character(1))))
  second <- suppressWarnings(as.integer(vapply(
    parts, function(p) if (length(p) >= 2L) p[2L] else NA_character_, character(1))))
  first_big <- any(first > 12L, na.rm = TRUE)
  second_big <- any(second > 12L, na.rm = TRUE)

  if (first_big && second_big) {
    stop("Dates contain values above 12 in both the first and second positions; ",
         "set date_format explicitly.", call. = FALSE)
  }
  if (second_big) return("mdy")
  if (!first_big && verbose) {
    message("Date order is ambiguous (no day above 12); assuming day/month/year. ",
            "Use date_format to override.")
  }
  "dmy"
}

#' Parse logger date and time strings (padded or unpadded) to POSIXct (UTC)
#' @keywords internal
#' @noRd
parse_sfm_datetime <- function(date_raw, time_raw, order = c("dmy", "mdy")) {
  order <- match.arg(order)
  fmt <- if (order == "mdy") "%m/%d/%Y" else "%d/%m/%Y"
  txt <- paste(date_raw, time_raw)
  dt <- as.POSIXct(strptime(txt, paste(fmt, "%H:%M:%S"), tz = "UTC"), tz = "UTC")
  miss <- is.na(dt)
  if (any(miss)) {
    dt[miss] <- as.POSIXct(strptime(txt[miss], paste(fmt, "%H:%M"), tz = "UTC"), tz = "UTC")
  }
  dt
}

#' Flag pulses that do not sit on the logger's regular schedule
#'
#' The schedule is the modal interval and modal phase within the deployment.
#' Manual test pulses and unscheduled restarts fall off it.
#'
#' @param datetime POSIXct vector for one deployment.
#' @param tolerance_s Allowed distance from the scheduled phase, in seconds.
#' @return Logical vector.
#' @keywords internal
#' @noRd
flag_off_schedule <- function(datetime, tolerance_s = 120) {
  n <- length(datetime)
  if (n < 3L) return(rep(FALSE, n))
  t <- as.numeric(datetime)
  d <- diff(t)
  d <- d[d > 0 & d <= 86400]
  if (length(d) == 0L) return(rep(FALSE, n))

  interval <- as.numeric(names(which.max(table(round(d / 60) * 60))))
  if (!is.finite(interval) || interval < 60) return(rep(FALSE, n))

  phase <- t %% interval
  ref <- as.numeric(names(which.max(table(round(phase / 60) * 60))))
  dist <- abs(phase - ref)
  dist <- pmin(dist, interval - dist)
  dist > tolerance_s
}

#' Parse break points into POSIXct in the working time zone
#' @keywords internal
#' @noRd
parse_deployment_breaks <- function(x, tz) {
  if (is.null(x) || length(x) == 0L) return(numeric(0))
  if (inherits(x, "POSIXt")) return(as.numeric(as.POSIXct(x, tz = tz)))
  as.numeric(as.POSIXct(as.character(x), tz = tz))
}

#' Assign a deployment id to every pulse
#'
#' Rows must already be sorted by time. A new deployment starts at a gap longer
#' than `gap_hours`, at a change of logger serial number, or at a break point.
#'
#' @return Character vector of deployment ids, one per row.
#' @keywords internal
#' @noRd
assign_deployments <- function(datetime, serial, gap_hours, breaks) {
  key <- character(length(datetime))
  for (ser in unique(serial)) {
    idx <- which(serial == ser)
    t <- as.numeric(datetime[idx])
    new_dep <- c(TRUE, diff(t) > gap_hours * 3600)
    for (b in breaks) {
      new_dep <- new_dep | c(FALSE, t[-length(t)] < b & t[-1L] >= b)
    }
    key[idx] <- paste(ser, cumsum(new_dep), sep = "|")
  }
  keys <- unique(key)
  first <- match(keys, key)
  ids <- make.unique(
    paste0(sub("[|][0-9]+$", "", keys), "_", format(datetime[first], "%Y%m%d")),
    sep = "_")
  ids[match(key, keys)]
}

#' Build the vh_results rows for one sensor
#'
#' Applies the validity rules documented in [read_vh_summary()]. Invalid
#' velocities and ratios become `NA` so later steps cannot reuse them.
#'
#' @param rec Per-pulse record table (needs `off_schedule`, `pulse_id`,
#'   `deployment_id` and the logger columns).
#' @param sensor `"outer"` or `"inner"`.
#' @param k_row Diffusivity for each pulse (cm^2/s), used when recalculating.
#' @param recalc Recalculate velocity from the ratio instead of using the
#'   logger's value.
#' @return Data frame with the standard `vh_results` columns plus
#'   `deployment_id`.
#' @keywords internal
#' @noRd
sfm_sensor_rows <- function(rec, sensor, k_row, probe_spacing, recalc, temp_range) {
  s <- if (sensor == "outer") "out" else "in"
  other <- if (sensor == "outer") "inner" else "outer"

  unc <- rec[[paste0("uncorrected_", s, "_cm_hr")]]
  ratio <- rec[[paste0("ratio_", s)]]
  max_td <- rec[[paste0("max_td_", s, "_c")]]
  max_tu <- rec[[paste0("max_tu_", s, "_c")]]
  rise_td <- rec[[paste0("rise_td_", s, "_c")]]
  rise_tu <- rec[[paste0("rise_tu_", s, "_c")]]
  n <- nrow(rec)

  # Diagnostic messages name a sensor ("...: inner."); a message that names
  # neither sensor (for example "skipped: low power.") applies to both.
  msg <- tolower(rec$diagnostic_message)
  names_sensor <- grepl(sensor, msg, fixed = TRUE)
  names_other <- grepl(other, msg, fixed = TRUE)
  diag_applies <- nzchar(trimws(msg)) & (names_sensor | !names_other)

  nonpositive <- !is.na(ratio) & ratio <= 0
  failed <- is.na(unc) | is.na(ratio) | nonpositive | diag_applies

  # Thermistor plausibility: both the reading and its Max - Rise baseline
  in_range <- function(v) is.finite(v) & v >= temp_range[1] & v <= temp_range[2]
  base_d <- max_td - rise_td
  base_u <- max_tu - rise_tu
  ok_d <- in_range(max_td) & in_range(base_d)
  ok_u <- in_range(max_tu) & in_range(base_u)
  illogical <- (is.finite(max_td) & !ok_d) | (is.finite(max_tu) & !ok_u)

  # The logger floors velocities at -22.220 cm/hr; that is a clamp, not data
  clamped <- is.finite(unc) & abs(unc + 22.22) < 0.0051

  flag <- rep("OK", n)
  flag[rec$off_schedule] <- "DATA_SUSPECT"
  flag[clamped] <- "CALC_EXTREME"
  flag[illogical] <- "DATA_ILLOGICAL"
  flag[failed] <- "CALC_FAILED"

  valid <- flag %in% c("OK", "DATA_SUSPECT")
  vh <- rep(NA_real_, n)
  vh[valid] <- unc[valid]
  if (recalc) vh[valid] <- (k_row[valid] / probe_spacing) * log(ratio[valid]) * 3600

  pre <- rowMeans(cbind(ifelse(ok_d, base_d, NA_real_), ifelse(ok_u, base_u, NA_real_)),
                  na.rm = TRUE)
  pre[is.nan(pre)] <- NA_real_

  data.frame(
    datetime = rec$datetime,
    pulse_id = rec$pulse_id,
    method = "HRM",
    sensor_position = sensor,
    Vh_cm_hr_raw = vh,
    Vh_cm_hr = vh,
    Vs_cm_hr = vh,
    temp_ratio = ifelse(valid, ratio, NA_real_),
    prepulse_temp_c = pre,
    hrm_window_start_sec = NA_real_,
    hrm_window_end_sec = NA_real_,
    mhr_upstream_peak_sec = NA_real_,
    mhr_downstream_peak_sec = NA_real_,
    tmax_peak_time_sec = NA_real_,
    quality_flag = flag,
    deployment_id = rec$deployment_id,
    stringsAsFactors = FALSE
  )
}

#' Is the baseline asymmetry setting of a section the factory default?
#' @keywords internal
#' @noRd
sfm_asymmetry_default <- function(m) {
  if (is.null(m)) return(NA)
  all(abs(m$asymmetry_multiplier - 1) < 1e-9, na.rm = TRUE) &&
    all(abs(m$asymmetry_offset) < 1e-9, na.rm = TRUE)
}

#' Assemble parsed logger-summary records into a vh_results object
#'
#' Format-independent: any parser that returns `list(records, metadata)` with
#' the columns of [sfm1_column_patterns()] plus `section`, `serial_number`,
#' `logger_k` and `raw_line` can be assembled here.
#'
#' @keywords internal
#' @noRd
assemble_vh_summary <- function(parsed, format, source_file, diffusivity,
                                probe_spacing, timezone, date_format,
                                gap_hours, extra_breaks, temp_range, verbose) {
  rec <- parsed$records
  meta <- parsed$metadata
  if (is.null(rec) || nrow(rec) == 0L) {
    stop("No pulse records were found in ", source_file, call. = FALSE)
  }

  # Timestamps: parse, then relabel (not shift) into the logger's time zone
  order_used <- if (identical(date_format, "auto")) {
    detect_sfm_date_order(rec$date_raw, verbose)
  } else {
    date_format
  }
  rec$datetime <- parse_sfm_datetime(rec$date_raw, rec$time_raw, order_used)
  if (!identical(timezone, "UTC")) {
    rec$datetime <- lubridate::force_tz(rec$datetime, tzone = timezone)
  }
  bad <- is.na(rec$datetime)
  if (any(bad)) {
    warning(sum(bad), " row(s) with an unparseable or non-existent date-time ",
            "were dropped.", call. = FALSE)
    rec <- rec[!bad, , drop = FALSE]
  }
  if (nrow(rec) == 0L) stop("No valid timestamps in ", source_file, call. = FALSE)

  # Repeated downloads: drop exact repeats silently, warn on conflicting ones
  rec <- rec[order(rec$datetime, rec$serial_number, rec$section), , drop = FALSE]
  rec <- rec[!duplicated(paste(rec$serial_number, rec$raw_line)), , drop = FALSE]
  conflict <- duplicated(paste(rec$serial_number, as.numeric(rec$datetime)))
  if (any(conflict)) {
    warning(sum(conflict), " pulse(s) share a timestamp with different values; ",
            "the first was kept.", call. = FALSE)
    rec <- rec[!conflict, , drop = FALSE]
  }
  rownames(rec) <- NULL
  rec$pulse_id <- seq_len(nrow(rec))

  # Deployments and the off-schedule check (done within each deployment)
  rec$deployment_id <- assign_deployments(
    rec$datetime, rec$serial_number, gap_hours,
    parse_deployment_breaks(extra_breaks, timezone))
  ids <- unique(rec$deployment_id)
  rec$off_schedule <- FALSE
  for (id in ids) {
    i <- which(rec$deployment_id == id)
    rec$off_schedule[i] <- flag_off_schedule(rec$datetime[i])
  }

  # Per-deployment metadata taken from the section each deployment starts in
  sec <- rec$section[match(ids, rec$deployment_id)]
  from_meta <- function(field, template) {
    vapply(sec, function(s) {
      v <- if (is.null(meta[[s]])) NULL else meta[[s]][[field]]
      if (is.null(v) || length(v) == 0L) template else v[[1L]]
    }, FUN.VALUE = template)
  }
  logger_k <- from_meta("thermal_diffusivity", NA_real_)
  k_used <- if (is.null(diffusivity)) {
    ifelse(is.na(logger_k), 0.0025, logger_k)
  } else {
    rep(diffusivity, length(ids))
  }
  dep_tab <- data.frame(
    deployment_id = ids,
    serial_number = from_meta("serial_number", NA_character_),
    instrument_name = from_meta("instrument_name", NA_character_),
    comment = from_meta("comment", NA_character_),
    logger_k = logger_k,
    k_used = k_used,
    asymmetry_default = vapply(sec, function(s) sfm_asymmetry_default(meta[[s]]), logical(1)),
    stringsAsFactors = FALSE
  )

  non_default <- which(!vapply(meta, function(m) isTRUE(sfm_asymmetry_default(m)) ||
                                is.null(m), logical(1)))
  if (length(non_default) > 0L) {
    warning("Baseline asymmetry multiplier/offset in the logger header is not 1/0 ",
            "(section(s) ", paste(non_default, collapse = ", "), "). The logger may ",
            "already have applied an asymmetry correction to the velocities it reports.",
            call. = FALSE)
  }
  if (is.null(diffusivity) && length(unique(round(k_used, 8))) > 1L) {
    warning("Logger thermal diffusivity differs between deployments; each deployment ",
            "keeps the value its logger used. Supply `diffusivity` to use one value.",
            call. = FALSE)
  }

  # Velocities: the logger's values unless a different k or spacing is wanted
  recalc <- !is.null(diffusivity) || !isTRUE(all.equal(probe_spacing, 0.5))
  k_row <- k_used[match(rec$deployment_id, ids)]

  out <- rbind(
    sfm_sensor_rows(rec, "outer", k_row, probe_spacing, recalc, temp_range),
    sfm_sensor_rows(rec, "inner", k_row, probe_spacing, recalc, temp_range))
  out <- out[order(out$pulse_id, match(out$sensor_position, c("outer", "inner"))), ,
             drop = FALSE]

  keep <- setdiff(names(sfm1_column_patterns()), c("date_raw", "time_raw"))
  source_records <- rec[, c("datetime", "pulse_id", "deployment_id", "serial_number",
                            "section", keep, "off_schedule")]

  result <- new_vh_results(
    out,
    diffusivity = dep_tab$k_used[1L],
    probe_spacing = probe_spacing,
    baseline_method = "logger",
    pre_pulse = NA_real_,
    attrs = list(
      data_source = "logger_summary",
      source_format = format,
      source_file = source_file,
      source_metadata = meta,
      deployments = dep_tab,
      source_records = source_records,
      temp_range = temp_range
    )
  )

  if (verbose) {
    flagged <- table(out$quality_flag[out$quality_flag != "OK"])
    message(sprintf("Read %d pulses from %s: %d section(s), %d deployment(s).",
                    nrow(rec), source_file, sum(!vapply(meta, is.null, logical(1))),
                    length(ids)))
    if (length(flagged) > 0L) {
      message("  Flagged sensor rows: ",
              paste(sprintf("%s = %d", names(flagged), as.integer(flagged)), collapse = ", "))
    }
    message("  Logger summaries carry no raw traces. Review deployments with ",
            "summarise_deployments().")
  }

  result
}

#' Summarise the deployments in a logger-summary vh_results object
#'
#' One row per deployment, for deciding which campaigns are usable and which
#' trees they belong to before analysis. Counts are of sensor rows (outer and
#' inner together) unless stated.
#'
#' @param x A `vh_results` object from [read_vh_summary()] or
#'   [select_deployment()].
#' @param min_valid_pct A sensor counts as usable for a deployment when at
#'   least this percentage of its pulses carry a velocity (default 50).
#'
#' @return A data frame with columns `deployment_id`, `serial_number`,
#'   `instrument_name`, `comment`, `start`, `end`, `n_pulses`, `n_days`,
#'   `pct_valid_outer`, `pct_valid_inner`, `n_clamped` (logger floor value),
#'   `n_sensor_fault` (implausible thermistor), `n_logger_failed` (no
#'   velocity reported), `n_off_schedule` (pulses), `logger_k`,
#'   `asymmetry_default` and `status` (`"ok"`, `"outer only"`, `"inner only"`
#'   or `"check"`).
#'
#' @seealso [read_vh_summary()], [select_deployment()]
#'
#' @keywords internal
#' @noRd
summarise_deployments <- function(x, min_valid_pct = 50) {
  if (!inherits(x, "vh_results") || !"deployment_id" %in% names(x) ||
      is.null(attr(x, "deployments"))) {
    stop("x must be a vh_results object created by read_vh_summary()", call. = FALSE)
  }

  meta <- attr(x, "deployments")
  rec <- attr(x, "source_records")
  ids <- unique(x$deployment_id)
  ids <- ids[!is.na(ids)]  # rows added by quality control have no deployment

  rows <- lapply(ids, function(id) {
    d <- x[which(x$deployment_id == id), , drop = FALSE]
    m <- meta[match(id, meta$deployment_id), , drop = FALSE]
    pct <- function(sensor) {
      s <- d[d$sensor_position == sensor, , drop = FALSE]
      if (nrow(s) == 0L) NA_real_ else 100 * mean(!is.na(s$Vh_cm_hr_raw))
    }
    n_flag <- function(f) sum(d$quality_flag == f, na.rm = TRUE)
    off <- if (is.null(rec)) NA_integer_ else
      sum(rec$off_schedule[rec$deployment_id == id], na.rm = TRUE)

    data.frame(
      deployment_id = id,
      serial_number = m$serial_number,
      instrument_name = m$instrument_name,
      comment = m$comment,
      start = min(d$datetime),
      end = max(d$datetime),
      n_pulses = length(unique(d$pulse_id)),
      n_days = round(as.numeric(difftime(max(d$datetime), min(d$datetime),
                                         units = "days")), 1),
      pct_valid_outer = round(pct("outer"), 1),
      pct_valid_inner = round(pct("inner"), 1),
      n_clamped = n_flag("CALC_EXTREME"),
      n_sensor_fault = n_flag("DATA_ILLOGICAL"),
      n_logger_failed = n_flag("CALC_FAILED"),
      n_off_schedule = off,
      logger_k = m$logger_k,
      asymmetry_default = m$asymmetry_default,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)

  outer_ok <- !is.na(out$pct_valid_outer) & out$pct_valid_outer >= min_valid_pct
  inner_ok <- !is.na(out$pct_valid_inner) & out$pct_valid_inner >= min_valid_pct
  out$status <- ifelse(outer_ok & inner_ok, "ok",
                  ifelse(outer_ok, "outer only",
                    ifelse(inner_ok, "inner only", "check")))
  rownames(out) <- NULL
  out
}

#' Select one or more deployments from a logger-summary vh_results object
#'
#' Subsets by deployment while keeping the `vh_results` class and every
#' attribute that ordinary row subsetting drops, so the result can be passed
#' straight to quality control and correction functions.
#'
#' @param x A `vh_results` object from [read_vh_summary()].
#' @param deployment_id Character vector of deployment ids (see
#'   [summarise_deployments()]).
#' @param timezone Optional time zone for this deployment. Clock values are
#'   relabelled, not shifted, which suits files whose deployments were at
#'   different sites. `NULL` (default) leaves times unchanged.
#'
#' @return A `vh_results` object containing only the requested deployments.
#'   Its `diffusivity` attribute is the k used for that deployment.
#'
#' @seealso [read_vh_summary()], [summarise_deployments()]
#'
#' @keywords internal
#' @noRd
select_deployment <- function(x, deployment_id, timezone = NULL) {
  if (!inherits(x, "vh_results") || !"deployment_id" %in% names(x)) {
    stop("x must be a vh_results object created by read_vh_summary()", call. = FALSE)
  }
  ids <- unique(as.character(deployment_id))
  unknown <- setdiff(ids, x$deployment_id)
  if (length(ids) == 0L || length(unknown) > 0L) {
    stop("Deployment(s) not found: ", paste(unknown, collapse = ", "),
         ". Available: ", paste(unique(x$deployment_id), collapse = ", "), call. = FALSE)
  }

  out <- x[x$deployment_id %in% ids, , drop = FALSE]
  rownames(out) <- NULL
  out <- copy_vh_attributes(x, out)

  meta <- attr(x, "deployments")
  if (!is.null(meta)) {
    meta <- meta[meta$deployment_id %in% ids, , drop = FALSE]
    attr(out, "deployments") <- meta
    k <- unique(meta$k_used)
    if (length(k) == 1L) attr(out, "diffusivity") <- k
  }
  rec <- attr(x, "source_records")
  if (!is.null(rec)) {
    rec <- rec[rec$deployment_id %in% ids, , drop = FALSE]
    rownames(rec) <- NULL
    attr(out, "source_records") <- rec
  }

  if (!is.null(timezone)) {
    out$datetime <- lubridate::force_tz(out$datetime, tzone = timezone)
    if (!is.null(rec)) {
      attr(out, "source_records")$datetime <-
        lubridate::force_tz(rec$datetime, tzone = timezone)
    }
  }
  out
}
