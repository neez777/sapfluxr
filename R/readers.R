# Readers: one front end per kind of data, all sharing the column mapper
# (column_mapping.R) and the YAML presets in inst/import_presets/. ICT and
# TOMST files go through the legacy parsers; any other delimited or Campbell
# TOA5 file is mapped column by column. Each reader records the call that
# re-runs it, so write_script() can write the import line.
#
# Drafted by the Antigravity CLI from a spec and reviewed.

#' Build a reproducible call for a reader function
#'
#' @param fn Character scalar naming the reader function.
#' @param args Named list of arguments supplied to the reader.
#' @return A language call object with `NULL` arguments omitted.
#' @keywords internal
#' @noRd
reader_call <- function(fn, args) {
  keep <- !vapply(args, is.null, logical(1))
  as.call(c(list(as.name(fn)), args[keep]))
}

#' Read a delimited logger table as character columns
#'
#' @param file Path to a delimited text file.
#' @param format Optional list of format hints (`toa5`, `delimiter`).
#' @return A `data.frame` of character columns with original column names
#'   (`check.names = FALSE`), and a `"units"` attribute for TOA5 files.
#' @keywords internal
#' @noRd
read_logger_table <- function(file, format = list()) {
  if (!is.character(file) || length(file) != 1L || is.na(file) || !nzchar(file)) {
    stop("`file` must be a single non-empty file path.", call. = FALSE)
  }
  if (!file.exists(file)) {
    stop("File not found: ", file, call. = FALSE)
  }

  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  if (length(lines) == 0L) {
    stop("File is empty: ", file, call. = FALSE)
  }
  if (any(!validUTF8(lines))) {
    lines <- readLines(file, warn = FALSE, encoding = "latin1")
    lines <- iconv(lines, from = "latin1", to = "UTF-8")
  }
  lines[1L] <- sub("^\ufeff", "", lines[1L])

  is_toa5 <- isTRUE(format$toa5)
  if (is_toa5) {
    if (length(lines) < 4L) {
      stop("TOA5 file has fewer than 4 header lines: ", file, call. = FALSE)
    }
    header_line <- lines[2L]
    units_line <- lines[3L]
    data_lines <- if (length(lines) >= 5L) lines[5L:length(lines)] else character(0)
  } else {
    header_line <- lines[1L]
    units_line <- NULL
    data_lines <- if (length(lines) >= 2L) lines[2L:length(lines)] else character(0)
  }

  if (!nzchar(trimws(header_line))) {
    stop("Header line is empty in file: ", file, call. = FALSE)
  }

  delim <- format$delimiter
  if (is.null(delim) || !nzchar(delim) || identical(delim, "auto")) {
    candidates <- c(",", ";", "\t")
    counts <- vapply(candidates, function(d) {
      m <- gregexpr(d, header_line, fixed = TRUE)[[1L]]
      if (m[1L] == -1L) 0L else length(m)
    }, integer(1))
    delim <- candidates[which.max(counts)]
  }

  na_vals <- c("", "NA", "NAN", "NaN", "-9999")
  hdr_df <- utils::read.csv(
    text = header_line,
    sep = delim,
    header = FALSE,
    colClasses = "character",
    quote = "\"",
    strip.white = TRUE,
    na.strings = na_vals,
    check.names = FALSE
  )
  header <- trimws(unlist(hdr_df[1L, , drop = FALSE], use.names = FALSE))
  header[is.na(header)] <- ""

  units_vec <- NULL
  if (!is.null(units_line)) {
    if (nzchar(trimws(units_line))) {
      units_df <- utils::read.csv(
        text = units_line,
        sep = delim,
        header = FALSE,
        colClasses = "character",
        quote = "\"",
        strip.white = TRUE,
        na.strings = na_vals,
        check.names = FALSE
      )
      units_vec <- trimws(unlist(units_df[1L, , drop = FALSE], use.names = FALSE))
    } else {
      units_vec <- rep(NA_character_, length(header))
    }
  }

  if (length(data_lines) == 0L || !any(nzchar(trimws(data_lines)))) {
    cols <- lapply(seq_along(header), function(i) character(0))
    names(cols) <- header
    df <- as.data.frame(cols, stringsAsFactors = FALSE, check.names = FALSE)
  } else {
    df <- utils::read.csv(
      text = data_lines,
      sep = delim,
      header = FALSE,
      colClasses = "character",
      quote = "\"",
      strip.white = TRUE,
      na.strings = na_vals,
      check.names = FALSE
    )
    if (ncol(df) < length(header)) {
      for (k in seq.int(ncol(df) + 1L, length(header))) {
        df[[k]] <- rep(NA_character_, nrow(df))
      }
    } else if (ncol(df) > length(header)) {
      header <- c(header, rep("", ncol(df) - length(header)))
    }
  }

  while (ncol(df) > 0L) {
    last <- ncol(df)
    hdr_empty <- is.na(header[last]) || !nzchar(header[last])
    if (hdr_empty && all(is.na(df[[last]]))) {
      df <- df[, -last, drop = FALSE]
      header <- header[-last]
    } else {
      break
    }
  }

  names(df) <- header

  if (nrow(df) > 0L && ncol(df) > 0L) {
    all_na <- Reduce(`&`, lapply(df, is.na))
    if (any(all_na)) {
      df <- df[!all_na, , drop = FALSE]
      rownames(df) <- NULL
    }
  }

  if (!is.null(units_vec)) {
    if (length(units_vec) < length(header)) {
      units_vec <- c(
        units_vec,
        rep(NA_character_, length(header) - length(units_vec))
      )
    }
    units_vec <- units_vec[seq_len(length(header))]
    names(units_vec) <- header
    attr(df, "units") <- units_vec
  }

  df
}

#' Parse character timestamps with automatic date-order detection
#'
#' @param x Character vector of timestamps.
#' @param tz Time zone passed to `as.POSIXct()` or `lubridate::parse_date_time()`.
#' @param format Optional explicit `strptime` format string.
#' @return A `POSIXct` vector.
#' @keywords internal
#' @noRd
parse_datetime_auto <- function(x, tz = "UTC", format = NULL) {
  x <- as.character(x)
  if (length(x) == 0L) {
    return(as.POSIXct(character(0), tz = tz))
  }

  if (!is.null(format)) {
    res <- as.POSIXct(x, format = format, tz = tz)
  } else {
    non_na <- trimws(x[!is.na(x)])
    non_na <- non_na[nzchar(non_na)]
    date_part <- sub("[[:space:]].*$", "", non_na)
    has_sep <- grepl("[/-]", date_part)
    sample_dates <- utils::head(date_part[has_sep], 500L)
    dmy_like <- sample_dates[grepl(
      "^[0-9]{1,2}[/-][0-9]{1,2}[/-][0-9]{2,4}$",
      sample_dates
    )]

    day_first <- TRUE
    if (length(dmy_like) > 0L) {
      parts <- strsplit(dmy_like, "[/-]")
      f1 <- as.integer(vapply(parts, `[`, character(1), 1L))
      f2 <- as.integer(vapply(parts, `[`, character(1), 2L))
      if (any(f1 > 12L, na.rm = TRUE)) {
        day_first <- TRUE
      } else if (any(f2 > 12L, na.rm = TRUE)) {
        day_first <- FALSE
      } else {
        day_first <- TRUE
      }
    }

    orders <- c(
      "Ymd HMS", "Ymd HM", "Ymd",
      if (day_first) {
        c("dmY HMS", "dmY HM", "dmY")
      } else {
        c("mdY HMS", "mdY HM", "mdY")
      }
    )
    res <- lubridate::parse_date_time(x, orders = orders, tz = tz, quiet = TRUE)
    if (!inherits(res, "POSIXct")) {
      res <- as.POSIXct(res, tz = tz)
    }
  }

  non_missing <- !is.na(x) & nzchar(trimws(x))
  n_input <- sum(non_missing)
  if (n_input > 0L) {
    n_failed <- sum(non_missing & is.na(res))
    if (n_failed / n_input > 0.01) {
      warning(
        sprintf(
          "Failed to parse %d of %d datetime values (%.1f%%).",
          n_failed, n_input, 100 * n_failed / n_input
        ),
        call. = FALSE
      )
    }
  }

  res
}

#' Read weather data
#'
#' Reads meteorological data from a delimited station file or Campbell TOA5
#' export, standardising column names and units.
#'
#' Two built-in presets are provided:
#' * `"generic_weather"`: reads a delimited weather station CSV and matches
#'   column names by pattern.
#' * `"implexx_toa5_weather"`: reads the weather columns of an Edaphic/Implexx
#'   Campbell TOA5 file.
#'
#' Use `col_map` to override or supply column mappings as a named character
#' vector (`target = "file column"`). Supported targets are `datetime`,
#' `air_temp_c` (deg C), `relative_humidity` (%), `pressure_kpa` (kPa),
#' `vpd_kpa`, `wind_speed_m_s`, `solar_w_m2`, and `rain_mm`.
#'
#' Ambiguous `d/m/Y` dates are interpreted as day-first by default. Timestamps
#' are read in `tz` (the logger's clock) and can be aligned afterwards with
#' `apply_clock_offset()`.
#'
#' @param file Path to the weather data file.
#' @param preset Name of an import preset (default `"generic_weather"`).
#' @param col_map Optional named character vector mapping target names to
#'   column names in `file`.
#' @param tz Time zone of the logger clock (default `"UTC"`).
#' @param datetime_format Optional `strptime` format string for parsing
#'   timestamps.
#' @return A `tibble` ordered by `datetime`, with `datetime` first followed by
#'   the mapped weather columns. Attributes `"column_mapping"` and
#'   `"sapfluxr_call"` are attached.
#' @seealso [apply_clock_offset()], [sapflow()], [list_presets()]
#' @export
#' @examples
#' f <- tempfile(fileext = ".csv")
#' writeLines(
#'   c(
#'     "Date_Time,Air Temperature_C,Relative Humidity_%",
#'     "2/08/2024 13:40,16.9,50.6",
#'     "2/08/2024 13:50,15.9,55.1"
#'   ),
#'   f
#' )
#' read_weather(f)
read_weather <- function(
  file,
  preset = "generic_weather",
  col_map = NULL,
  tz = "UTC",
  datetime_format = NULL
) {
  p <- load_import_preset(preset)
  tab <- read_logger_table(file, p$format %||% list())

  cm <- detect_columns(names(tab), p$columns, p$ignore %||% character())
  if (!is.null(col_map)) {
    if (!is.character(col_map) || is.null(names(col_map)) ||
        any(!nzchar(names(col_map)))) {
      stop(
        "`col_map` must be a named character vector (target = \"file column\").",
        call. = FALSE
      )
    }
    missing_cols <- setdiff(stats::na.omit(unname(col_map)), names(tab))
    if (length(missing_cols) > 0L) {
      stop(
        "Column(s) in `col_map` not found in file: ",
        paste(missing_cols, collapse = ", "),
        ". Available columns: ",
        paste(names(tab), collapse = ", "),
        call. = FALSE
      )
    }
    cm[names(col_map)] <- unname(col_map)
  }

  cm_used <- cm[!is.na(cm)]
  avail_str <- paste(names(tab), collapse = ", ")
  if (!("datetime" %in% names(cm_used))) {
    stop(
      "Could not identify a `datetime` column. Available columns: ",
      avail_str,
      call. = FALSE
    )
  }
  weather_req <- c("air_temp_c", "relative_humidity", "vpd_kpa")
  if (!any(weather_req %in% names(cm_used))) {
    stop(
      "Could not identify any of air_temp_c, relative_humidity, or vpd_kpa. ",
      "Available columns: ", avail_str,
      call. = FALSE
    )
  }

  out <- map_columns(tab, cm_used)
  out$datetime <- parse_datetime_auto(
    out$datetime,
    tz = tz,
    format = datetime_format
  )
  other_cols <- setdiff(names(out), "datetime")
  for (col in other_cols) {
    out[[col]] <- suppressWarnings(as.numeric(out[[col]]))
  }
  out <- out[!is.na(out$datetime), , drop = FALSE]

  if ("pressure_kpa" %in% names(out)) {
    med_p <- stats::median(out$pressure_kpa, na.rm = TRUE)
    if (is.finite(med_p)) {
      if (med_p > 2000) {
        out$pressure_kpa <- out$pressure_kpa / 1000
      } else if (med_p > 200) {
        out$pressure_kpa <- out$pressure_kpa / 10
      }
    }
  }

  if ("relative_humidity" %in% names(out)) {
    rh_vals <- out$relative_humidity
    if (any(!is.na(rh_vals))) {
      max_rh <- max(rh_vals, na.rm = TRUE)
      if (is.finite(max_rh) && max_rh <= 1.5) {
        out$relative_humidity <- rh_vals * 100
      }
    }
  }

  std_cols <- c(
    "datetime", "air_temp_c", "relative_humidity", "pressure_kpa",
    "vpd_kpa", "wind_speed_m_s", "solar_w_m2", "rain_mm"
  )
  extra_cols <- setdiff(names(out), std_cols)
  col_order <- c(intersect(std_cols, names(out)), extra_cols)
  out <- out[order(out$datetime), col_order, drop = FALSE]

  res <- tibble::as_tibble(out)
  attr(res, "column_mapping") <- cm_used
  attr(res, "sapfluxr_call") <- reader_call(
    "read_weather",
    list(
      file = file,
      preset = preset,
      col_map = col_map,
      tz = tz,
      datetime_format = datetime_format
    )
  )
  res
}

#' Read dendrometer or soil moisture series
#'
#' Reads auxiliary time series such as dendrometer or soil moisture records into
#' a long `tibble`.
#'
#' TOMST logger files (combined or raw) are recognised automatically when
#' `preset = "auto"` and `col_map = NULL`. Use `preset = "implexx_toa5_soil"` to
#' read the soil columns of an Edaphic Campbell TOA5 file, or map columns from
#' any other delimited file using `col_map`.
#'
#' Files may hold several series (for example one per tree) identified by the
#' `series` column. Values are kept as logged (`unit` is `NA` when unknown)
#' unless `scale` converts them. TOMST dendrometers log whole-number counts of
#' about 0.27 um (an 8 890 um span), so their records are converted to
#' micrometres (`unit = "um"`) by default, and a count of 0 or -200 (not
#' recording, no sensor) is read as missing. The conversion leaves out
#' TOMST's fixed offset: every later step works on changes.
#'
#' @param file Path to the series data file.
#' @param variable Variable type: `"dendrometer"` or `"soil_moisture"`.
#' @param preset Name of an import preset, or `"auto"` (default) to detect
#'   TOMST files and otherwise fall back to `"generic_series"`.
#' @param col_map Optional named character vector mapping target names
#'   (`datetime`, `value`, `series`, `temperature`) to column names in `file`.
#' @param series Optional character vector of series identifiers to retain.
#' @param tz Time zone of the logger clock (default `"UTC"`).
#' @param datetime_format Optional `strptime` format string for parsing
#'   timestamps.
#' @param scale Optional number to multiply the logged values by, for example
#'   the micrometres per count of a dendrometer. `NULL` (default) converts
#'   TOMST dendrometer counts to micrometres (`8890 / 32721` um per count) and
#'   leaves other files as logged. With a `scale`, a dendrometer's unit is
#'   recorded as `"um"`.
#' @return A long `tibble` with columns `datetime`, `series`, `variable`,
#'   `value`, and `unit`, ordered by `series` then `datetime`, with attributes
#'   `"column_mapping"` (when mapped via preset/`col_map`), `"default_clock"`
#'   (`"UTC"` for TOMST files, whose loggers record UTC, otherwise `"local"`)
#'   and `"sapfluxr_call"`.
#' @seealso [clean_dendro()], [apply_clock_offset()], [sapflow()]
#' @export
#' @examples
#' f <- tempfile(fileext = ".csv")
#' writeLines(
#'   c(
#'     "Tree,date,value",
#'     "e2,2024-07-11 15:30:00,10.2",
#'     "e2,2024-07-11 15:45:00,10.3"
#'   ),
#'   f
#' )
#' read_series(f, preset = "generic_series")
read_series <- function(
  file,
  variable = c("dendrometer", "soil_moisture"),
  preset = "auto",
  col_map = NULL,
  series = NULL,
  tz = "UTC",
  datetime_format = NULL,
  scale = NULL
) {
  variable <- match.arg(variable)
  if (!is.null(scale) && (!is.numeric(scale) || length(scale) != 1L ||
                          !is.finite(scale) || scale <= 0)) {
    stop("`scale` must be a single positive number.", call. = FALSE)
  }

  if (!is.character(file) || length(file) != 1L || is.na(file) || !nzchar(file)) {
    stop("`file` must be a single non-empty file path.", call. = FALSE)
  }
  if (!file.exists(file)) {
    stop("File not found: ", file, call. = FALSE)
  }

  use_tomst <- FALSE
  fmt <- NA_character_
  if (identical(preset, "auto") && is.null(col_map)) {
    fmt <- detect_logger_series_format(file)
    if (!is.na(fmt) && fmt %in% c("tomst_combined", "tomst_raw")) {
      use_tomst <- TRUE
    }
  }

  cm_used <- NULL
  if (use_tomst) {
    raw <- read_logger_series(
      file, variable, fmt, NULL, NULL, NULL, NULL, NULL
    )
    n_rows <- nrow(raw)
    out <- tibble::tibble(
      datetime = raw$datetime,
      series = as.character(raw$series),
      variable = rep(variable, n_rows),
      value = raw$value_raw,
      unit = rep(NA_character_, n_rows)
    )
  } else {
    preset_name <- if (identical(preset, "auto")) "generic_series" else preset
    p <- load_import_preset(preset_name)
    tab <- read_logger_table(file, p$format %||% list())

    cm <- detect_columns(names(tab), p$columns, p$ignore %||% character())
    if (!is.null(col_map)) {
      if (!is.character(col_map) || is.null(names(col_map)) ||
          any(!nzchar(names(col_map)))) {
        stop(
          "`col_map` must be a named character vector (target = \"file column\").",
          call. = FALSE
        )
      }
      missing_cols <- setdiff(stats::na.omit(unname(col_map)), names(tab))
      if (length(missing_cols) > 0L) {
        stop(
          "Column(s) in `col_map` not found in file: ",
          paste(missing_cols, collapse = ", "),
          ". Available columns: ",
          paste(names(tab), collapse = ", "),
          call. = FALSE
        )
      }
      cm[names(col_map)] <- unname(col_map)
    }

    cm_used <- cm[!is.na(cm)]
    avail_str <- paste(names(tab), collapse = ", ")
    missing_req <- setdiff(c("datetime", "value"), names(cm_used))
    if (length(missing_req) > 0L) {
      stop(
        "Could not identify required column(s): ",
        paste(missing_req, collapse = ", "),
        ". Available columns: ", avail_str,
        call. = FALSE
      )
    }

    mapped <- map_columns(tab, cm_used)
    n_rows <- nrow(mapped)
    dt <- parse_datetime_auto(
      mapped$datetime,
      tz = tz,
      format = datetime_format
    )
    val <- suppressWarnings(as.numeric(mapped$value))
    if ("series" %in% names(mapped)) {
      ser <- as.character(mapped$series)
    } else {
      default_ser <- p$series %||% tools::file_path_sans_ext(basename(file))
      ser <- rep(as.character(default_ser), n_rows)
    }
    var_val <- p$variable %||% variable
    unit_val <- if (is.list(p$units) && !is.null(p$units$value)) {
      as.character(p$units$value)
    } else {
      NA_character_
    }

    out <- tibble::tibble(
      datetime = dt,
      series = ser,
      variable = rep(as.character(var_val), n_rows),
      value = val,
      unit = rep(unit_val, n_rows)
    )
  }

  if (!is.null(series)) {
    keep <- out$series %in% series
    if (!any(keep)) {
      avail_ser <- sort(unique(out$series[!is.na(out$series)]))
      stop(
        "None of the requested `series` were found: ",
        paste(series, collapse = ", "),
        ". Available series: ",
        paste(avail_ser, collapse = ", "),
        call. = FALSE
      )
    }
    out <- out[keep, , drop = FALSE]
  }

  out <- out[!is.na(out$datetime), , drop = FALSE]
  out <- out[order(out$series, out$datetime), , drop = FALSE]

  # TOMST dendrometers: counts of 0 (not recording) or -200 (no sensor) are
  # missing, and counts become micrometres unless another scale is given.
  tomst_dendro <- identical(variable, "dendrometer") &&
    (use_tomst || identical(preset, "tomst_dendro_long"))
  if (tomst_dendro) out$value[out$value %in% c(0, -200)] <- NA_real_
  used_scale <- scale %||% if (tomst_dendro) tomst_um_per_count() else 1
  if (used_scale != 1) out$value <- out$value * used_scale
  if (identical(variable, "dendrometer") && (tomst_dendro || !is.null(scale))) {
    out$unit <- rep("um", nrow(out))
  }

  if (!is.null(cm_used)) {
    attr(out, "column_mapping") <- cm_used
  }
  attr(out, "default_clock") <-
    if (use_tomst || identical(preset, "tomst_dendro_long")) "UTC" else "local"
  attr(out, "sapfluxr_call") <- reader_call(
    "read_series",
    list(
      file = file,
      variable = variable,
      preset = preset,
      col_map = col_map,
      series = series,
      tz = tz,
      datetime_format = datetime_format,
      scale = scale
    )
  )
  out
}

#' Micrometres per count of a TOMST dendrometer
#'
#' The TOMST DR26 spans 8 890 um over counts 1 279 to 34 000.
#'
#' @return Numeric scalar.
#' @keywords internal
#' @noRd
tomst_um_per_count <- function() {
  8890 / (34000 - 1279)
}

#' Read raw heat pulse temperature traces
#'
#' Reads raw thermistor temperature traces from ICT International sap flow
#' loggers or any generic delimited temperature file.
#'
#' ICT International formats (SFM1 text, Sap Flow Tool CSV, and the SFM binary
#' `.bin` files Sap Flow Tool opens) are recognised automatically when
#' `col_map = NULL`. The older SFM1 text layout, with `"Rdg"` blocks, can't be
#' read; if Sap Flow Tool opens the record, export it from there as CSV. Any other CSV of
#' temperatures can be read by supplying `col_map` naming `datetime`, `do`,
#' `di`, `uo`, `ui` (outer and inner downstream and upstream thermistors, in
#' degrees C) and optionally `pulse_id`. Without `pulse_id`, individual pulses
#' are separated at time gaps in the record.
#'
#' Input files must contain raw temperatures, never temperature ratios.
#'
#' The whole file is returned. If it holds more than one deployment (a long
#' gap, or blocks from another logger in a `.bin` file), list them with
#' [find_deployments()] and keep one with [select_deployment()].
#'
#' A record saved as several files (for example `SFM1B70P_part1.bin`,
#' `SFM1B70P_part2.bin`, ...) is read as one when `file` gives all of them;
#' [find_file_parts()] lists the parts of a split file. Reading one part on
#' its own gives a message when its other parts are in the same folder. The
#' files must be of the same format and from the same logger. Their pulses are
#' put in time order and numbered through, a pulse found in more than one file
#' is kept once, and `diagnostics$source_file` and `metadata$files` record
#' which file each pulse came from.
#'
#' @param file Path to the heat pulse temperature file, or the paths of the
#'   parts of a record split across several files. Files may be compressed
#'   (gzip, bzip2 or xz, for example `.txt.gz`).
#' @param format File format for ICT International files, or `"auto"` (default)
#'   for automatic detection. Ignored when `col_map` is provided.
#' @param col_map Optional named character vector mapping `datetime`, `do`,
#'   `di`, `uo`, `ui`, and optionally `pulse_id` to column names in `file`.
#' @param tz Time zone of the logger clock (default `"UTC"`). Timestamps are
#'   kept as the logger's wall-clock times, labelled with this zone; align
#'   them afterwards with `apply_clock_offset()`.
#' @param datetime_format Optional `strptime` format string for generic CSV
#'   imports.
#' @return An object of class `"heat_pulse_data"` containing `measurements`,
#'   `diagnostics`, and `metadata`, with attribute `"sapfluxr_call"`.
#' @seealso [read_velocity()], [find_file_parts()], [find_deployments()],
#'   [apply_clock_offset()], [sapflow()]
#' @export
#' @examples
#' f <- tempfile(fileext = ".csv")
#' writeLines(
#'   c(
#'     "time,OD,ID,OU,IU",
#'     "2024-08-02 12:00:00,20.1,20.0,20.1,20.0",
#'     "2024-08-02 12:00:01,20.4,20.3,20.2,20.1",
#'     "2024-08-02 12:00:02,20.8,20.6,20.3,20.2",
#'     "2024-08-02 12:30:00,20.2,20.1,20.2,20.1",
#'     "2024-08-02 12:30:01,20.5,20.4,20.3,20.2",
#'     "2024-08-02 12:30:02,20.9,20.7,20.4,20.3"
#'   ),
#'   f
#' )
#' read_heat_pulse(
#'   f,
#'   col_map = c(datetime = "time", do = "OD", di = "ID", uo = "OU", ui = "IU")
#' )
read_heat_pulse <- function(
  file,
  format = "auto",
  col_map = NULL,
  tz = "UTC",
  datetime_format = NULL
) {
  call_obj <- reader_call(
    "read_heat_pulse",
    list(
      file = file,
      format = format,
      col_map = col_map,
      tz = tz,
      datetime_format = datetime_format
    )
  )

  if (!is.character(file) || length(file) < 1L || anyNA(file) || any(!nzchar(file))) {
    stop("`file` must be a non-empty character vector of file paths.", call. = FALSE)
  }

  if (length(file) > 1L) {
    gaps <- missing_part_numbers(parse_file_parts(file))
    for (nm in names(gaps)) {
      warning(
        sprintf("Part(s) %s of '%s' not found.", format_part_numbers(gaps[[nm]]), nm),
        call. = FALSE
      )
    }

    parts <- lapply(file, function(f) {
      suppressMessages(
        read_heat_pulse(
          f,
          format = format,
          col_map = col_map,
          tz = tz,
          datetime_format = datetime_format
        )
      )
    })
    result <- combine_heat_pulse_files(parts, file)
    attr(result, "sapfluxr_call") <- call_obj
    return(result)
  }

  part_info <- parse_file_parts(file)
  if (!is.na(part_info$key) && file.exists(file) && !dir.exists(file)) {
    sib <- suppressWarnings(find_file_parts(file))
    if (length(sib) > 1L) {
      message(sprintf(
        paste0("'%s' is part %d of a split file; %d parts are in its folder. ",
               "Read them together with read_heat_pulse(find_file_parts(file))."),
        basename(file), part_info$part, length(sib)
      ))
    }
  }

  if (is.null(col_map)) {
    fmt_arg <- if (identical(format, "auto")) NULL else format
    hp <- suppressMessages(
      read_heat_pulse_data(file, format = fmt_arg, show_progress = FALSE)
    )
    # The ICT parsers return the logger's wall-clock times in the session
    # zone; relabel them as `tz` without shifting the clock.
    for (part in c("measurements", "diagnostics")) {
      if (is.data.frame(hp[[part]])) {
        is_time <- vapply(hp[[part]], inherits, logical(1), what = "POSIXct")
        for (col in names(hp[[part]])[is_time]) {
          hp[[part]][[col]] <- lubridate::force_tz(hp[[part]][[col]], tzone = tz)
        }
      }
    }
    attr(hp, "sapfluxr_call") <- call_obj
    return(hp)
  }

  if (!is.character(col_map) || is.null(names(col_map)) ||
      any(!nzchar(names(col_map)))) {
    stop(
      "`col_map` must be a named character vector (target = \"file column\").",
      call. = FALSE
    )
  }

  tab <- read_logger_table(file, list(delimiter = "auto"))
  cm <- col_map[!is.na(col_map)]

  req_targets <- c("datetime", "do", "di", "uo", "ui")
  missing_targets <- setdiff(req_targets, names(cm))
  if (length(missing_targets) > 0L) {
    stop(
      "`col_map` is missing required target(s): ",
      paste(missing_targets, collapse = ", "),
      ". Available columns: ",
      paste(names(tab), collapse = ", "),
      call. = FALSE
    )
  }

  allowed <- c(req_targets, "pulse_id")
  cm <- cm[intersect(names(cm), allowed)]
  missing_cols <- setdiff(unname(cm), names(tab))
  if (length(missing_cols) > 0L) {
    stop(
      "Column(s) in `col_map` not found in file: ",
      paste(missing_cols, collapse = ", "),
      ". Available columns: ",
      paste(names(tab), collapse = ", "),
      call. = FALSE
    )
  }

  mapped <- map_columns(tab, cm)
  mapped$datetime <- parse_datetime_auto(
    mapped$datetime,
    tz = tz,
    format = datetime_format
  )
  for (col in c("do", "di", "uo", "ui")) {
    mapped[[col]] <- suppressWarnings(as.numeric(mapped[[col]]))
  }
  mapped <- mapped[!is.na(mapped$datetime), , drop = FALSE]

  if ("pulse_id" %in% names(mapped)) {
    pid_num <- suppressWarnings(as.integer(mapped$pulse_id))
    if (all(!is.na(pid_num) | is.na(mapped$pulse_id))) {
      mapped$pulse_id <- pid_num
    } else {
      mapped$pulse_id <- as.integer(
        factor(mapped$pulse_id, levels = unique(mapped$pulse_id))
      )
    }
    mapped <- mapped[order(mapped$pulse_id, mapped$datetime), , drop = FALSE]
  } else {
    mapped <- mapped[order(mapped$datetime), , drop = FALSE]
    n_rows <- nrow(mapped)
    if (n_rows == 0L) {
      mapped$pulse_id <- integer(0)
    } else if (n_rows == 1L) {
      mapped$pulse_id <- 1L
    } else {
      diffs <- as.numeric(diff(mapped$datetime), units = "secs")
      pos_diffs <- diffs[diffs > 0]
      dt <- if (length(pos_diffs) > 0L) stats::median(pos_diffs) else 1
      gap <- c(FALSE, diffs > max(10 * dt, 30))
      mapped$pulse_id <- cumsum(gap) + 1L
    }
  }

  meas <- tibble::tibble(
    datetime = mapped$datetime,
    pulse_id = mapped$pulse_id,
    do = mapped$do,
    di = mapped$di,
    uo = mapped$uo,
    ui = mapped$ui
  )

  first_idx <- !duplicated(meas$pulse_id)
  diag_df <- data.frame(
    pulse_id = meas$pulse_id[first_idx],
    datetime = meas$datetime[first_idx],
    stringsAsFactors = FALSE
  )

  res <- structure(
    list(
      measurements = meas,
      diagnostics = diag_df,
      metadata = list(format = "generic_csv", file = file)
    ),
    class = c("heat_pulse_data", "list")
  )
  attr(res, "sapfluxr_call") <- call_obj
  res
}

# ---------------------------------------------------------------------------
# Velocities calculated by a logger (drafted by agy from a spec, reviewed)
# ---------------------------------------------------------------------------

#' Read velocities calculated by a logger
#'
#' Reads heat pulse velocity or temperature-ratio files where the logger has
#' already computed velocities or ratios from the heat pulse traces. Because no
#' raw temperature traces are present in these files, processing in
#' \pkg{sapfluxr} starts after the velocity calculation step.
#'
#' Three logger formats are supported:
#' \itemize{
#'   \item \strong{ICT SFM1 summary files} (`preset = "ict_sfm1"`): the logger's
#'     uncorrected heat pulse velocities, temperature ratios, pre-pulse
#'     temperatures and quality flags, with each row's `logger_serial`. The
#'     whole file is returned; split it into deployments with
#'     [find_deployments()] and [select_deployment()].
#'   \item \strong{Implexx / Edaphic TOA5 files} (`preset = "implexx_toa5"`):
#'     Campbell Scientific TOA5 files with per-probe alpha, beta, and Tmax
#'     columns (`Alpha_Outer_<probe>`, etc.). Heat pulse velocities are computed
#'     for HRM and, where peak-time columns exist, Cohen and Kluitenberg Tmax
#'     methods.
#'   \item \strong{Generic delimited files} (`preset = "generic_velocity"` or a
#'     custom YAML preset): CSV, semicolon-, or tab-delimited tables in either
#'     wide layout (`vh_outer`/`vh_inner` or `ratio_outer`/`ratio_inner`) or
#'     long layout (`vh`/`temp_ratio` with optional `sensor_position`).
#' }
#'
#' Logger-corrected outputs (such as ICT "Corrected" columns, or Implexx `SFD_*`
#' and `TotalSapFlow_*` columns) are never imported because \pkg{sapfluxr}
#' applies its own probe-spacing, wound, and sapwood-area corrections
#' downstream.
#'
#' Velocities keep the thermal diffusivity the logger used until
#' [calc_velocity()] recalculates them from the temperature ratios with the
#' tree's own. The first step after [sapflow()] warns when the two differ by
#' more than 1%.
#'
#' In \pkg{sapfluxr}, one velocity tibble represents a single tree or probe
#' (one Implexx probe letter, or one value of the mapped `tree` column in a
#' generic file). When a file contains several, `read_velocity()` returns a
#' named list of tibbles, one per unit, unless `select` narrows the result to a
#' single unit. Deployments over time (a logger moved or restarted) are not
#' split here: use [find_deployments()] and [select_deployment()] on the
#' tibble.
#'
#' @param file Character string giving the path to the logger velocity file.
#' @param preset Character string naming an import preset (`"auto"`,
#'   `"ict_sfm1"`, `"implexx_toa5"`, `"generic_velocity"`) or a path to a custom
#'   YAML preset file. Defaults to `"auto"`, which detects the format from the
#'   file header (or uses the generic reader when `col_map` is supplied).
#' @param col_map Optional named character vector mapping target column names
#'   (e.g. `c(datetime = "time", vh_outer = "v_out")`) to column headers in
#'   `file`. Overrides automatic column detection.
#' @param ratio_type Optional character string specifying whether temperature
#'   ratios in the file are `"linear"` (`dTd / dTu`) or `"log"`
#'   (`ln(dTd / dTu)`). When `NULL`, uses the preset default (`"log"` for
#'   Implexx TOA5, `"linear"` for generic files). Ratios are always stored as
#'   linear values in the returned `temp_ratio` column.
#' @param method Character string giving the heat pulse velocity method to
#'   assign when a generic file does not contain a method column. Defaults to
#'   `"HRM"`.
#' @param tz Character string specifying the Olson time zone (e.g. `"UTC"`,
#'   `"Etc/GMT-8"`, `"Australia/Perth"`) used to label timestamps. Defaults to
#'   `"UTC"`.
#' @param datetime_format Optional character string (or vector) of `strptime`
#'   format(s) for parsing timestamps, overriding automatic detection and any
#'   preset format.
#' @param select Optional character vector of unit identifiers (probe letters
#'   or `tree` values) to extract from a multi-unit file.
#' @param k Optional single positive numeric thermal diffusivity of green wood
#'   in cm^2/s. Used to compute heat pulse velocities from temperature ratios in
#'   Implexx (default `0.0025` cm^2/s) and generic ratio-only files (required
#'   when no velocity column is mapped). Not used for ICT SFM1 files.
#' @param probe_spacing Optional single positive numeric distance between the
#'   heater and temperature probes in cm. Used alongside `k` to calculate
#'   velocities from ratios in Implexx (default `0.8` cm) and generic ratio-only
#'   files. Not used for ICT SFM1 files.
#' @param heat_pulse_duration Optional single positive numeric heat pulse
#'   duration in s. Used for Kluitenberg Tmax (`"Tmax_Klu"`) velocity
#'   calculations in Implexx files (default `3` s).
#'
#' @return A single [tibble::tibble()] when the file (after applying `select`)
#'   contains one unit, or a named list of tibbles (named by unit identifier in
#'   file order) when multiple units are present. Each tibble contains columns
#'   `datetime`, `pulse_id`, `method`, `sensor_position`, `vh_raw_cm_hr`,
#'   `quality_flag`, and `flag_reason`, followed by any populated diagnostic
#'   columns (`temp_ratio`, `beta`, `prepulse_temp_c`, `tm_down_sec`,
#'   `logger_serial`). Each
#'   tibble carries `"sapfluxr_call"`, `"sapfluxr_device"`, and (for Implexx and
#'   generic files) `"column_mapping"` attributes.
#'
#' @seealso [sapflow()], [calc_velocity()], [find_deployments()]
#'
#' @examples
#' tmp <- tempfile(fileext = ".csv")
#' writeLines(c(
#'   "time,vh_outer,vh_inner",
#'   "2025-01-15 08:00:00,4.2,3.1",
#'   "2025-01-15 08:30:00,6.5,4.8",
#'   "2025-01-15 09:00:00,9.1,6.7"
#' ), tmp)
#' vh <- read_velocity(tmp, tz = "Etc/GMT-8")
#' sf <- sapflow(
#'   velocity = vh,
#'   probe = "symmetrical",
#'   site = list(latitude = -31.95, longitude = 115.86, tz = "Etc/GMT-8")
#' )
#' unlink(tmp)
#'
#' @export
read_velocity <- function(file, preset = "auto", col_map = NULL, ratio_type = NULL,
                          method = "HRM", tz = "UTC", datetime_format = NULL,
                          select = NULL, k = NULL, probe_spacing = NULL,
                          heat_pulse_duration = NULL) {
  call_args <- list(
    file = file,
    preset = preset,
    col_map = col_map,
    ratio_type = ratio_type,
    method = method,
    tz = tz,
    datetime_format = datetime_format,
    select = select,
    k = k,
    probe_spacing = probe_spacing,
    heat_pulse_duration = heat_pulse_duration
  )

  if (!is.character(file) || length(file) != 1L || is.na(file) || !nzchar(file)) {
    stop("`file` must be a single non-empty file path.", call. = FALSE)
  }
  if (!file.exists(file)) {
    stop("File not found: ", file, call. = FALSE)
  }
  if (!is.character(preset) || length(preset) != 1L || is.na(preset) || !nzchar(preset)) {
    stop("`preset` must be a single non-empty string.", call. = FALSE)
  }
  if (!is.null(col_map)) {
    if (!is.character(col_map) || is.null(names(col_map)) ||
        any(is.na(names(col_map)) | !nzchar(names(col_map)))) {
      stop(
        "`col_map` must be a named character vector (target = \"file column\").",
        call. = FALSE
      )
    }
  }
  if (!is.null(ratio_type)) {
    if (!is.character(ratio_type) || length(ratio_type) != 1L ||
        is.na(ratio_type) || !(ratio_type %in% c("linear", "log"))) {
      stop("`ratio_type` must be NULL, \"linear\", or \"log\".", call. = FALSE)
    }
  }
  if (!is.character(method) || length(method) != 1L || is.na(method) || !nzchar(method)) {
    stop("`method` must be a single non-empty string.", call. = FALSE)
  }
  if (method %in% c("HRMXa", "HRMXb")) {
    stop("Methods HRMXa and HRMXb are not supported in this release.", call. = FALSE)
  }
  if (!is.character(tz) || length(tz) != 1L || is.na(tz) || !nzchar(tz)) {
    stop("`tz` must be a single non-empty string.", call. = FALSE)
  }
  if (!is.null(datetime_format)) {
    if (!is.character(datetime_format) || length(datetime_format) == 0L ||
        any(is.na(datetime_format) | !nzchar(datetime_format))) {
      stop("`datetime_format` must be NULL or a non-empty character vector.", call. = FALSE)
    }
  }
  if (!is.null(select)) {
    if (!is.character(select) || length(select) == 0L || any(is.na(select))) {
      stop("`select` must be NULL or a non-empty character vector of unit IDs.", call. = FALSE)
    }
  }
  validate_positive_scalar(k, "k")
  validate_positive_scalar(probe_spacing, "probe_spacing")
  validate_positive_scalar(heat_pulse_duration, "heat_pulse_duration")

  if (identical(preset, "auto")) {
    if (!is.null(col_map)) {
      preset_name <- "generic_velocity"
    } else {
      preset_name <- detect_velocity_preset(file)
    }
    p <- load_import_preset(preset_name)
  } else {
    p <- load_import_preset(preset)
  }

  is_sfm1 <- identical(p$name, "ict_sfm1")
  is_implexx <- isTRUE(p$format$toa5) &&
    !is.null(p$format$probe_suffix) &&
    nzchar(p$format$probe_suffix)

  if (is_sfm1) {
    units <- read_velocity_sfm1(
      file = file,
      tz = tz,
      k = k,
      probe_spacing = probe_spacing
    )
  } else if (is_implexx) {
    units <- read_velocity_implexx(
      file = file,
      p = p,
      col_map = col_map,
      ratio_type = ratio_type,
      tz = tz,
      datetime_format = datetime_format,
      k = k,
      probe_spacing = probe_spacing,
      heat_pulse_duration = heat_pulse_duration
    )
  } else {
    units <- read_velocity_generic(
      file = file,
      p = p,
      preset_arg = preset,
      col_map = col_map,
      ratio_type = ratio_type,
      method = method,
      tz = tz,
      datetime_format = datetime_format,
      k = k,
      probe_spacing = probe_spacing,
      heat_pulse_duration = heat_pulse_duration
    )
  }

  velocity_units_result(units, call_args)
}

#' Validate an optional positive finite scalar numeric argument
#'
#' @keywords internal
#' @noRd
validate_positive_scalar <- function(val, name) {
  if (!is.null(val)) {
    if (!is.numeric(val) || length(val) != 1L || !is.finite(val) || val <= 0) {
      stop("`", name, "` must be a single positive finite number.", call. = FALSE)
    }
  }
  invisible(NULL)
}

#' Detect the import preset for a velocity file
#'
#' @keywords internal
#' @noRd
detect_velocity_preset <- function(file) {
  if (identical(detect_vh_summary_format(file), "ict_sfm1_summary")) {
    return("ict_sfm1")
  }
  lines <- readLines(file, n = 2L, warn = FALSE)
  if (length(lines) >= 2L) {
    line1 <- sub("^\ufeff", "", lines[1L])
    if (grepl('^"?TOA5', line1)) {
      tokens <- trimws(strsplit(lines[2L], "[,;\t]")[[1L]])
      if (any(grepl('^"?alpha_(outer|inner)_[a-z]"?$', tokens, ignore.case = TRUE))) {
        return("implexx_toa5")
      }
    }
  }
  "generic_velocity"
}

#' Construct a standardised data frame of velocity records
#'
#' @keywords internal
#' @noRd
velocity_rows <- function(datetime, pulse_id = NA_integer_, method,
                          sensor_position, vh, flag, reason, ...) {
  n <- length(datetime)
  if (length(pulse_id) == 1L) pulse_id <- rep(pulse_id, n)
  if (length(method) == 1L) method <- rep(method, n)
  if (length(sensor_position) == 1L) sensor_position <- rep(sensor_position, n)
  if (length(flag) == 1L) flag <- rep(flag, n)
  if (length(reason) == 1L) reason <- rep(reason, n)

  flag <- as.character(flag)
  reason <- as.character(reason)
  flag[is.na(flag)] <- "ERROR"
  reason[is.na(reason)] <- ""
  reason[flag == "OK"] <- ""

  df <- data.frame(
    datetime = datetime,
    pulse_id = as.integer(pulse_id),
    method = as.character(method),
    sensor_position = as.character(sensor_position),
    vh_raw_cm_hr = as.numeric(vh),
    quality_flag = flag,
    flag_reason = reason,
    stringsAsFactors = FALSE
  )

  extras <- list(...)
  if (length(extras) > 0L) {
    for (nm in names(extras)) {
      val <- extras[[nm]]
      if (!is.null(val)) {
        if (length(val) == 1L) val <- rep(val, n)
        df[[nm]] <- as.numeric(val)
      }
    }
  }

  df
}

#' Order velocity rows, assign integer pulse IDs, and attach unit attributes
#'
#' @keywords internal
#' @noRd
finish_velocity_unit <- function(rows, device, mapping = NULL, call = NULL,
                                 method_order = NULL, raw_pulse_id = NULL) {
  if (!is.null(raw_pulse_id)) {
    pid_chr <- trimws(as.character(raw_pulse_id))
    missing_pid <- is.na(pid_chr) | !nzchar(pid_chr)
    pid_key <- ifelse(
      missing_pid,
      paste0("__dt_", as.numeric(rows$datetime)),
      pid_chr
    )
    time_ord <- order(as.numeric(rows$datetime))
    pid_levels <- unique(pid_key[time_ord])
    rows$pulse_id <- as.integer(match(pid_key, pid_levels))
  } else {
    ts_num <- as.numeric(rows$datetime)
    dt_levels <- sort(unique(ts_num))
    rows$pulse_id <- as.integer(match(ts_num, dt_levels))
  }

  if (is.null(method_order)) {
    method_order <- unique(rows$method)
  }
  m_ord <- match(rows$method, method_order, nomatch = length(method_order) + 1L)
  s_ord <- match(rows$sensor_position, c("outer", "inner"), nomatch = 3L)

  ord <- order(rows$pulse_id, m_ord, s_ord)
  rows <- rows[ord, , drop = FALSE]

  core_cols <- c(
    "datetime", "pulse_id", "method", "sensor_position",
    "vh_raw_cm_hr", "quality_flag", "flag_reason"
  )
  diag_cols <- c("temp_ratio", "beta", "prepulse_temp_c", "tm_down_sec", "logger_serial")
  keep_diag <- diag_cols[vapply(
    diag_cols,
    function(col) col %in% names(rows) && any(!is.na(rows[[col]])),
    logical(1L)
  )]

  out <- tibble::as_tibble(rows[, c(core_cols, keep_diag), drop = FALSE])
  attr(out, "sapfluxr_device") <- device
  if (!is.null(mapping)) {
    attr(out, "column_mapping") <- mapping
  }
  if (!is.null(call)) {
    attr(out, "sapfluxr_call") <- call
  }
  out
}

#' Filter units by `select`, attach `sapfluxr_call`, and unbox single-unit results
#'
#' @keywords internal
#' @noRd
velocity_units_result <- function(units, call_args) {
  n_total <- length(units)
  multi_unit <- n_total > 1L

  if (!is.null(call_args$select)) {
    sel <- as.character(call_args$select)
    avail <- names(units)
    if (is.null(avail)) {
      avail_valid <- character(0L)
    } else {
      avail_valid <- avail[!is.na(avail) & nzchar(avail)]
    }
    found <- intersect(avail_valid, sel)
    missing_units <- setdiff(sel, avail_valid)

    if (length(found) == 0L) {
      avail_str <- if (length(avail_valid) > 0L) {
        paste(avail_valid, collapse = ", ")
      } else {
        "(none)"
      }
      stop(
        "None of the requested units were found: ",
        paste(sel, collapse = ", "),
        ". Available units: ", avail_str, ".",
        call. = FALSE
      )
    }
    if (length(missing_units) > 0L) {
      warning(
        "Requested unit(s) not found and skipped: ",
        paste(missing_units, collapse = ", "),
        ". Available units: ", paste(avail_valid, collapse = ", "), ".",
        call. = FALSE
      )
    }
    units <- units[found]
  }

  u_names <- names(units)
  for (i in seq_along(units)) {
    u_args <- call_args
    if (multi_unit && !is.null(u_names) && !is.na(u_names[i]) && nzchar(u_names[i])) {
      u_args$select <- u_names[i]
    }
    attr(units[[i]], "sapfluxr_call") <- reader_call("read_velocity", u_args)
  }

  if (length(units) == 1L) {
    return(units[[1L]])
  }
  units
}

#' Map legacy ICT SFM1 quality flags to standardised flag and reason columns
#'
#' @keywords internal
#' @noRd
map_sfm1_flags <- function(raw_flags) {
  raw_chr <- as.character(raw_flags)
  n <- length(raw_chr)
  flag <- rep("WARNING", n)
  reason <- tolower(ifelse(is.na(raw_chr) | !nzchar(raw_chr), "unknown", raw_chr))

  is_ok <- !is.na(raw_chr) & raw_chr == "OK"
  flag[is_ok] <- "OK"
  reason[is_ok] <- ""

  is_suspect <- !is.na(raw_chr) & raw_chr == "DATA_SUSPECT"
  flag[is_suspect] <- "SUSPECT"
  reason[is_suspect] <- "off_schedule_pulse"

  is_extreme <- !is.na(raw_chr) & raw_chr == "CALC_EXTREME"
  flag[is_extreme] <- "ERROR"
  reason[is_extreme] <- "logger_floor_value"

  is_illogical <- !is.na(raw_chr) & raw_chr == "DATA_ILLOGICAL"
  flag[is_illogical] <- "ERROR"
  reason[is_illogical] <- "thermistor_out_of_range"

  is_failed <- !is.na(raw_chr) & raw_chr == "CALC_FAILED"
  flag[is_failed] <- "ERROR"
  reason[is_failed] <- "logger_calc_failed"

  list(flag = flag, reason = reason)
}

#' Read an ICT SFM1 summary velocity file into one tibble
#'
#' The whole file is returned, whatever deployments it holds. Each row keeps
#' its logger's serial in `logger_serial`, and the device attribute keeps the
#' settings of every header section in `sections`, so that
#' [select_deployment()] can give each deployment the k and wound coefficient
#' its logger used.
#'
#' @keywords internal
#' @noRd
read_velocity_sfm1 <- function(file, tz = "UTC", k = NULL, probe_spacing = NULL) {
  if (!is.null(k) || !is.null(probe_spacing)) {
    warning(
      "`k` and `probe_spacing` are not used for ICT SFM1 files: ",
      "the logger's velocities are kept. Use calc_velocity(k = ) on ",
      "the sapflow object to recalculate.",
      call. = FALSE
    )
  }

  v <- suppressMessages(read_vh_summary(file, timezone = tz, verbose = FALSE))
  if (!is.data.frame(v) || nrow(v) == 0L) {
    stop("No velocity records found in ICT SFM1 file: ", file, call. = FALSE)
  }
  src_rec <- attr(v, "source_records")
  sections <- sfm1_sections(attr(v, "source_metadata"), src_rec)
  v <- v[!is.na(v$datetime), , drop = FALSE]

  mapped_flags <- map_sfm1_flags(v$quality_flag)
  rows <- velocity_rows(
    datetime = v$datetime,
    method = "HRM",
    sensor_position = tolower(trimws(as.character(v$sensor_position))),
    vh = v$Vh_cm_hr_raw,
    flag = mapped_flags$flag,
    reason = mapped_flags$reason,
    temp_ratio = v$temp_ratio,
    prepulse_temp_c = v$prepulse_temp_c
  )
  serial <- trimws(as.character(src_rec$serial_number[match(v$pulse_id, src_rec$pulse_id)]))
  rows$logger_serial <- ifelse(is.na(serial) | !nzchar(serial), NA_character_, serial)

  # Until a deployment is chosen, the settings are those of the first section.
  first <- sections[1L, , drop = FALSE]
  device <- list(
    source = "ict_sfm1",
    unit = NULL,
    serial_number = first$serial_number,
    instrument_name = first$instrument_name,
    comment = first$comment,
    k = first$k,
    probe_spacing = 0.5,
    heat_pulse_duration = NULL,
    ratio_type = "linear",
    probe = NULL,
    wound_coefficient = first$wound_coefficient,
    vs_factor = first$vs_factor,
    pulse_energy_j = first$pulse_energy_j,
    sections = sections
  )

  list(sfm1 = finish_velocity_unit(
    rows = rows,
    device = device,
    mapping = NULL,
    method_order = "HRM"
  ))
}

#' Logger settings of each header section of an ICT SFM1 file
#'
#' @param meta The `source_metadata` attribute from `read_vh_summary()`: one
#'   list of header fields per section.
#' @param rec The `source_records` attribute: one row per pulse with its
#'   `section` and `datetime`.
#' @return Data frame, one row per section in order of its first record:
#'   `section`, `serial_number`, `instrument_name`, `comment`, `k` (the
#'   logger's thermal diffusivity, 0.0025 cm^2/s when the header has none),
#'   `wound_coefficient`, `vs_factor`, `pulse_energy_j`, `start` and `end`.
#' @keywords internal
#' @noRd
sfm1_sections <- function(meta, rec) {
  first_value <- function(m, field) {
    v <- if (is.list(m)) m[[field]] else NULL
    if (is.null(v) || length(v) == 0L) NA else v[[1L]]
  }
  chr <- function(m, field) {
    v <- trimws(as.character(first_value(m, field)))
    if (is.na(v) || !nzchar(v)) NA_character_ else v
  }
  num <- function(m, field) suppressWarnings(as.numeric(first_value(m, field)))

  ids <- sort(unique(rec$section))
  rows <- lapply(ids, function(s) {
    m <- tryCatch(meta[[s]], error = function(e) NULL)
    times <- rec$datetime[!is.na(rec$section) & rec$section == s]
    logger_k <- num(m, "thermal_diffusivity")
    data.frame(
      section = s,
      serial_number = chr(m, "serial_number"),
      instrument_name = chr(m, "instrument_name"),
      comment = chr(m, "comment"),
      k = if (is.na(logger_k)) 0.0025 else logger_k,
      wound_coefficient = num(m, "wounding_coefficient"),
      vs_factor = num(m, "vs_factor"),
      pulse_energy_j = num(m, "pulse_energy_j"),
      start = min(times),
      end = max(times),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  out <- out[order(out$start, out$section), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Parse Campbell Scientific TOA5 first-line logger metadata
#'
#' @keywords internal
#' @noRd
parse_toa5_header_info <- function(file) {
  na_info <- list(
    station_name = NA_character_,
    logger_model = NA_character_,
    logger_serial = NA_character_,
    program = NA_character_
  )
  line1 <- readLines(file, n = 1L, warn = FALSE)
  if (length(line1) == 0L || !nzchar(trimws(line1))) {
    return(na_info)
  }
  line1 <- sub("^\ufeff", "", line1)
  fields <- tryCatch(
    utils::read.csv(
      text = line1,
      header = FALSE,
      colClasses = "character",
      stringsAsFactors = FALSE
    ),
    error = function(e) NULL
  )
  if (is.null(fields) || ncol(fields) == 0L) {
    return(na_info)
  }
  get_field <- function(idx) {
    if (ncol(fields) >= idx) {
      val <- trimws(as.character(fields[[idx]][1L]))
      if (is.na(val) || !nzchar(val)) NA_character_ else val
    } else {
      NA_character_
    }
  }
  list(
    station_name = get_field(2L),
    logger_model = get_field(3L),
    logger_serial = get_field(4L),
    program = get_field(6L)
  )
}

#' Read Implexx / Edaphic TOA5 velocity file into per-probe tibbles
#'
#' @keywords internal
#' @noRd
read_velocity_implexx <- function(file, p, col_map = NULL, ratio_type = NULL,
                                  tz = "UTC", datetime_format = NULL,
                                  k = NULL, probe_spacing = NULL,
                                  heat_pulse_duration = NULL) {
  tab <- read_logger_table(
    file,
    list(toa5 = TRUE, delimiter = p$format$delimiter %||% ",")
  )
  toa5_info <- parse_toa5_header_info(file)

  if (!is.null(col_map)) {
    missing_cols <- setdiff(stats::na.omit(unname(col_map)), names(tab))
    if (length(missing_cols) > 0L) {
      stop(
        "Column(s) in `col_map` not found in file: ",
        paste(missing_cols, collapse = ", "),
        ". Available columns: ",
        paste(names(tab), collapse = ", "),
        call. = FALSE
      )
    }
  }

  orig_names <- names(tab)
  norm_names <- normalise_header(orig_names)
  alpha_pats <- c(p$columns$temp_ratio_outer, p$columns$temp_ratio_inner)
  suffix_rx <- p$format$probe_suffix

  is_alpha <- rep(FALSE, length(norm_names))
  for (pat in alpha_pats) {
    is_alpha <- is_alpha | grepl(pat, norm_names)
  }
  alpha_norm <- norm_names[is_alpha]
  has_suffix <- grepl(suffix_rx, alpha_norm)
  matches <- regmatches(
    alpha_norm[has_suffix],
    regexec(suffix_rx, alpha_norm[has_suffix])
  )
  probe_ids <- unique(vapply(
    matches,
    function(x) if (length(x) >= 2L) x[2L] else NA_character_,
    character(1L)
  ))
  probe_ids <- probe_ids[!is.na(probe_ids) & nzchar(probe_ids)]

  if (length(probe_ids) == 0L) {
    stop("No Implexx probe columns (Alpha_Outer_<probe>) found in ", file, ".", call. = FALSE)
  }

  k_val <- k %||% p$device$k
  x_val <- probe_spacing %||% p$device$probe_spacing
  t0_val <- heat_pulse_duration %||% p$device$heat_pulse_duration
  rt <- ratio_type %||% p$ratio_type %||% "log"
  ignore_pats <- p$ignore %||% character()

  ts_map <- detect_columns(orig_names, p$columns["timestamp"], ignore_pats)
  ts_col <- unname(ts_map["timestamp"])
  if (!is.null(col_map) && "timestamp" %in% names(col_map)) {
    ts_col <- unname(col_map["timestamp"])
  }
  if (is.na(ts_col) || !(ts_col %in% orig_names)) {
    stop(
      "Could not identify a timestamp column in Implexx file. Available columns: ",
      paste(orig_names, collapse = ", "),
      call. = FALSE
    )
  }

  dt_fmt <- datetime_format %||% p$format$datetime$format
  dt_all <- parse_datetime_auto(tab[[ts_col]], tz = tz, format = dt_fmt)
  valid_dt <- !is.na(dt_all)
  tab_valid <- tab[valid_dt, , drop = FALSE]
  dt <- dt_all[valid_dt]
  if (length(dt) == 0L) {
    stop("No valid timestamps found in ", file, ".", call. = FALSE)
  }

  probe_patterns <- p$columns[setdiff(names(p$columns), "timestamp")]
  methods_to_run <- p$methods %||% c("HRM", "Tmax_Coh", "Tmax_Klu")
  sensors <- c("outer", "inner")

  units <- vector("list", length(probe_ids))
  names(units) <- probe_ids

  for (i in seq_along(probe_ids)) {
    id <- probe_ids[i]
    sub_header <- orig_names[endsWith(norm_names, paste0("_", id))]
    cm_probe <- detect_columns(sub_header, probe_patterns, ignore_pats)
    cm <- c(ts_map, cm_probe)
    if (!is.null(col_map)) {
      cm[names(col_map)] <- unname(col_map)
    }
    cm_used <- cm[!is.na(cm)]

    row_blocks <- list()
    for (meth in methods_to_run) {
      for (s in sensors) {
        if (meth == "HRM") {
          alpha_target <- paste0("temp_ratio_", s)
          if (!(alpha_target %in% names(cm_used))) next
          a <- suppressWarnings(as.numeric(tab_valid[[cm_used[[alpha_target]]]]))
          if (rt == "log") {
            tr <- exp(a)
            vh <- (k_val / x_val) * a * 3600
          } else {
            tr <- a
            vh <- rep(NA_real_, length(a))
            pos <- !is.na(a) & a > 0
            vh[pos] <- (k_val / x_val) * log(a[pos]) * 3600
          }

          flag <- rep("OK", length(a))
          reason <- rep("", length(a))
          no_val <- is.na(a)
          calc_fail <- !no_val & !is.finite(vh)
          flag[no_val] <- "ERROR"
          reason[no_val] <- "logger_no_value"
          flag[calc_fail] <- "ERROR"
          reason[calc_fail] <- "calc_failed"
          vh[!is.finite(vh)] <- NA_real_

          beta_target <- paste0("beta_", s)
          if (beta_target %in% names(cm_used)) {
            beta_val <- suppressWarnings(as.numeric(tab_valid[[cm_used[[beta_target]]]]))
          } else {
            beta_val <- rep(NA_real_, length(a))
          }

          row_blocks[[length(row_blocks) + 1L]] <- velocity_rows(
            datetime = dt,
            method = "HRM",
            sensor_position = s,
            vh = vh,
            flag = flag,
            reason = reason,
            temp_ratio = tr,
            beta = beta_val,
            tm_down_sec = rep(NA_real_, length(a))
          )
        } else if (meth %in% c("Tmax_Coh", "Tmax_Klu")) {
          tm_target <- paste0("tmax_peak_time_sec_", s)
          if (!(tm_target %in% names(cm_used))) next
          tm <- suppressWarnings(as.numeric(tab_valid[[cm_used[[tm_target]]]]))
          if (meth == "Tmax_Coh") {
            vh_tm <- tmax_coh_velocity(tm, k_val, x_val)
          } else {
            if (is.null(t0_val)) {
              stop(
                "`heat_pulse_duration` is required to calculate Tmax_Klu velocities.",
                call. = FALSE
              )
            }
            vh_tm <- tmax_klu_velocity(tm, k_val, x_val, t0_val)
          }

          flag <- rep("OK", length(tm))
          reason <- rep("", length(tm))
          no_val <- is.na(tm)
          no_sol <- !no_val & !is.finite(vh_tm)
          flag[no_val] <- "ERROR"
          reason[no_val] <- "logger_no_value"
          flag[no_sol] <- "ERROR"
          reason[no_sol] <- "tmax_no_solution"
          vh_tm[!is.finite(vh_tm)] <- NA_real_

          row_blocks[[length(row_blocks) + 1L]] <- velocity_rows(
            datetime = dt,
            method = meth,
            sensor_position = s,
            vh = vh_tm,
            flag = flag,
            reason = reason,
            temp_ratio = rep(NA_real_, length(tm)),
            beta = rep(NA_real_, length(tm)),
            tm_down_sec = tm
          )
        }
      }
    }

    if (length(row_blocks) == 0L) {
      stop("No velocity or ratio columns were matched for probe '", id, "'.", call. = FALSE)
    }

    rows <- do.call(rbind, row_blocks)
    device <- list(
      source = p$name %||% "implexx_toa5",
      unit = id,
      k = k_val,
      probe_spacing = x_val,
      heat_pulse_duration = t0_val,
      ratio_type = rt,
      probe = p$probe,
      station_name = toa5_info$station_name,
      logger_model = toa5_info$logger_model,
      logger_serial = toa5_info$logger_serial,
      program = toa5_info$program
    )

    units[[i]] <- finish_velocity_unit(
      rows = rows,
      device = device,
      mapping = cm_used,
      method_order = methods_to_run
    )
  }

  units
}

#' Convert raw temperature ratios to linear dTd/dTu values
#'
#' @keywords internal
#' @noRd
ratio_to_linear <- function(r_raw, ratio_type) {
  r_num <- suppressWarnings(as.numeric(r_raw))
  if (identical(ratio_type, "log")) exp(r_num) else r_num
}

#' Compute heat pulse velocity (cm/hr) from a temperature ratio vector
#'
#' @keywords internal
#' @noRd
ratio_to_vh <- function(r_raw, r_linear, ratio_type, k, probe_spacing) {
  if (identical(ratio_type, "log")) {
    r_num <- suppressWarnings(as.numeric(r_raw))
    vh <- (k / probe_spacing) * r_num * 3600
  } else {
    vh <- rep(NA_real_, length(r_linear))
    pos <- !is.na(r_linear) & r_linear > 0
    vh[pos] <- (k / probe_spacing) * log(r_linear[pos]) * 3600
  }
  vh[!is.finite(vh)] <- NA_real_
  vh
}

#' Read generic delimited velocity file into one or more unit tibbles
#'
#' @keywords internal
#' @noRd
read_velocity_generic <- function(file, p, preset_arg = "generic_velocity",
                                  col_map = NULL, ratio_type = NULL,
                                  method = "HRM", tz = "UTC",
                                  datetime_format = NULL, k = NULL,
                                  probe_spacing = NULL,
                                  heat_pulse_duration = NULL) {
  tab <- read_logger_table(file, p$format %||% list())
  cm <- detect_columns(names(tab), p$columns %||% list(), p$ignore %||% character())

  if (!is.null(col_map)) {
    missing_cols <- setdiff(stats::na.omit(unname(col_map)), names(tab))
    if (length(missing_cols) > 0L) {
      stop(
        "Column(s) in `col_map` not found in file: ",
        paste(missing_cols, collapse = ", "),
        ". Available columns: ",
        paste(names(tab), collapse = ", "),
        call. = FALSE
      )
    }
    cm[names(col_map)] <- unname(col_map)
  }

  cm_used <- cm[!is.na(cm)]
  val_targets <- c("vh", "temp_ratio", "vh_outer", "vh_inner", "ratio_outer", "ratio_inner")
  if (!("datetime" %in% names(cm_used)) || !any(val_targets %in% names(cm_used))) {
    stop(
      "Could not identify a datetime column and at least one velocity or ratio column. ",
      "Available columns: ", paste(names(tab), collapse = ", "),
      call. = FALSE
    )
  }

  wide_targets <- c("vh_outer", "vh_inner", "ratio_outer", "ratio_inner")
  long_only_targets <- c("vh", "temp_ratio", "sensor_position")
  is_wide <- any(wide_targets %in% names(cm_used))
  if (is_wide) {
    dropped <- intersect(long_only_targets, names(cm_used))
    if (length(dropped) > 0L) {
      warning(
        "Wide layout detected; ignoring mapping for: ",
        paste(dropped, collapse = ", "), ".",
        call. = FALSE
      )
      cm_used <- cm_used[setdiff(names(cm_used), dropped)]
    }
  }

  mapped <- map_columns(tab, cm_used)
  dt_fmt <- datetime_format %||% p$format$datetime$format
  dt_all <- parse_datetime_auto(mapped$datetime, tz = tz, format = dt_fmt)
  valid_dt <- !is.na(dt_all)
  mapped <- mapped[valid_dt, , drop = FALSE]
  dt <- dt_all[valid_dt]
  if (nrow(mapped) == 0L) {
    stop("No valid timestamps found in ", file, ".", call. = FALSE)
  }

  if ("method" %in% names(mapped)) {
    meth_vec <- trimws(as.character(mapped$method))
    empty_meth <- is.na(meth_vec) | !nzchar(meth_vec)
    if (any(empty_meth)) {
      meth_vec[empty_meth] <- method
    }
    if (any(meth_vec %in% c("HRMXa", "HRMXb"))) {
      stop("Methods HRMXa and HRMXb are not supported in this release.", call. = FALSE)
    }
  } else {
    meth_vec <- rep(method, nrow(mapped))
  }

  rt <- ratio_type %||% p$ratio_type %||% "linear"
  k_val <- k %||% p$device$k
  x_val <- probe_spacing %||% p$device$probe_spacing
  t0_val <- heat_pulse_duration %||% p$device$heat_pulse_duration

  needs_calc <- if (is_wide) {
    ("ratio_outer" %in% names(mapped) && !("vh_outer" %in% names(mapped))) ||
      ("ratio_inner" %in% names(mapped) && !("vh_inner" %in% names(mapped)))
  } else {
    "temp_ratio" %in% names(mapped) && !("vh" %in% names(mapped))
  }
  if (needs_calc && (is.null(k_val) || is.null(x_val))) {
    stop(
      "Velocities must be calculated from the ratio: give `k` (cm^2/s) and `probe_spacing` (cm).",
      call. = FALSE
    )
  }

  has_tree <- "tree" %in% names(mapped)
  has_pid <- "pulse_id" %in% names(mapped)

  if (has_tree) {
    tree_vec <- trimws(as.character(mapped$tree))
    bad_tree <- is.na(tree_vec) | !nzchar(tree_vec)
    if (any(bad_tree)) {
      warning(
        "Dropping ", sum(bad_tree), " row(s) with missing `tree` identifier.",
        call. = FALSE
      )
      mapped <- mapped[!bad_tree, , drop = FALSE]
      dt <- dt[!bad_tree]
      meth_vec <- meth_vec[!bad_tree]
      tree_vec <- tree_vec[!bad_tree]
      if (nrow(mapped) == 0L) {
        stop("No rows with valid `tree` identifiers found in ", file, ".", call. = FALSE)
      }
    }
    unit_ids <- unique(tree_vec)
  } else {
    tree_vec <- NULL
    unit_ids <- NA_character_
  }

  pid_src <- if (has_pid) as.character(mapped$pulse_id) else NULL

  if (is_wide) {
    blocks <- list()
    block_trees <- list()
    block_pids <- list()
    for (s in c("outer", "inner")) {
      vh_col <- paste0("vh_", s)
      rat_col <- paste0("ratio_", s)
      has_vh_s <- vh_col %in% names(mapped)
      has_rat_s <- rat_col %in% names(mapped)
      if (!has_vh_s && !has_rat_s) next

      tr_s <- if (has_rat_s) {
        ratio_to_linear(mapped[[rat_col]], rt)
      } else {
        rep(NA_real_, nrow(mapped))
      }
      vh_s <- if (has_vh_s) {
        suppressWarnings(as.numeric(mapped[[vh_col]]))
      } else {
        ratio_to_vh(mapped[[rat_col]], tr_s, rt, k_val, x_val)
      }
      tr_s[!(meth_vec %in% c("HRM", "MHR"))] <- NA_real_

      bad_vh <- is.na(vh_s) | !is.finite(vh_s)
      vh_s[bad_vh] <- NA_real_
      flag_s <- ifelse(bad_vh, "ERROR", "OK")
      reason_s <- ifelse(bad_vh, "no_value", "")

      idx <- length(blocks) + 1L
      blocks[[idx]] <- velocity_rows(
        datetime = dt,
        method = meth_vec,
        sensor_position = s,
        vh = vh_s,
        flag = flag_s,
        reason = reason_s,
        temp_ratio = tr_s
      )
      if (has_tree) block_trees[[idx]] <- tree_vec
      if (has_pid) block_pids[[idx]] <- pid_src
    }
    all_rows <- do.call(rbind, blocks)
    all_trees <- if (has_tree) unlist(block_trees, use.names = FALSE) else NULL
    all_pids <- if (has_pid) unlist(block_pids, use.names = FALSE) else NULL
  } else {
    if ("sensor_position" %in% names(mapped)) {
      sp <- tolower(trimws(as.character(mapped$sensor_position)))
      bad_sp <- unique(sp[is.na(sp) | !(sp %in% c("outer", "inner"))])
      if (length(bad_sp) > 0L) {
        stop(
          "Unrecognised `sensor_position` value(s): ",
          paste(bad_sp, collapse = ", "),
          ". Expected \"outer\" or \"inner\".",
          call. = FALSE
        )
      }
    } else {
      sp <- rep("outer", nrow(mapped))
    }

    has_vh <- "vh" %in% names(mapped)
    has_rat <- "temp_ratio" %in% names(mapped)
    tr <- if (has_rat) ratio_to_linear(mapped$temp_ratio, rt) else NULL
    vh <- if (has_vh) {
      suppressWarnings(as.numeric(mapped$vh))
    } else {
      ratio_to_vh(mapped$temp_ratio, tr, rt, k_val, x_val)
    }
    if (!is.null(tr)) {
      tr[!(meth_vec %in% c("HRM", "MHR"))] <- NA_real_
    }

    bad_vh <- is.na(vh) | !is.finite(vh)
    vh[bad_vh] <- NA_real_
    flag <- ifelse(bad_vh, "ERROR", "OK")
    reason <- ifelse(bad_vh, "no_value", "")

    all_rows <- velocity_rows(
      datetime = dt,
      method = meth_vec,
      sensor_position = sp,
      vh = vh,
      flag = flag,
      reason = reason,
      temp_ratio = tr
    )
    all_trees <- tree_vec
    all_pids <- pid_src
  }

  units <- vector("list", length(unit_ids))
  if (has_tree) {
    names(units) <- unit_ids
  }

  for (i in seq_along(unit_ids)) {
    uid <- unit_ids[i]
    if (has_tree) {
      keep <- all_trees == uid
      u_rows <- all_rows[keep, , drop = FALSE]
      u_pids <- if (has_pid) all_pids[keep] else NULL
    } else {
      u_rows <- all_rows
      u_pids <- all_pids
    }

    device <- list(
      source = p$name %||% preset_arg,
      unit = uid,
      k = k_val,
      probe_spacing = x_val,
      heat_pulse_duration = t0_val,
      ratio_type = rt,
      probe = p$probe
    )

    units[[i]] <- finish_velocity_unit(
      rows = u_rows,
      device = device,
      mapping = cm_used,
      raw_pulse_id = u_pids
    )
  }

  units
}
