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
#' `series` column. Value units are kept as logged (`unit` is `NA` when unknown)
#' because zero-flow detection uses relative change.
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
#' @return A long `tibble` with columns `datetime`, `series`, `variable`,
#'   `value`, and `unit`, ordered by `series` then `datetime`, with attributes
#'   `"column_mapping"` (when mapped via preset/`col_map`) and `"sapfluxr_call"`.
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
  datetime_format = NULL
) {
  variable <- match.arg(variable)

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

  if (!is.null(cm_used)) {
    attr(out, "column_mapping") <- cm_used
  }
  attr(out, "sapfluxr_call") <- reader_call(
    "read_series",
    list(
      file = file,
      variable = variable,
      preset = preset,
      col_map = col_map,
      series = series,
      tz = tz,
      datetime_format = datetime_format
    )
  )
  out
}

#' Read raw heat pulse temperature traces
#'
#' Reads raw thermistor temperature traces from ICT International sap flow
#' loggers or any generic delimited temperature file.
#'
#' ICT International formats (SFM1 current and legacy text, Sap Flow Tool CSV)
#' are recognised automatically when `col_map = NULL`. Any other CSV of
#' temperatures can be read by supplying `col_map` naming `datetime`, `do`,
#' `di`, `uo`, `ui` (outer and inner downstream and upstream thermistors, in
#' degrees C) and optionally `pulse_id`. Without `pulse_id`, individual pulses
#' are separated at time gaps in the record.
#'
#' Input files must contain raw temperatures, never temperature ratios.
#'
#' @param file Path to the heat pulse temperature file.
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
