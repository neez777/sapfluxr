# Import of simple logger time series: dendrometers and soil moisture probes.
#
# These files hold one or more series of (datetime, value, optional
# temperature). TOMST loggers (a common dendrometer and soil probe) are
# recognised directly; anything else can be mapped column by column. Values
# stay in the logger's raw units.

#' Read dendrometer data
#'
#' Reads stem-diameter (dendrometer) logger files into a tidy long table with
#' one row per reading and a `series` column, so one file can hold several
#' trees or sensors. Values are in the logger's raw units.
#'
#' Supported layouts, chosen with `format = "auto"` by looking at the file:
#' \describe{
#'   \item{`"tomst_combined"`}{Several TOMST downloads combined in one CSV: a
#'     quoted header with a series column first (for example `Tree`), then
#'     `V1` to `V10` (index, UTC time as `YYYY.MM.DD HH:MM`, flag, three
#'     temperatures, reading, ...). The reading is `V7` and the first
#'     temperature `V4`.}
#'   \item{`"tomst_raw"`}{A single TOMST download: semicolon-separated, no
#'     header, decimal commas, same column order.}
#'   \item{`"csv"`}{Any CSV; name the columns with `datetime_col`,
#'     `value_col`, and optionally `series_col` and `temperature_col`.}
#' }
#'
#' TOMST loggers record UTC, so `default_clock` is `"UTC"`; for other files it
#' is `"local"`. Use [apply_clock_offset()] to move the series to the analysis
#' time zone. The TOMST value -200 means "no sensor" and becomes `NA`.
#'
#' @param file_path Path to the file.
#' @param format `"auto"` (default), `"tomst_combined"`, `"tomst_raw"` or
#'   `"csv"`.
#' @param datetime_col,value_col,series_col,temperature_col Column names for
#'   `format = "csv"`. The datetime column and, where the name says so, the
#'   value and temperature columns are detected when left `NULL`.
#' @param series_name Name for the series when the file does not carry one.
#'
#' @return A tibble of class `logger_series` with columns `datetime`,
#'   `series`, `value_raw` and `temp_c`, and attributes `variable`, `units`
#'   (`"raw"`), `default_clock`, `format` and `source_file`.
#'
#' @examples
#' \dontrun{
#' dendro <- read_dendrometer_data("all_dendro.csv")
#' summarise_logger_series(dendro)
#' tree <- select_series(dendro, "e2")
#' }
#'
#' @seealso [read_soil_moisture_data()], [summarise_logger_series()],
#'   [select_series()], [apply_clock_offset()]
#' @keywords internal
#' @noRd
read_dendrometer_data <- function(file_path,
                                  format = c("auto", "tomst_combined", "tomst_raw", "csv"),
                                  datetime_col = NULL, value_col = NULL,
                                  series_col = NULL, temperature_col = NULL,
                                  series_name = NULL) {
  read_logger_series(file_path, "dendrometer", match.arg(format), datetime_col,
                     value_col, series_col, temperature_col, series_name)
}

#' Read soil moisture data
#'
#' Reads soil moisture logger files into the same tidy table as
#' [read_dendrometer_data()]. Values stay in the logger's raw units; no
#' calibration to volumetric water content is applied. Soil moisture analysis
#' is planned future work.
#'
#' @inheritParams read_dendrometer_data
#'
#' @return A `logger_series` tibble; see [read_dendrometer_data()].
#'
#' @seealso [read_dendrometer_data()], [summarise_logger_series()]
#' @keywords internal
#' @noRd
read_soil_moisture_data <- function(file_path,
                                    format = c("auto", "tomst_combined", "tomst_raw", "csv"),
                                    datetime_col = NULL, value_col = NULL,
                                    series_col = NULL, temperature_col = NULL,
                                    series_name = NULL) {
  read_logger_series(file_path, "soil_moisture", match.arg(format), datetime_col,
                     value_col, series_col, temperature_col, series_name)
}

#' Detect the layout of a logger time-series file
#' @keywords internal
#' @noRd
detect_logger_series_format <- function(file_path) {
  first <- tryCatch(readLines(file_path, n = 1L, warn = FALSE), error = function(e) character(0))
  if (length(first) == 0L) return(NA_character_)
  if (grepl("V2", first, fixed = TRUE) && grepl("V7", first, fixed = TRUE)) {
    return("tomst_combined")
  }
  if (grepl("^[0-9]+;[0-9]{4}[.][0-9]{2}[.][0-9]{2} [0-9]{2}:[0-9]{2}", first)) {
    return("tomst_raw")
  }
  "csv"
}

#' Shared reader behind the dendrometer and soil moisture importers
#' @keywords internal
#' @noRd
read_logger_series <- function(file_path, variable, format, datetime_col, value_col,
                               series_col, temperature_col, series_name) {
  if (!is.character(file_path) || length(file_path) != 1L || !file.exists(file_path)) {
    stop("File not found: ", paste(file_path, collapse = ", "), call. = FALSE)
  }
  if (identical(format, "auto")) format <- detect_logger_series_format(file_path)
  if (is.na(format)) stop("The file is empty: ", basename(file_path), call. = FALSE)

  parsed <- switch(format,
    tomst_combined = parse_tomst_combined(file_path),
    tomst_raw = parse_tomst_raw(file_path, series_name),
    csv = parse_generic_series(file_path, variable, datetime_col, value_col,
                               series_col, temperature_col, series_name),
    stop("Unknown format: ", format, call. = FALSE)
  )
  finish_logger_series(parsed, variable, format, file_path)
}

#' Parse a TOMST combined export (series column, V1 to V10)
#' @keywords internal
#' @noRd
parse_tomst_combined <- function(file_path) {
  raw <- readr::read_csv(file_path, col_types = readr::cols(.default = readr::col_character()),
                         progress = FALSE)
  nms <- names(raw)
  missing_cols <- setdiff(c("V2", "V4", "V7"), nms)
  if (length(missing_cols) > 0L) {
    stop("TOMST file is missing column(s): ", paste(missing_cols, collapse = ", "),
         call. = FALSE)
  }

  # The series label is the leading non-V column (for example "Tree")
  has_series <- !grepl("^V[0-9]+$", nms[1]) && !identical(nms[1], "date")
  series <- if (has_series) raw[[1]] else rep("series", nrow(raw))

  data.frame(
    datetime = parse_tomst_time(raw$V2),
    series = series,
    value_raw = suppressWarnings(as.numeric(raw$V7)),
    temp_c = tomst_temperature(raw$V4),
    stringsAsFactors = FALSE
  )
}

#' Parse a single raw TOMST download (semicolons, no header, decimal commas)
#' @keywords internal
#' @noRd
parse_tomst_raw <- function(file_path, series_name = NULL) {
  raw <- readr::read_delim(
    file_path, delim = ";", col_names = FALSE,
    col_types = readr::cols(.default = readr::col_character()),
    progress = FALSE
  )
  if (ncol(raw) < 7L) stop("A raw TOMST file needs at least 7 columns", call. = FALSE)
  to_num <- function(x) suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE)))

  if (is.null(series_name)) series_name <- tools::file_path_sans_ext(basename(file_path))
  data.frame(
    datetime = parse_tomst_time(raw[[2]]),
    series = series_name,
    value_raw = to_num(raw[[7]]),
    temp_c = tomst_temperature(raw[[4]], decimal_comma = TRUE),
    stringsAsFactors = FALSE
  )
}

#' TOMST times: UTC, "YYYY.MM.DD HH:MM", midnight sometimes without a time
#' @keywords internal
#' @noRd
parse_tomst_time <- function(x) {
  lubridate::parse_date_time(x, orders = c("Y.m.d H:M:S", "Y.m.d H:M", "Y.m.d"),
                             tz = "UTC", quiet = TRUE)
}

#' TOMST temperatures: -200 means "no sensor"
#' @keywords internal
#' @noRd
tomst_temperature <- function(x, decimal_comma = FALSE) {
  if (decimal_comma) x <- sub(",", ".", x, fixed = TRUE)
  v <- suppressWarnings(as.numeric(x))
  v[!is.na(v) & v == -200] <- NA_real_
  v
}

#' Parse a generic CSV with named or detected columns
#' @keywords internal
#' @noRd
parse_generic_series <- function(file_path, variable, datetime_col, value_col,
                                 series_col, temperature_col, series_name) {
  raw <- readr::read_csv(file_path, show_col_types = FALSE, progress = FALSE)
  if (nrow(raw) == 0L) stop("The file is empty: ", basename(file_path), call. = FALSE)
  nms <- names(raw)

  if (is.null(datetime_col)) datetime_col <- detect_datetime_column(raw)
  if (is.null(datetime_col)) {
    stop("Could not detect a datetime column. Please specify datetime_col.", call. = FALSE)
  }

  pattern <- if (identical(variable, "soil_moisture")) {
    "moist|vwc|swc|theta|soil|water"
  } else {
    "dendro|diameter|stem|growth|radius|circumference|displacement"
  }
  if (is.null(value_col)) {
    hit <- nms[grepl(pattern, tolower(nms)) & !grepl("temp", tolower(nms))]
    hit <- setdiff(hit, datetime_col)
    if (length(hit) == 0L) hit <- setdiff(nms[tolower(nms) == "value"], datetime_col)
    if (length(hit) == 0L) {
      stop("Could not detect the value column. Please specify value_col.", call. = FALSE)
    }
    value_col <- hit[1]
  }
  if (is.null(temperature_col)) {
    hit <- setdiff(nms[grepl("temp", tolower(nms))], c(datetime_col, value_col))
    if (length(hit) > 0L) temperature_col <- hit[1]
  }
  for (col in c(datetime_col, value_col, series_col, temperature_col)) {
    if (!col %in% nms) stop("Column '", col, "' not found in the file", call. = FALSE)
  }

  if (is.null(series_name)) series_name <- tools::file_path_sans_ext(basename(file_path))
  data.frame(
    datetime = parse_datetime_column(raw[[datetime_col]]),
    series = if (is.null(series_col)) series_name else as.character(raw[[series_col]]),
    value_raw = suppressWarnings(as.numeric(raw[[value_col]])),
    temp_c = if (is.null(temperature_col)) NA_real_ else suppressWarnings(as.numeric(raw[[temperature_col]])),
    stringsAsFactors = FALSE
  )
}

#' Tidy, order and label a parsed series table
#' @keywords internal
#' @noRd
finish_logger_series <- function(parsed, variable, format, file_path) {
  parsed <- parsed[!is.na(parsed$datetime), , drop = FALSE]
  if (nrow(parsed) == 0L) stop("No valid timestamps found in ", basename(file_path), call. = FALSE)
  parsed <- parsed[order(parsed$series, parsed$datetime), , drop = FALSE]
  parsed <- parsed[!duplicated(parsed[, c("series", "datetime")]), , drop = FALSE]

  out <- tibble::as_tibble(parsed)
  attr(out, "variable") <- variable
  attr(out, "units") <- "raw"
  attr(out, "default_clock") <- if (grepl("^tomst", format)) "UTC" else "local"
  attr(out, "format") <- format
  attr(out, "source_file") <- file_path
  class(out) <- c("logger_series", class(out))
  out
}

#' Summarise the series in a logger time-series table
#'
#' One row per series: its first and last reading, how many readings and how
#' many carry a value, the usual interval, and whether it has temperatures.
#' Use it to decide which series belong to the tree being analysed.
#'
#' @param x A `logger_series` table from [read_dendrometer_data()] or
#'   [read_soil_moisture_data()].
#'
#' @return A data frame with columns `series`, `start`, `end`, `n`, `n_valid`,
#'   `interval_min` and `has_temperature`.
#'
#' @seealso [select_series()]
#' @keywords internal
#' @noRd
summarise_logger_series <- function(x) {
  if (!inherits(x, "logger_series")) {
    stop("x must be a logger_series table from read_dendrometer_data() or read_soil_moisture_data()",
         call. = FALSE)
  }
  rows <- lapply(unique(x$series), function(s) {
    d <- x[x$series == s, , drop = FALSE]
    steps <- as.numeric(diff(sort(d$datetime)), units = "mins")
    steps <- steps[steps > 0]
    data.frame(
      series = s,
      start = min(d$datetime),
      end = max(d$datetime),
      n = nrow(d),
      n_valid = sum(!is.na(d$value_raw)),
      interval_min = if (length(steps)) as.numeric(names(which.max(table(round(steps, 2))))) else NA_real_,
      has_temperature = any(!is.na(d$temp_c)),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' Select series from a logger time-series table
#'
#' Subsets by series name while keeping the `logger_series` class and its
#' attributes (which ordinary row subsetting drops).
#'
#' @param x A `logger_series` table.
#' @param series Character vector of series names (see
#'   [summarise_logger_series()]).
#'
#' @return A `logger_series` table with only the requested series.
#'
#' @seealso [summarise_logger_series()]
#' @keywords internal
#' @noRd
select_series <- function(x, series) {
  if (!inherits(x, "logger_series")) stop("x must be a logger_series table", call. = FALSE)
  series <- unique(as.character(series))
  unknown <- setdiff(series, x$series)
  if (length(series) == 0L || length(unknown) > 0L) {
    stop("Series not found: ", paste(unknown, collapse = ", "),
         ". Available: ", paste(unique(x$series), collapse = ", "), call. = FALSE)
  }
  out <- x[x$series %in% series, , drop = FALSE]
  copy_vh_attributes(x, out)
}
