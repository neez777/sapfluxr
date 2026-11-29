# Weather Data Import and Processing Functions
#
# Functions for importing environmental/weather data and calculating
# vapor pressure deficit (VPD) for sapfluxr analyses.

#' Read and process weather data from CSV files
#'
#' Intelligently imports weather data from CSV files, automatically detecting
#' columns for datetime, air temperature, relative humidity, and atmospheric pressure.
#' The function uses heuristics based on column names and data ranges to identify
#' the appropriate columns.
#'
#' @param file_path Character string. Path to the CSV file containing weather data.
#' @param datetime_col Character string or NULL. Name or index of datetime column.
#'   If NULL (default), function will attempt to auto-detect.
#' @param temp_col Character string or NULL. Name or index of temperature column.
#'   If NULL (default), function will attempt to auto-detect.
#' @param rh_col Character string or NULL. Name or index of relative humidity column.
#'   If NULL (default), function will attempt to auto-detect.
#' @param pressure_col Character string or NULL. Name or index of atmospheric pressure column.
#'   If NULL (default), function will attempt to auto-detect.
#' @param vpd_col Character string or NULL. Name or index of a vapour pressure
#'   deficit column. If NULL (default), a column named like "VPD" or "vapour
#'   pressure deficit" is used when present. When a VPD column is found,
#'   temperature and relative humidity become optional.
#' @param vpd_units Units of the VPD column: `"auto"` (default), `"kPa"`,
#'   `"hPa"` (also millibars) or `"Pa"`. `"auto"` reads the unit from the column
#'   name and otherwise assumes hPa when values exceed 15, since daytime VPD
#'   rarely exceeds 8 kPa.
#' @param confirm Logical. If TRUE and auto-detection is ambiguous, prompts user
#'   for confirmation. Default is TRUE.
#' @param timezone IANA timezone string (e.g., \code{"Australia/Perth"}). When the
#'   weather station records local time but the file carries a UTC-format timestamp,
#'   supply the site timezone here. The datetime column will be re-labelled with
#'   \code{lubridate::force_tz()} — clock values are preserved, only the tz attribute
#'   is corrected. Leave \code{NULL} (default) to keep whatever timezone the parser assigns.
#'
#' @return A tibble with standardised column names:
#'   \item{datetime}{POSIXct datetime}
#'   \item{air_temp_c}{Air temperature in degrees Celsius}
#'   \item{relative_humidity}{Relative humidity as percentage (0-100)}
#'   \item{pressure_kpa}{Atmospheric pressure in kPa (optional)}
#'   \item{vpd_kpa}{Vapour pressure deficit in kPa, only when the file has a
#'     VPD column. Otherwise add it with [calc_vpd()].}
#'
#' @details
#' The function uses the following heuristics for auto-detection:
#' \itemize{
#'   \item Temperature: Values typically < 50degC, column names containing "temp", "air", "ta"
#'   \item Relative Humidity: Values 0-100, column names containing "rh", "humidity", "humid"
#'   \item Pressure: Values around 80-110 kPa, column names containing "pressure", "press", "pa", "kpa"
#'   \item Datetime: Column names containing "date", "time", "datetime", or parseable datetime values
#' }
#'
#' @examples
#' \dontrun{
#' # Automatic column detection
#' weather <- read_weather_data("weather_station.csv")
#'
#' # Manual column specification
#' weather <- read_weather_data(
#'   "weather_station.csv",
#'   datetime_col = "timestamp",
#'   temp_col = "AirTemp",
#'   rh_col = "RH"
#' )
#' }
#'
#' @family weather data functions
#' @export
read_weather_data <- function(file_path,
                              datetime_col = NULL,
                              temp_col = NULL,
                              rh_col = NULL,
                              pressure_col = NULL,
                              confirm = TRUE,
                              timezone = NULL,
                              vpd_col = NULL,
                              vpd_units = c("auto", "kPa", "hPa", "Pa")) {

  vpd_units <- match.arg(vpd_units)

  # Check file exists
  if (!file.exists(file_path)) {
    stop("File not found: ", file_path)
  }

  # Read the CSV file
  raw_data <- readr::read_csv(file_path, show_col_types = FALSE)

  if (nrow(raw_data) == 0) {
    stop("The weather data file is empty")
  }

  # Auto-detect columns if not specified
  if (is.null(datetime_col)) {
    datetime_col <- detect_datetime_column(raw_data)
  }

  # A VPD column is found first and hidden from the other detectors, so a
  # column such as "VPD_kPa" is never mistaken for temperature or pressure.
  if (is.null(vpd_col)) {
    vpd_col <- detect_vpd_column(raw_data)
  }
  searchable <- raw_data[, setdiff(names(raw_data), vpd_col), drop = FALSE]

  if (is.null(temp_col)) {
    temp_col <- detect_temperature_column(searchable)
  }

  if (is.null(rh_col)) {
    rh_col <- detect_humidity_column(searchable)
  }

  if (is.null(pressure_col)) {
    pressure_col <- detect_pressure_column(searchable)
  }

  # Validate detections
  if (is.null(datetime_col)) {
    stop("Could not auto-detect datetime column. Please specify datetime_col parameter.")
  }

  # Temperature and humidity are only needed to calculate VPD, so they are
  # optional when the file already carries it.
  if (is.null(vpd_col)) {
    if (is.null(temp_col)) {
      stop("Could not auto-detect temperature column. Please specify temp_col parameter.")
    }
    if (is.null(rh_col)) {
      stop("Could not auto-detect relative humidity column. Please specify rh_col parameter.")
    }
  }

  # Extract and rename columns
  result <- tibble::tibble(
    datetime = parse_datetime_column(raw_data[[datetime_col]])
  )
  if (!is.null(temp_col)) result$air_temp_c <- as.numeric(raw_data[[temp_col]])
  if (!is.null(rh_col)) result$relative_humidity <- as.numeric(raw_data[[rh_col]])

  # Add pressure if detected
  if (!is.null(pressure_col)) {
    result$pressure_kpa <- as.numeric(raw_data[[pressure_col]])
  }

  # Add VPD if the file has it (always stored in kPa)
  if (!is.null(vpd_col)) {
    result$vpd_kpa <- convert_vpd_to_kpa(raw_data[[vpd_col]], vpd_units, vpd_col)
  }

  # Validate data ranges
  result <- validate_weather_data(result)

  # Add metadata
  attr(result, "source_file") <- file_path
  attr(result, "import_time") <- Sys.time()
  attr(result, "column_mapping") <- list(
    datetime = datetime_col,
    temperature = temp_col,
    humidity = rh_col,
    pressure = pressure_col,
    vpd = vpd_col
  )
  attr(result, "vpd_source") <- if (is.null(vpd_col)) "none" else "file"

  # Re-label datetime timezone if requested (force_tz preserves clock values).
  if (!is.null(timezone) && nzchar(timezone) && inherits(result$datetime, "POSIXct")) {
    result$datetime <- lubridate::force_tz(result$datetime, timezone)
  }

  class(result) <- c("weather_data", class(result))

  return(result)
}


#' Detect a vapour pressure deficit column in weather data
#'
#' Matches column names such as "VPD", "VPD_kPa" and "Vapour Pressure Deficit".
#'
#' @param data A data frame
#' @return Character string of column name, or NULL if not found
#' @keywords internal
detect_vpd_column <- function(data) {
  nms <- names(data)
  low <- tolower(nms)
  hit <- grepl("(^|[^a-z])vpd([^a-z]|$)", low) |
    grepl("vap[ou]*r.?pressure.?deficit", low) |
    grepl("vp.?deficit", low)
  for (i in which(hit)) {
    if (is.numeric(data[[i]]) || !all(is.na(suppressWarnings(as.numeric(data[[i]]))))) {
      return(nms[i])
    }
  }
  NULL
}

#' Convert a VPD column to kPa
#'
#' @param x Numeric (or numeric-like) values.
#' @param units One of "auto", "kPa", "hPa", "Pa".
#' @param col_name Column name, used to read the unit when `units = "auto"`.
#' @return Numeric vector in kPa.
#' @keywords internal
convert_vpd_to_kpa <- function(x, units = "auto", col_name = "") {
  x <- suppressWarnings(as.numeric(x))
  if (identical(units, "auto")) {
    nm <- tolower(col_name)
    units <- if (grepl("kpa", nm)) {
      "kPa"
    } else if (grepl("hpa|mbar|(^|[^a-z])mb([^a-z]|$)", nm)) {
      "hPa"
    } else if (grepl("(^|[^a-z])pa([^a-z]|$)", nm)) {
      "Pa"
    } else if (any(x > 15, na.rm = TRUE)) {
      "hPa"
    } else {
      "kPa"
    }
  }
  switch(units, kPa = x, hPa = x / 10, Pa = x / 1000, x)
}

#' Detect datetime column in weather data
#'
#' @param data A data frame
#' @return Character string of column name, or NULL if not found
#' @keywords internal
detect_datetime_column <- function(data) {
  col_names <- tolower(names(data))

  # Look for common datetime column names
  datetime_patterns <- c("datetime", "date_time", "timestamp", "time", "date")

  for (pattern in datetime_patterns) {
    matches <- grep(pattern, col_names, value = TRUE)
    if (length(matches) > 0) {
      return(names(data)[which(col_names == matches[1])])
    }
  }

  # Try to parse first column as datetime
  first_col <- data[[1]]
  if (is.character(first_col) || is.factor(first_col)) {
    test_parse <- try(lubridate::parse_date_time(first_col[1:min(10, length(first_col))],
                                                  orders = c("dmy HM", "mdy HM", "ymd HM",
                                                            "dmy HMS", "mdy HMS", "ymd HMS")),
                     silent = TRUE)
    if (!inherits(test_parse, "try-error")) {
      return(names(data)[1])
    }
  }

  return(NULL)
}


#' Detect temperature column in weather data
#'
#' @param data A data frame
#' @return Character string of column name, or NULL if not found
#' @keywords internal
detect_temperature_column <- function(data) {
  col_names <- tolower(names(data))

  # Look for temperature keywords
  temp_patterns <- c("temp", "air", "ta", "t_air", "air_temp")

  candidates <- c()
  for (pattern in temp_patterns) {
    matches <- grep(pattern, col_names)
    if (length(matches) > 0) {
      candidates <- c(candidates, matches)
    }
  }

  # If we have candidates, check their data ranges
  if (length(candidates) > 0) {
    for (idx in unique(candidates)) {
      col_data <- as.numeric(data[[idx]])
      col_data <- col_data[!is.na(col_data)]

      # Temperature heuristic: typically -40 to 50degC for environmental data
      if (length(col_data) > 0 &&
          min(col_data, na.rm = TRUE) >= -40 &&
          max(col_data, na.rm = TRUE) <= 50 &&
          mean(col_data, na.rm = TRUE) < 50) {
        return(names(data)[idx])
      }
    }
  }

  # Fallback: look for numeric columns in typical temperature range
  for (i in seq_along(data)) {
    if (is.numeric(data[[i]])) {
      col_data <- data[[i]][!is.na(data[[i]])]
      if (length(col_data) > 0 &&
          min(col_data) >= -40 &&
          max(col_data) <= 50 &&
          mean(col_data) < 50) {
        return(names(data)[i])
      }
    }
  }

  return(NULL)
}


#' Detect relative humidity column in weather data
#'
#' @param data A data frame
#' @return Character string of column name, or NULL if not found
#' @keywords internal
detect_humidity_column <- function(data) {
  col_names <- tolower(names(data))

  # Look for humidity keywords
  rh_patterns <- c("rh", "humidity", "humid", "relative")

  candidates <- c()
  for (pattern in rh_patterns) {
    matches <- grep(pattern, col_names)
    if (length(matches) > 0) {
      candidates <- c(candidates, matches)
    }
  }

  # Check candidates for typical RH range (0-100, allow slight overshoot to ~105%)
  if (length(candidates) > 0) {
    for (idx in unique(candidates)) {
      col_data <- as.numeric(data[[idx]])
      col_data <- col_data[!is.na(col_data)]

      # RH heuristic: 0-105% (allow for measurement overshoot during fog/condensation)
      if (length(col_data) > 0 &&
          min(col_data, na.rm = TRUE) >= 0 &&
          max(col_data, na.rm = TRUE) <= 105) {
        return(names(data)[idx])
      }
    }
  }

  # Fallback: look for numeric columns in 0-100 range
  for (i in seq_along(data)) {
    if (is.numeric(data[[i]])) {
      col_data <- data[[i]][!is.na(data[[i]])]
      if (length(col_data) > 0 &&
          min(col_data) >= 0 &&
          max(col_data) <= 100 &&
          mean(col_data) > 10 &&  # RH rarely stays below 10%
          mean(col_data) < 100) {  # RH rarely at 100% constantly
        # Make sure it's not temperature (would fail the <50 check earlier)
        if (max(col_data) > 50) {  # Likely humidity, not temperature
          return(names(data)[i])
        }
      }
    }
  }

  return(NULL)
}


#' Detect atmospheric pressure column in weather data
#'
#' @param data A data frame
#' @return Character string of column name, or NULL if not found
#' @keywords internal
detect_pressure_column <- function(data) {
  col_names <- tolower(names(data))

  # Look for pressure keywords
  pressure_patterns <- c("pressure", "press", "atm", "kpa", "pa", "bar")

  candidates <- c()
  for (pattern in pressure_patterns) {
    matches <- grep(pattern, col_names)
    if (length(matches) > 0) {
      candidates <- c(candidates, matches)
    }
  }

  # Check candidates for typical pressure range (80-110 kPa)
  if (length(candidates) > 0) {
    for (idx in unique(candidates)) {
      col_data <- as.numeric(data[[idx]])
      col_data <- col_data[!is.na(col_data)]

      # Pressure heuristic: 80-110 kPa (typical atmospheric pressure range)
      if (length(col_data) > 0 &&
          min(col_data, na.rm = TRUE) >= 80 &&
          max(col_data, na.rm = TRUE) <= 110) {
        return(names(data)[idx])
      }
    }
  }

  # Fallback: look for numeric columns in pressure range
  for (i in seq_along(data)) {
    if (is.numeric(data[[i]])) {
      col_data <- data[[i]][!is.na(data[[i]])]
      if (length(col_data) > 0 &&
          min(col_data) >= 80 &&
          max(col_data) <= 110 &&
          sd(col_data, na.rm = TRUE) < 10) {  # Pressure varies less than temp/RH
        return(names(data)[i])
      }
    }
  }

  return(NULL)
}


#' Parse datetime column with multiple format attempts
#'
#' @param datetime_vec Character or factor vector
#' @return POSIXct vector
#' @keywords internal
parse_datetime_column <- function(datetime_vec) {
  # If already parsed (e.g. by readr), return as is
  if (inherits(datetime_vec, "POSIXt")) {
    return(datetime_vec)
  }

  # Try multiple common datetime formats
  formats <- c("dmy HM", "mdy HM", "ymd HM",
               "dmy HMS", "mdy HMS", "ymd HMS",
               "dmy", "mdy", "ymd")

  for (fmt in formats) {
    result <- try(lubridate::parse_date_time(datetime_vec, orders = fmt, quiet = TRUE),
                 silent = TRUE)

    if (!inherits(result, "try-error") && sum(!is.na(result)) > 0.9 * length(result)) {
      return(result)
    }
  }

  stop("Could not parse datetime column. Please check the datetime format.")
}


#' Validate weather data
#'
#' @param data A tibble with weather data
#' @return The input tibble with validation warnings/errors
#' @keywords internal
validate_weather_data <- function(data) {
  issues <- character()

  # Temperature and humidity are absent when the file only carries VPD
  if ("air_temp_c" %in% names(data)) {
    na_temp <- sum(is.na(data$air_temp_c))
    if (na_temp > 0) {
      issues <- c(issues, sprintf("%d missing temperature values", na_temp))
    }

    # Check temperature range
    if (na_temp < nrow(data)) {
      temp_range <- range(data$air_temp_c, na.rm = TRUE)
      if (temp_range[1] < -40 || temp_range[2] > 50) {
        issues <- c(issues, sprintf("Temperature outside expected range: %.1f to %.1fdegC",
                                   temp_range[1], temp_range[2]))
      }
    }
  }

  if ("relative_humidity" %in% names(data)) {
    na_rh <- sum(is.na(data$relative_humidity))
    if (na_rh > 0) {
      issues <- c(issues, sprintf("%d missing relative humidity values", na_rh))
    }

    # Check RH range (allow slight overshoot to 105% for fog/condensation conditions)
    if (na_rh < nrow(data)) {
      rh_range <- range(data$relative_humidity, na.rm = TRUE)
      if (rh_range[1] < 0 || rh_range[2] > 105) {
        issues <- c(issues, sprintf("Relative humidity outside valid range: %.1f to %.1f%%",
                                   rh_range[1], rh_range[2]))
      } else if (rh_range[2] > 100 && rh_range[2] <= 105) {
        issues <- c(issues, sprintf("Relative humidity slightly exceeds 100%% (max: %.1f%%). This can occur during fog or condensation.",
                                   rh_range[2]))
      }
    }
  }

  if ("vpd_kpa" %in% names(data) && any(data$vpd_kpa < 0 | data$vpd_kpa > 15, na.rm = TRUE)) {
    issues <- c(issues, "VPD values outside 0 to 15 kPa; check the VPD units")
  }

  # Check for duplicate timestamps
  if (any(duplicated(data$datetime))) {
    issues <- c(issues, "Duplicate timestamps detected")
  }

  # Check temporal ordering (only if no NAs)
  if (!any(is.na(data$datetime)) && is.unsorted(data$datetime)) {
    issues <- c(issues, "Data is not in chronological order")
  } else if (any(is.na(data$datetime))) {
    issues <- c(issues, sprintf("%d datetime values could not be parsed", sum(is.na(data$datetime))))
  }

  if (length(issues) > 0) {
    warning("Weather data validation issues:\n  ", paste(issues, collapse = "\n  "))
  }

  attr(data, "validation_issues") <- issues

  return(data)
}


#' Calculate vapor pressure deficit (VPD)
#'
#' Calculates vapor pressure deficit from air temperature and relative humidity
#' using the Magnus equation. VPD is the difference between the amount of moisture
#' in the air and how much moisture the air can hold when saturated.
#'
#' @param weather_data A weather_data object from \code{read_weather_data()}, or
#'   a data frame with columns \code{air_temp_c} and \code{relative_humidity}.
#' @param temp_col Character string. Name of temperature column if not using
#'   weather_data object. Default is "air_temp_c".
#' @param rh_col Character string. Name of relative humidity column if not using
#'   weather_data object. Default is "relative_humidity".
#' @param magnus_coef Numeric. Magnus equation coefficient (dimensionless).
#'   Default is 17.27 (Alduchov & Eskridge 1996).
#' @param magnus_base_temp Numeric. Magnus equation base temperature (degC).
#'   Default is 237.7degC (Alduchov & Eskridge 1996).
#' @param return_components Logical. If TRUE, returns saturated vapor pressure
#'   and actual vapor pressure in addition to VPD. Default is FALSE.
#' @param overwrite Logical. If FALSE and the data already has a `vpd_kpa`
#'   column (for example one read from the file), the data are returned
#'   unchanged. Default is TRUE, which recalculates VPD from temperature and
#'   humidity.
#'
#' @return If \code{return_components = FALSE}, returns the input data frame with
#'   an additional column \code{vpd_kpa} (vapor pressure deficit in kPa).
#'   If \code{return_components = TRUE}, also adds columns \code{svp_kpa}
#'   (saturated vapor pressure) and \code{avp_kpa} (actual vapor pressure).
#'
#' @details
#' The Magnus-Tetens equation calculates saturated vapor pressure (SVP) as:
#' \deqn{SVP = e_0 \times \exp\left(\frac{\alpha \times T}{\beta + T}\right)}
#'
#' Where:
#' \itemize{
#'   \item \eqn{e_0} = 0.61078 kPa (reference saturation vapor pressure at 0degC)
#'   \item \eqn{T} = air temperature (degC)
#'   \item \eqn{\alpha} = 17.27 (dimensionless coefficient, \code{magnus_coef})
#'   \item \eqn{\beta} = 237.7degC (base temperature, \code{magnus_base_temp})
#' }
#'
#' Actual vapor pressure (AVP) is calculated from relative humidity:
#' \deqn{AVP = \frac{RH}{100} \times SVP}
#'
#' Vapor pressure deficit is then:
#' \deqn{VPD = SVP - AVP}
#'
#' Default parameters (alpha=17.27, beta=237.7) are appropriate for temperatures
#' between 0-60degC. For sub-zero temperatures, consider adjusting parameters.
#'
#' @references
#' Alduchov, O. A., & Eskridge, R. E. (1996). Improved Magnus form approximation
#' of saturation vapor pressure. Journal of Applied Meteorology, 35(4), 601-609.
#'
#' @examples
#' \dontrun{
#' # Using weather_data object
#' weather <- read_weather_data("weather_station.csv")
#' weather_vpd <- calc_vpd(weather)
#'
#' # Using custom data frame
#' my_data <- data.frame(
#'   temp = c(20, 25, 30),
#'   rh = c(50, 60, 70)
#' )
#' my_data_vpd <- calc_vpd(my_data, temp_col = "temp", rh_col = "rh")
#'
#' # Return all components
#' weather_full <- calc_vpd(weather, return_components = TRUE)
#'
#' # Custom Magnus parameters (for sub-zero temperatures)
#' weather_vpd <- calc_vpd(weather, magnus_coef = 17.5, magnus_base_temp = 240.0)
#' }
#'
#' @family weather data functions
#' @export
calc_vpd <- function(weather_data,
                     temp_col = "air_temp_c",
                     rh_col = "relative_humidity",
                     magnus_coef = 17.27,
                     magnus_base_temp = 237.7,
                     return_components = FALSE,
                     overwrite = TRUE) {

  # A VPD supplied by the file is kept when the caller asks not to overwrite it
  if (!overwrite && is.data.frame(weather_data) && "vpd_kpa" %in% names(weather_data)) {
    return(weather_data)
  }

  # Validate inputs
  if (!is.data.frame(weather_data)) {
    stop("weather_data must be a data frame or weather_data object")
  }

  if (!temp_col %in% names(weather_data)) {
    stop("Temperature column '", temp_col, "' not found in data")
  }

  if (!rh_col %in% names(weather_data)) {
    stop("Relative humidity column '", rh_col, "' not found in data")
  }

  # Extract temperature and humidity
  temp <- weather_data[[temp_col]]
  rh <- weather_data[[rh_col]]

  # Check for valid ranges
  if (any(rh < 0 | rh > 100, na.rm = TRUE)) {
    warning("Some relative humidity values are outside the valid range (0-100%)")
  }

  # Calculate saturated vapor pressure (SVP) using Magnus-Tetens equation
  # SVP = e_0 * exp((alpha * T) / (beta + T))
  # where e_0 = 0.61078 kPa, alpha = magnus_coef, beta = magnus_base_temp
  svp_kpa <- 0.61078 * exp((magnus_coef * temp) / (magnus_base_temp + temp))

  # Calculate actual vapor pressure (AVP)
  avp_kpa <- (rh / 100) * svp_kpa

  # Calculate vapor pressure deficit (VPD)
  vpd_kpa <- svp_kpa - avp_kpa

  # Add to data frame
  result <- weather_data
  result$vpd_kpa <- vpd_kpa

  if (return_components) {
    result$svp_kpa <- svp_kpa
    result$avp_kpa <- avp_kpa
  }

  return(result)
}


#' Print method for weather_data objects
#'
#' @param x A weather_data object
#' @param ... Additional arguments (not used)
#' @export
print.weather_data <- function(x, ...) {
  cat("Weather Data\n")
  cat("============\n\n")

  source_file <- attr(x, "source_file")
  if (!is.null(source_file)) {
    cat("Source file:", basename(source_file), "\n")
  }

  import_time <- attr(x, "import_time")
  if (!is.null(import_time)) {
    cat("Imported:", format(import_time), "\n")
  }

  cat("Records:", nrow(x), "\n")

  if (nrow(x) > 0) {
    cat("Time range:", format(min(x$datetime)), "to", format(max(x$datetime)), "\n")
  }

  cat("\nColumns:", paste(names(x), collapse = ", "), "\n")

  validation_issues <- attr(x, "validation_issues")
  if (!is.null(validation_issues) && length(validation_issues) > 0) {
    cat("\nValidation issues:\n")
    cat(paste("  -", validation_issues, collapse = "\n"), "\n")
  }

  cat("\n")
  NextMethod()
}


# ============================================================================
# SILO Daily Weather Data
# ============================================================================

#' Read SILO daily weather data
#'
#' Imports daily weather data downloaded from the Australian SILO climate
#' database (\url{https://www.longpaddock.qld.gov.au/silo/}). SILO provides
#' gridded daily climate data for all of Australia, including rainfall,
#' temperature, evaporation, radiation, and humidity variables.
#'
#' The function handles the standard SILO CSV export format, which embeds
#' site metadata (elevation, reference, extraction date, dataset) in the
#' \code{metadata} column of the first few data rows.
#'
#' Rolling rainfall accumulations (\code{rain_3d}, \code{rain_7d}) are
#' calculated automatically. These are useful for identifying periods of
#' sustained soil saturation, which affects sap flow baselines.
#'
#' @param file_path Character string. Path to the SILO CSV file.
#' @param start_date Date or character string (YYYY-MM-DD). Optional start date
#'   to subset the data. If NULL (default), all data is returned.
#' @param end_date Date or character string (YYYY-MM-DD). Optional end date
#'   to subset the data. If NULL (default), all data is returned.
#'
#' @return A tibble with class \code{"silo_data"} containing:
#'   \item{date}{Date (Date class)}
#'   \item{daily_rain}{Daily rainfall in mm}
#'   \item{rain_3d}{Rolling 3-day cumulative rainfall (mm)}
#'   \item{rain_7d}{Rolling 7-day cumulative rainfall (mm)}
#'   Plus any additional SILO variables present in the download (e.g.
#'   \code{max_temp}, \code{min_temp}, \code{vp_deficit}, \code{evap_pan},
#'   \code{radiation}, etc.). Source code columns (e.g. \code{daily_rain_source})
#'   are removed.
#'
#'   Site metadata is stored as attributes:
#'   \itemize{
#'     \item \code{latitude}, \code{longitude} - site coordinates
#'     \item \code{elevation} - site elevation (if present in metadata)
#'     \item \code{silo_dataset} - SILO dataset name
#'     \item \code{silo_extracted} - extraction date
#'   }
#'
#' @examples
#' \dontrun{
#' # Read full SILO download
#' silo <- read_silo_data("site_rainfall.csv")
#'
#' # Subset to match sap flow measurement period
#' silo <- read_silo_data("site_rainfall.csv",
#'                        start_date = "2013-03-26",
#'                        end_date = "2013-07-29")
#'
#' # Access site metadata
#' attr(silo, "latitude")
#' attr(silo, "longitude")
#'
#' # Check rolling accumulations
#' silo[silo$rain_7d > 20, ]
#' }
#'
#' @family weather data functions
#' @export
read_silo_data <- function(file_path,
                           start_date = NULL,
                           end_date = NULL) {

  if (!file.exists(file_path)) {
    stop("File not found: ", file_path)
  }

  # --- Read the CSV ---
  raw_data <- readr::read_csv(file_path, show_col_types = FALSE,
                               col_types = readr::cols(.default = readr::col_character()))

  if (nrow(raw_data) == 0) {
    stop("The SILO data file is empty")
  }

  # --- Validate this is a SILO file ---
  expected_cols <- c("latitude", "longitude", "YYYY-MM-DD")
  col_names <- names(raw_data)

  if (!all(expected_cols %in% col_names)) {
    stop("File does not appear to be a SILO CSV export. ",
         "Expected columns: ", paste(expected_cols, collapse = ", "),
         ". Found: ", paste(col_names, collapse = ", "))
  }

  # --- Extract site metadata from the metadata column ---
  site_meta <- list()

  if ("metadata" %in% col_names) {
    meta_values <- trimws(raw_data$metadata)
    for (mv in meta_values) {
      if (nchar(mv) == 0 || is.na(mv)) next
      if (grepl("^elevation=", mv)) {
        site_meta$elevation <- trimws(sub("^elevation=", "", mv))
      } else if (grepl("^reference=", mv)) {
        site_meta$reference <- trimws(sub("^reference=", "", mv))
      } else if (grepl("^extracted=", mv)) {
        site_meta$extracted <- trimws(sub("^extracted=", "", mv))
      } else if (grepl("^dataset=", mv)) {
        site_meta$dataset <- trimws(sub("^dataset=", "", mv))
      }
    }
  }

  # --- Extract coordinates ---
  latitude <- as.numeric(trimws(raw_data$latitude[1]))
  longitude <- as.numeric(trimws(raw_data$longitude[1]))

  # --- Parse date ---
  raw_data$date <- as.Date(trimws(raw_data$`YYYY-MM-DD`))

  n_na_dates <- sum(is.na(raw_data$date))
  if (n_na_dates > 0) {
    warning(sprintf("%d date values could not be parsed", n_na_dates))
    raw_data <- raw_data[!is.na(raw_data$date), ]
  }

  # --- Identify and convert SILO data columns ---
  # SILO data columns are the ones that aren't coordinates, date, source codes, or metadata
  source_cols <- grep("_source$", col_names, value = TRUE)
  drop_cols <- c("latitude", "longitude", "YYYY-MM-DD", "metadata", source_cols)
  data_cols <- setdiff(col_names, drop_cols)

  # Build the result tibble starting with date
  result <- tibble::tibble(date = raw_data$date)

  # Convert each data column to numeric
  for (col in data_cols) {
    result[[col]] <- as.numeric(trimws(raw_data[[col]]))
  }

  # --- Ensure daily_rain exists ---
  if (!"daily_rain" %in% names(result)) {
    stop("No 'daily_rain' column found in SILO data. ",
         "Please download data with at least the daily rainfall variable.")
  }

  # --- Calculate rolling rainfall accumulations ---
  n <- nrow(result)
  result$rain_3d <- compute_rolling_sum(result$daily_rain, window = 3)
  result$rain_7d <- compute_rolling_sum(result$daily_rain, window = 7)

  # --- Subset by date range if requested ---
  if (!is.null(start_date)) {
    start_date <- as.Date(start_date)
    result <- result[result$date >= start_date, ]
  }

  if (!is.null(end_date)) {
    end_date <- as.Date(end_date)
    result <- result[result$date <= end_date, ]
  }

  if (nrow(result) == 0) {
    warning("No data remaining after date subsetting")
  }

  # --- Attach metadata as attributes ---
  attr(result, "source_file") <- file_path
  attr(result, "import_time") <- Sys.time()
  attr(result, "latitude") <- latitude
  attr(result, "longitude") <- longitude
  attr(result, "silo_elevation") <- site_meta$elevation
  attr(result, "silo_dataset") <- site_meta$dataset
  attr(result, "silo_extracted") <- site_meta$extracted
  attr(result, "silo_reference") <- site_meta$reference

  class(result) <- c("silo_data", class(result))

  return(result)
}


#' Compute rolling sum over a vector
#'
#' Calculates the sum of the current value and the preceding (window - 1)
#' values. The first (window - 1) values use partial windows (sum of
#' available values).
#'
#' @param x Numeric vector
#' @param window Integer. Window size in days (including current day)
#' @return Numeric vector of rolling sums
#' @keywords internal
compute_rolling_sum <- function(x, window) {
  n <- length(x)
  result <- numeric(n)
  cumx <- cumsum(ifelse(is.na(x), 0, x))

  for (i in seq_len(n)) {
    start_idx <- max(1L, i - window + 1L)
    if (start_idx == 1L) {
      result[i] <- cumx[i]
    } else {
      result[i] <- cumx[i] - cumx[start_idx - 1L]
    }
  }

  return(result)
}


#' Print method for silo_data objects
#'
#' @param x A silo_data object
#' @param ... Additional arguments (not used)
#' @export
print.silo_data <- function(x, ...) {
  cat("SILO Daily Weather Data\n")
  cat("=======================\n\n")

  lat <- attr(x, "latitude")
  lon <- attr(x, "longitude")
  if (!is.null(lat) && !is.null(lon)) {
    cat(sprintf("Location: %.4f, %.4f\n", lat, lon))
  }

  elev <- attr(x, "silo_elevation")
  if (!is.null(elev)) {
    cat("Elevation:", elev, "\n")
  }

  dataset <- attr(x, "silo_dataset")
  if (!is.null(dataset)) {
    cat("Dataset:", dataset, "\n")
  }

  source_file <- attr(x, "source_file")
  if (!is.null(source_file)) {
    cat("Source:", basename(source_file), "\n")
  }

  cat("Records:", nrow(x), "\n")

  if (nrow(x) > 0) {
    cat("Date range:", format(min(x$date)), "to", format(max(x$date)), "\n")

    if ("daily_rain" %in% names(x)) {
      total_rain <- sum(x$daily_rain, na.rm = TRUE)
      rain_days <- sum(x$daily_rain > 0, na.rm = TRUE)
      max_rain <- max(x$daily_rain, na.rm = TRUE)
      cat(sprintf("Rainfall: %.1f mm total, %d rain days, %.1f mm max daily\n",
                  total_rain, rain_days, max_rain))
    }
  }

  cat("\nColumns:", paste(names(x), collapse = ", "), "\n\n")

  NextMethod()
}


#' Download Weather Data from the SILO Data Drill API
#'
#' Downloads gridded daily weather data for an Australian location from the
#' SILO Data Drill service (Long Paddock, Queensland Government). No API key
#' is required; only an email address is needed for attribution.
#'
#' @param latitude Numeric. Decimal degrees, negative for southern hemisphere
#'   (e.g., \code{-31.95} for Perth). Must be within Australia's bounding box
#'   (latitude -44 to -10, longitude 113 to 154).
#' @param longitude Numeric. Decimal degrees, positive for east
#'   (e.g., \code{115.86} for Perth).
#' @param start_date Character or Date. Start date in \code{"YYYY-MM-DD"} format.
#' @param end_date Character or Date. End date in \code{"YYYY-MM-DD"} format.
#' @param email Character. Email address for SILO attribution.
#'   Does not need to be a real address. Default: \code{"sapfluxr@sapfluxr.net"}.
#' @param output_file Character or NULL. If provided, the raw downloaded text
#'   is saved to this path before parsing. Useful for caching.
#' @param verbose Logical. If TRUE, prints progress messages. Default: TRUE.
#'
#' @return A tibble (with class \code{"silo_data"}) containing daily weather
#'   variables. Key columns include:
#'   \itemize{
#'     \item \code{date} Date
#'     \item \code{daily_rain} Rainfall (mm)
#'     \item \code{max_temp} Maximum air temperature (degC)
#'     \item \code{min_temp} Minimum air temperature (degC)
#'     \item \code{vp} Vapour pressure (hPa)
#'     \item \code{vp_deficit} Vapour pressure deficit (hPa)
#'     \item \code{radiation} Solar radiation (MJ/m2)
#'   }
#'   Attributes \code{latitude}, \code{longitude}, and \code{source_file} are
#'   attached to the returned tibble.
#'
#' @details
#' Uses the SILO Data Drill API. The service interpolates from the Australian
#' Bureau of Meteorology station network to the requested grid point. Coverage
#' is Australia only. If \code{output_file} is provided and already exists,
#' the cached file is read instead of re-downloading.
#'
#' @examples
#' \dontrun{
#' weather <- download_silo_weather(
#'   latitude   = -31.95,
#'   longitude  = 115.86,
#'   start_date = "2023-01-01",
#'   end_date   = "2023-12-31"
#' )
#' }
#'
#' @family weather data functions
#' @export
download_silo_weather <- function(latitude,
                                  longitude,
                                  start_date,
                                  end_date,
                                  email       = "sapfluxr@sapfluxr.net",
                                  output_file = NULL,
                                  verbose     = TRUE) {

  if (!is.numeric(latitude) || !is.numeric(longitude)) {
    stop("latitude and longitude must be numeric.")
  }
  if (latitude < -44 || latitude > -10 || longitude < 113 || longitude > 154) {
    stop(
      "Coordinates are outside Australia's bounding box ",
      "(latitude -44 to -10, longitude 113 to 154). ",
      "SILO only covers Australia."
    )
  }

  start_fmt <- format(as.Date(start_date), "%Y%m%d")
  end_fmt   <- format(as.Date(end_date),   "%Y%m%d")

  silo_url <- sprintf(
    paste0(
      "https://www.longpaddock.qld.gov.au/cgi-bin/silo/",
      "DataDrillDataset.php?lat=%s&lon=%s&start=%s&finish=%s",
      "&format=alldata&comment=sapflow&username=%s&password=api"
    ),
    latitude, longitude, start_fmt, end_fmt, email
  )

  if (!is.null(output_file) && file.exists(output_file)) {
    if (verbose) message("Using cached SILO file: ", output_file)
    raw_file <- output_file
  } else {
    raw_file <- if (!is.null(output_file)) output_file else tempfile(fileext = ".txt")
    if (verbose) message("Downloading SILO data for (", latitude, ", ", longitude, ")...")
    utils::download.file(silo_url, raw_file, mode = "w", quiet = !verbose)
    if (verbose) message("Download complete.")
  }

  silo_lines <- readLines(raw_file, warn = FALSE)

  header_idx <- grep("^Date\\s+Day\\s+Date2", silo_lines)
  if (length(header_idx) == 0) {
    stop(
      "Could not find SILO header line in downloaded file. ",
      "The download may have failed. Check network access and credentials."
    )
  }
  header_idx <- header_idx[1]

  col_names  <- strsplit(trimws(silo_lines[header_idx]), "\\s+")[[1]]
  data_lines <- silo_lines[(header_idx + 2):length(silo_lines)]
  data_lines <- data_lines[nzchar(trimws(data_lines))]

  silo_raw <- utils::read.table(
    text             = data_lines,
    header           = FALSE,
    stringsAsFactors = FALSE
  )

  n_assign <- min(length(col_names), ncol(silo_raw))
  names(silo_raw)[seq_len(n_assign)] <- col_names[seq_len(n_assign)]

  result <- tibble::tibble(
    date        = as.Date(as.character(silo_raw$Date), format = "%Y%m%d"),
    day_of_year = as.integer(silo_raw$Day)
  )

  standard_cols <- c(
    "daily_rain" = "Rain",
    "max_temp"   = "Tmax",
    "min_temp"   = "Tmin",
    "vp"         = "VP",
    "vp_deficit" = "VPD",
    "radiation"  = "Rad",
    "rh_max"     = "RHmax",
    "rh_min"     = "RHmin",
    "fao56_eto"  = "FAO56",
    "mslp"       = "MSLP",
    "wind_speed" = "Wind"
  )

  for (tidy_name in names(standard_cols)) {
    silo_name <- standard_cols[[tidy_name]]
    if (silo_name %in% names(silo_raw)) {
      result[[tidy_name]] <- as.numeric(silo_raw[[silo_name]])
    }
  }

  result <- result[!is.na(result$date), ]

  attr(result, "latitude")    <- latitude
  attr(result, "longitude")   <- longitude
  attr(result, "source_file") <- raw_file

  class(result) <- c("silo_data", class(result))

  if (verbose) {
    message(sprintf(
      "SILO data: %d days (%s to %s)",
      nrow(result),
      format(min(result$date), "%d %b %Y"),
      format(max(result$date), "%d %b %Y")
    ))
  }

  result
}
