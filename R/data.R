# Documentation for bundled example data.
#
# Every example below is synthetic: data-raw/synthetic_examples.R builds the
# files and objects from a heat transport model and invented weather, so no
# field measurements ship with the package.

#' Example heat pulse data
#'
#' A synthetic heat pulse dataset covering a 10-day window (2024-11-01 to
#' 2024-11-10) laid out like a single ICT SFM1 sap flow sensor on a
#' *Eucalyptus marginata* (jarrah) tree near Perth, Western Australia. It is the
#' object returned by [read_heat_pulse()] applied to the bundled raw file
#' `Sample_HeatPulse_Data.txt.gz` (see [sapfluxr_example_files]), and is intended
#' for examples, vignettes, and testing the downstream pipeline (heat pulse
#' velocity, corrections, sDMA, flux density, aggregation).
#'
#' Pulses are recorded every 30 minutes. The temperature traces were generated
#' from the heat conduction and convection equation for a finite heat pulse
#' (Marshall 1958) with a known heat velocity for every pulse, small needle
#' misalignments, a drifting stem temperature and thermistor noise. The outer
#' sensor follows a daily cycle driven by the example weather, with two calm,
#' humid nights of zero flow; the inner sensor sits in heartwood. The window
#' contains one gap in the pulse sequence, which the importer flags and
#' back-fills with a placeholder row, so the dataset also demonstrates gap
#' detection.
#'
#' @format A list of class `heat_pulse_data` with the elements:
#' \describe{
#'   \item{measurements}{A tibble of 67,060 per-second temperature readings with
#'     columns `datetime` (POSIXct, UTC), `pulse_id` (integer), and the four
#'     probe temperatures `do`, `di`, `uo`, `ui` (numeric, degrees Celsius) for
#'     the outer/inner downstream and outer/inner upstream sensors.}
#'   \item{diagnostics}{A tibble with one row per pulse (480 rows) of logger
#'     diagnostics: `pulse_id`, `datetime`, battery voltage/current/temperature,
#'     external voltage/current, and `is_missing_pulse`.}
#'   \item{missing_pulse_info}{Details of any gaps detected in the pulse
#'     sequence.}
#'   \item{metadata}{A list describing the import: file name, detected format,
#'     pulse and measurement counts, and package version.}
#'   \item{gap_detection}{Summary of the pulse-sequence gap check.}
#'   \item{validation}{The data-quality validation result, including `valid`
#'     (logical) and any issues or warnings.}
#' }
#'
#' @source Synthetic, built by `data-raw/synthetic_examples.R` in the package
#'   sources. Raw temperatures only; no derived ratios.
#'
#' @seealso [example_weather], [sapfluxr_example_files], [read_heat_pulse()]
#'
#' @examples
#' data(example_heat_pulse)
#' str(example_heat_pulse$measurements)
#' range(example_heat_pulse$measurements$datetime)
"example_heat_pulse"

#' Example meteorological data
#'
#' Ten days of synthetic weather-station records (2024-11-01 to 2024-11-10,
#' local time) for the [example_heat_pulse] sap flow sensor, at 10-minute
#' intervals. It is the object returned by [read_weather()] applied to the
#' bundled raw file `Sample_Meteorological_Data.txt` (see
#' [sapfluxr_example_files]), and pairs with [example_heat_pulse] for
#' demonstrating vapour pressure deficit (VPD) and environmental analyses.
#'
#' The station records local clock time, so `datetime` carries the
#' `Australia/Perth` timezone (note this differs from the UTC timestamps in
#' [example_heat_pulse]).
#'
#' @format A tibble of 1,440 rows and 4 columns:
#' \describe{
#'   \item{datetime}{POSIXct timestamp (timezone `Australia/Perth`).}
#'   \item{air_temp_c}{Air temperature (degrees Celsius).}
#'   \item{relative_humidity}{Relative humidity (percent, 0-100).}
#'   \item{pressure_kpa}{Atmospheric pressure (kPa).}
#' }
#'
#' @source Synthetic: invented spring weather for Perth, Western Australia,
#'   built by `data-raw/synthetic_examples.R` in the package sources.
#'
#' @seealso [example_heat_pulse], [sapfluxr_example_files], [read_weather()]
#'
#' @examples
#' data(example_weather)
#' head(example_weather)
#' summary(example_weather$air_temp_c)
"example_weather"

#' Bundled raw example files
#'
#' Example logger, weather, dendrometer, soil moisture and tree files, for
#' trying out the import functions. They include the raw files that
#' [example_heat_pulse] and [example_weather] are read from. Every file is
#' synthetic: no values come from field measurements.
#'
#' @details
#' The files are in the package's `extdata` folder. Get the path of one with
#' [system.file()], for example
#' `system.file("extdata", "Sample_Tree.yaml", package = "sapfluxr")`.
#'
#' \describe{
#'   \item{`Sample_HeatPulse_Data.txt.gz`}{Raw ICT "current" format heat pulse
#'     export (single-line JSON of raw probe temperatures), gzipped. Read with
#'     [read_heat_pulse()].}
#'   \item{`Sample_Meteorological_Data.txt`}{Raw weather-station CSV (air
#'     temperature, relative humidity, atmospheric pressure). Read with
#'     [read_weather()] (`tz = "Australia/Perth"`).}
#'   \item{`Sample_Tree.yaml`}{Settings for an invented *Eucalyptus marginata*:
#'     its size, site, wood sample and probe installation. Read with
#'     [load_tree()], or give its path to `sapflow(tree = )`.}
#'   \item{`Sample_SFM1_Summary.csv`}{A synthetic ICT SFM1 logger-summary export
#'     (processed pulses with no raw traces), built to reproduce the structure and
#'     the hazards of real exports: four deployments, two header sections,
#'     floor clamps, a failed thermistor and a dead inner sensor. All values are
#'     invented. Read with [read_velocity()]; [find_deployments()] lists
#'     the deployments and [select_deployment()] keeps one.}
#'   \item{`Sample_Dendrometer_Data.csv`}{A synthetic TOMST-style dendrometer
#'     export (two series, 15-minute readings, UTC logger time) for 1 to 10
#'     November 2024 in Perth, the same days as the heat pulse and weather
#'     examples. Values are invented raw units. Read with
#'     [read_series()].}
#'   \item{`Sample_SoilMoisture_Data.csv`}{The same layout for one soil moisture
#'     series. Read with [read_series()] (`variable = "soil_moisture"`).}
#'   \item{`Sample_Vine_7mm.csv`}{Eight synthetic night-time heat pulses laid
#'     out like an ICT Sap Flow Tool export from a grapevine, sampled at 3 Hz
#'     with needles 7 mm from the heater (thermal diffusivity 0.0045 cm^2/s,
#'     slight reverse flow). Used to estimate thermal diffusivity from
#'     zero-flow peak times. Read with [read_heat_pulse()].}
#'   \item{`Sample_Implexx_TOA5.dat`}{A synthetic Campbell Scientific TOA5 file
#'     laid out like an Edaphic export of two Implexx IX-SF30 probes, with
#'     weather and soil columns. Velocities follow a known diurnal pattern; no
#'     values come from a real deployment. Read with [read_velocity()],
#'     [read_weather()] (`preset = "implexx_toa5_weather"`) or [read_series()]
#'     (`preset = "implexx_toa5_soil"`).}
#' }
#'
#' @examples
#' hp_file <- system.file(
#'   "extdata", "Sample_HeatPulse_Data.txt.gz",
#'   package = "sapfluxr"
#' )
#' hp <- read_heat_pulse(hp_file)
#'
#' wx_file <- system.file(
#'   "extdata", "Sample_Meteorological_Data.txt",
#'   package = "sapfluxr"
#' )
#' wx <- read_weather(wx_file, tz = "Australia/Perth")
#'
#' sfm_file <- system.file(
#'   "extdata", "Sample_SFM1_Summary.csv",
#'   package = "sapfluxr"
#' )
#' deployments <- read_velocity(sfm_file)
#' names(deployments)
#'
#' @name sapfluxr_example_files
#' @seealso [example_heat_pulse], [example_weather]
NULL
