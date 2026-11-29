# Weather Data and VPD Calculation in sapfluxr

## Overview

The weather data module provides tools to import environmental data from CSV files and calculate vapor pressure deficit (VPD), a critical environmental driver of plant transpiration and sap flow.

## Features

### ✅ Intelligent Data Import
- **Auto-detection** of datetime, temperature, humidity, and pressure columns
- **Multiple datetime formats** supported (dmy, mdy, ymd with/without seconds)
- **Flexible column naming** - works with various weather station formats
- **Manual override** - specify columns if auto-detection fails
- **Data validation** - checks ranges, missing values, duplicates, temporal order

### ✅ VPD Calculation
- **Magnus equation** implementation (optimal for 0-60°C)
- **Customisable parameters** for special applications
- **Optional components** - return SVP and AVP for verification
- **Handles missing data** appropriately
- **Quality warnings** for out-of-range values

### ✅ Data Quality
- Validates temperature range (-40 to 50°C)
- Validates relative humidity range (0-100%)
- Detects missing values
- Identifies duplicate timestamps
- Checks temporal ordering
- Issues warnings for quality issues

## Quick Start

```r
library(sapfluxr)

# Import weather data (auto-detect columns)
weather <- read_weather_data("weather_station.csv")

# Calculate VPD
weather_vpd <- calc_vpd(weather)

# View results
print(weather_vpd)
summary(weather_vpd$vpd_kpa)
```

## Function Reference

### `read_weather_data()`

Import weather data from CSV files with intelligent column detection.

**Parameters:**
- `file_path`: Path to CSV file
- `datetime_col`: Datetime column name (optional, auto-detected)
- `temp_col`: Temperature column name (optional, auto-detected)
- `rh_col`: Relative humidity column name (optional, auto-detected)
- `pressure_col`: Atmospheric pressure column name (optional, auto-detected)
- `confirm`: Whether to prompt for confirmation if ambiguous (future feature)

**Returns:**
- Tibble with standardised columns:
  - `datetime`: POSIXct datetime
  - `air_temp_c`: Air temperature (°C)
  - `relative_humidity`: Relative humidity (%)
  - `pressure_kpa`: Atmospheric pressure (kPa, optional)

**Example:**
```r
# Auto-detect all columns
weather <- read_weather_data("MU_BankWoodland_110925.csv")

# Manual specification
weather <- read_weather_data(
  "data.csv",
  datetime_col = "timestamp",
  temp_col = "AirTemp",
  rh_col = "RH"
)
```

### `calc_vpd()`

Calculate vapor pressure deficit using the Magnus equation.

**Parameters:**
- `weather_data`: Data frame with temperature and relative humidity
- `temp_col`: Temperature column name (default: "air_temp_c")
- `rh_col`: Relative humidity column name (default: "relative_humidity")
- `a`: Magnus equation parameter (default: 17.27)
- `b`: Magnus equation parameter in °C (default: 237.7)
- `return_components`: Return SVP and AVP in addition to VPD (default: FALSE)

**Returns:**
- Original data frame with added column(s):
  - `vpd_kpa`: Vapor pressure deficit (kPa)
  - `svp_kpa`: Saturated vapor pressure (kPa, if `return_components = TRUE`)
  - `avp_kpa`: Actual vapor pressure (kPa, if `return_components = TRUE`)

**Example:**
```r
# Basic VPD calculation
weather_vpd <- calc_vpd(weather)

# Return all components
weather_full <- calc_vpd(weather, return_components = TRUE)

# Custom Magnus parameters
weather_custom <- calc_vpd(weather, magnus_coef = 17.5, magnus_base_temp = 240.0)

# Use with custom data frame
my_data <- data.frame(temp = c(20, 25), rh = c(50, 60))
calc_vpd(my_data, temp_col = "temp", rh_col = "rh")
```

## How It Works

### Column Auto-Detection

The import function uses two-stage detection:

1. **Keyword matching** (case-insensitive):
   - Datetime: "datetime", "date_time", "timestamp", "time", "date"
   - Temperature: "temp", "air", "ta", "t_air", "air_temp"
   - Humidity: "rh", "humidity", "humid", "relative"
   - Pressure: "pressure", "press", "atm", "kpa", "pa", "bar"

2. **Range validation**:
   - Temperature: -40 to 50°C, mean < 50°C
   - Humidity: 0-100%, mean 10-100%
   - Pressure: 80-110 kPa, SD < 10 kPa

If both stages succeed, column is confidently identified. If neither succeeds, an error is raised asking for manual specification.

### VPD Calculation

The Magnus-Tetens equation calculates saturated vapor pressure:

```
SVP = e₀ × exp((α × T) / (β + T))
```

Where:
- e₀ = 0.61078 kPa (reference saturation vapor pressure at 0°C)
- T = air temperature (°C)
- α (alpha) = 17.27 (dimensionless coefficient, `magnus_coef`)
- β (beta) = 237.7°C (base temperature, `magnus_base_temp`)
- SVP in kPa

Actual vapor pressure from relative humidity:

```
AVP = (RH / 100) × SVP
```

Vapor pressure deficit:

```
VPD = SVP - AVP
```

**Default parameters** (α=17.27, β=237.7°C) are from Alduchov & Eskridge (1996) and provide optimal accuracy for 0-60°C.

## Supported File Formats

### CSV Requirements
- File extension: `.csv`
- Encoding: UTF-8 (with or without BOM)
- Delimiter: Comma
- Header row: Required

### Example Formats

**Format 1: Standard weather station**
```csv
Date_Time,Air Temperature_°C,Relative Humidity_%,Atmospheric Pressure_kPa
2/08/2024 13:40,16.9,50.63,102.11
2/08/2024 13:50,15.91,55.08,102.1
```

**Format 2: Alternative naming**
```csv
timestamp,Ta,RH,P_atm
2024-08-02 13:40:00,16.9,50.63,101.3
2024-08-02 13:50:00,15.91,55.08,101.2
```

**Format 3: Minimal (no pressure)**
```csv
datetime,temp,humidity
01/08/2024 10:00,20.5,55.0
01/08/2024 10:10,21.0,53.5
```

All three formats above will be correctly auto-detected and imported.

## VPD Interpretation

### VPD Ranges
- **Low VPD** (< 0.5 kPa): High humidity, low atmospheric demand
  - Minimal transpiration stress
  - Good for spacing correction (stable conditions)
  - May limit transpiration even with adequate soil water

- **Moderate VPD** (0.5-2.0 kPa): Typical daytime conditions
  - Normal transpiration rates
  - Sap flow generally proportional to VPD

- **High VPD** (> 2.0 kPa): Low humidity, high atmospheric demand
  - Strong evaporative demand
  - Potential for stomatal closure in some species
  - May decouple sap flow from VPD if water stress occurs

### Using VPD in Sap Flow Analysis

1. **Context for interpretation**: Understand if low sap flow is due to low VPD or tree physiology

2. **Spacing correction**: Select periods with stable, moderate VPD for calibration

3. **Quality control**: Detect sensor issues by comparing sap flow patterns with VPD

4. **Response curves**: Analyse sap flow vs VPD relationships to understand tree water use strategies

5. **Scaling**: VPD helps scale point measurements to whole-tree or stand-level water use

## Common Use Cases

### 1. Basic Import and VPD Calculation

```r
library(sapfluxr)

# Import and calculate VPD in one workflow
weather <- read_weather_data("weather_data.csv")
weather_vpd <- calc_vpd(weather)

# Summary
summary(weather_vpd$vpd_kpa)
```

### 2. Identify Stable Conditions for Calibration

```r
library(dplyr)

# Find days with low VPD variability
stable_days <- weather_vpd %>%
  mutate(date = as.Date(datetime)) %>%
  group_by(date) %>%
  summarise(
    vpd_mean = mean(vpd_kpa, na.rm = TRUE),
    vpd_sd = sd(vpd_kpa, na.rm = TRUE),
    vpd_cv = vpd_sd / vpd_mean
  ) %>%
  filter(vpd_cv < 0.3)  # Coefficient of variation < 30%

print(stable_days)
```

### 3. Combine with Sap Flow Data

```r
# Import sap flow data
heat_pulse <- read_heat_pulse_data("sap_flow_data.txt")
vh_results <- calc_heat_pulse_velocity(heat_pulse, methods = "HRM")

# Import weather data
weather <- read_weather_data("weather_data.csv")
weather_vpd <- calc_vpd(weather)

# Merge by datetime
library(dplyr)
combined <- left_join(vh_results, weather_vpd, by = "datetime")

# Analyse sap flow vs VPD
library(ggplot2)
ggplot(combined, aes(x = vpd_kpa, y = Vh_cm_hr)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "loess") +
  labs(title = "Sap Velocity vs VPD",
       x = "VPD (kPa)", y = "Sap Velocity (cm/hr)")
```

### 4. Check Data Quality

```r
# Validate imported data
weather <- read_weather_data("weather_data.csv")

# Check validation issues
issues <- attr(weather, "validation_issues")
if (length(issues) > 0) {
  cat("Validation issues:\n")
  print(issues)
}

# Check for gaps
library(dplyr)
weather %>%
  mutate(time_diff = as.numeric(difftime(datetime, lag(datetime),
                                         units = "mins"))) %>%
  filter(time_diff > 10) %>%  # Expected 10-min interval
  select(datetime, time_diff)
```

### 5. Visualise Environmental Drivers

```r
library(ggplot2)
library(tidyr)

# Time series plot
weather_vpd %>%
  select(datetime, air_temp_c, relative_humidity, vpd_kpa) %>%
  pivot_longer(-datetime, names_to = "variable", values_to = "value") %>%
  ggplot(aes(x = datetime, y = value)) +
  geom_line(color = "steelblue") +
  facet_wrap(~variable, ncol = 1, scales = "free_y") +
  theme_minimal()

# VPD vs temperature colored by humidity
ggplot(weather_vpd, aes(x = air_temp_c, y = vpd_kpa, color = relative_humidity)) +
  geom_point(size = 2, alpha = 0.6) +
  scale_color_gradient(low = "blue", high = "red") +
  theme_minimal()
```

## Troubleshooting

### Auto-Detection Fails

**Problem:** "Could not auto-detect [column] column"

**Solution:** Specify columns manually
```r
weather <- read_weather_data(
  "data.csv",
  datetime_col = "YourDatetimeColumn",
  temp_col = "YourTempColumn",
  rh_col = "YourHumidityColumn"
)
```

### Temperature Out of Range Warning

**Problem:** "Temperature outside expected range: -5.2 to 55.3°C"

**Cause:** Very cold or very hot conditions

**Action:**
- Verify data is correct (not a sensor error)
- Proceed if data is valid for your location
- Consider adjusting detection range in source code if consistently outside defaults

### Invalid RH Values

**Problem:** "Relative humidity outside valid range: -2.1 to 102.4%"

**Cause:** Sensor calibration issues or data corruption

**Action:**
- Clean data before import
- Replace invalid values with NA
- Check sensor calibration

### VPD Becomes Negative

**Cause:** RH > 100% (physically impossible, indicates sensor error)

**Action:**
- Cap RH at 100%
- Investigate sensor issues
- Use only valid data for analysis

### Datetime Parsing Fails

**Problem:** "Could not parse datetime column"

**Cause:** Unusual datetime format

**Action:**
- Check datetime format in CSV
- Preprocess to standard format (ISO 8601 recommended)
- Common formats supported: dmy, mdy, ymd with/without HMS

## Best Practices

1. **Always inspect imported data** - Check for validation warnings
2. **Verify VPD calculations** - Plot VPD vs temperature and humidity to ensure sensible relationships
3. **Check temporal alignment** - Ensure weather and sap flow data have matching timestamps
4. **Use stable conditions** - Select low-VPD-variability periods for spacing correction
5. **Document data sources** - Keep metadata on weather station location, sensor specs
6. **Quality control** - Remove obvious outliers and sensor errors before analysis
7. **Export processed data** - Save weather data with VPD for reproducibility

## References

### Scientific Literature

- Alduchov, O. A., & Eskridge, R. E. (1996). Improved Magnus form approximation of saturation vapor pressure. *Journal of Applied Meteorology*, 35(4), 601-609.
- Jones, H. G. (1992). *Plants and Microclimate: A Quantitative Approach to Environmental Plant Physiology* (2nd ed.). Cambridge University Press.
- Monteith, J. L., & Unsworth, M. H. (2013). *Principles of Environmental Physics: Plants, Animals, and the Atmosphere* (4th ed.). Academic Press.

### Related Documentation

- Vignette: `vignette("weather-data-vpd", package = "sapfluxr")`
- Function documentation: `?read_weather_data`, `?calc_vpd`
- Example script: `sapfluxr/inst/examples/weather_data_example.R`
- Function reasoning: `sapfluxr/knowledge_docs/function_reasoning/20251207_weather_data_vpd_reasoning.md`

## Future Enhancements

Planned features (not yet implemented):

- [ ] Additional VPD formulations (Buck equation for sub-zero temps)
- [ ] Dewpoint-based VPD calculation
- [ ] Direct import from weather station APIs
- [ ] Timezone handling and DST transitions
- [ ] Gap filling and interpolation
- [ ] Integration with spacing correction workflow
- [ ] Automatic temporal alignment with sap flow data
- [ ] Additional derived variables (dewpoint, saturation deficit)

## Support

For questions, issues, or suggestions:
- GitHub Issues: [sapfluxr issues](https://github.com/neez777/sapfluxr/issues)
- Email: [your contact]
- Documentation: `vignette("weather-data-vpd")`
