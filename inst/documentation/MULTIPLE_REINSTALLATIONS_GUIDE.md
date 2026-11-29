# Multiple Probe Reinstallations - Wound Correction Guide

## Overview

The updated wound correction functions now support **multiple probe reinstallations** across a long-term time series. This is essential for studies where probes are moved to different positions in the tree, resulting in different wound diameters at different times.

## Updated Function: `calc_wound_diameter()`

The `calc_wound_diameter()` function now supports three operational modes:

### Mode 1: Static Wound Diameter (No Reinstallations)

All timestamps use the same calculated initial wound diameter.

```r
wound_cfg <- list(
  drill_bit_diameter_mm = 2.0,
  wound_addition_mm = 0.3
)

# All timestamps get: 2.0 + 2*0.3 = 2.6 mm
wound_diams <- calc_wound_diameter(timestamps, wound_cfg)
```

### Mode 2: Segmented (Multiple Reinstallations) - **NEW!**

Each segment between reinstall dates uses a constant wound diameter measured at that reinstallation.

```r
wound_cfg <- list(
  drill_bit_diameter_mm = 2.0,
  wound_addition_mm = 0.3,
  reinstall_dates = as.Date(c("2024-03-01", "2024-06-01")),
  wound_at_reinstall_mm = c(2.6, 2.3, 2.8)  # initial + each reinstall
)

dates <- seq(as.POSIXct("2024-01-01"), as.POSIXct("2024-08-01"), by = "month")
wound_diams <- calc_wound_diameter(dates, wound_cfg)
```

**Results:**
- Jan-Feb 2024: 2.6 mm (initial wound diameter)
- Mar-May 2024: 2.3 mm (wound at first reinstallation)
- Jun-Aug 2024: 2.8 mm (wound at second reinstallation)

### Mode 3: Legacy Temporal (Linear Interpolation) - DEPRECATED

Still supported for backward compatibility, but use Mode 2 instead for clearer semantics.

```r
wound_cfg_legacy <- list(
  drill_bit_diameter_mm = 2.0,
  wound_addition_mm = 0.3,
  initial_date = as.POSIXct("2024-03-01"),
  final_date = as.POSIXct("2024-07-01"),
  final_diameter_mm = 2.8
)
```

## Key Parameters

### `reinstall_dates`

Vector of dates when probe was moved/reinstalled. Can be POSIXct, Date, or string format.

**Requirements:**
- Must be in chronological order
- Can be any length (0 to n reinstallations)

**Example:**
```r
reinstall_dates = c(
  as.Date("2024-03-01"),  # First reinstallation
  as.Date("2024-06-01"),  # Second reinstallation
  as.Date("2024-09-01")   # Third reinstallation
)
```

### `wound_at_reinstall_mm`

Vector of wound diameters (in mm) at each time period.

**Requirements:**
- Length must be `length(reinstall_dates) + 1`
- First value = initial wound diameter (before any reinstallations)
- Subsequent values = wound diameter after each reinstallation

**Example:**
```r
wound_at_reinstall_mm = c(
  2.6,  # Initial wound (before any reinstallation)
  2.3,  # Wound after 1st reinstallation (2024-03-01)
  2.8,  # Wound after 2nd reinstallation (2024-06-01)
  2.5   # Wound after 3rd reinstallation (2024-09-01)
)
```

## How Segments Are Assigned

The function uses `findInterval()` to efficiently assign segments:

```r
# For reinstall_dates = c("2024-03-01", "2024-06-01")
# Segments are:
#   Segment 1: [start, 2024-03-01) → wound_at_reinstall_mm[1]
#   Segment 2: [2024-03-01, 2024-06-01) → wound_at_reinstall_mm[2]
#   Segment 3: [2024-06-01, end] → wound_at_reinstall_mm[3]
```

Timestamps are assigned to segments based on which interval they fall into.

## Integration with `apply_wound_correction()`

The `apply_wound_correction()` function automatically calls `calc_wound_diameter()` when using `wood_properties`:

```r
# Create wood properties with reinstallation info
wood_props <- load_wood_config("my_species")
wood_props$wound_correction$reinstall_dates <- as.Date(c("2024-03-01", "2024-06-01"))
wood_props$wound_correction$wound_at_reinstall_mm <- c(2.6, 2.3, 2.8)

# Apply wound correction (automatically handles temporal variation)
vh_corrected <- apply_wound_correction(
  vh_data,
  wood_properties = wood_props
)
```

## YAML Configuration

You can specify reinstallations in your wood properties YAML file:

```yaml
wound_correction:
  drill_bit_diameter_mm: 2.0
  wound_addition_mm: 0.3
  reinstall_dates:
    - 2024-03-01
    - 2024-06-01
  wound_at_reinstall_mm:
    - 2.6  # initial
    - 2.3  # after 1st reinstall
    - 2.8  # after 2nd reinstall
```

Then simply:
```r
vh_corrected <- apply_wound_correction(vh_data, wood_properties = "my_species")
```

## Validation and Error Handling

The function performs comprehensive validation:

### Error: Wrong number of wound diameters

```r
# WRONG - 2 reinstalls but only 2 wound diameters
wound_cfg <- list(
  reinstall_dates = c("2024-03-01", "2024-06-01"),
  wound_at_reinstall_mm = c(2.6, 2.3)  # Should be 3!
)
```

**Error message:**
```
wound_at_reinstall_mm must have length = length(reinstall_dates) + 1
  (one initial wound diameter + one per reinstallation)
  Got: 2 wound diameters for 2 reinstallations
```

**Fix:**
```r
wound_cfg <- list(
  reinstall_dates = c("2024-03-01", "2024-06-01"),
  wound_at_reinstall_mm = c(2.6, 2.3, 2.8)  # Correct!
)
```

### Error: Dates not in order

```r
# WRONG - dates not sorted
wound_cfg <- list(
  reinstall_dates = c("2024-06-01", "2024-03-01"),  # Wrong order!
  wound_at_reinstall_mm = c(2.6, 2.3, 2.8)
)
```

**Error message:**
```
reinstall_dates must be in chronological order
```

## Complete Workflow Example

```r
library(sapfluxr)

# 1. Read heat pulse data
heat_pulse_data <- read_heat_pulse_data("long_term_study.txt")

# 2. Calculate HPV
vh_results <- calc_heat_pulse_velocity(heat_pulse_data, methods = "HRM")

# 3. Apply spacing correction (if needed)
vh_sc <- apply_spacing_correction(vh_results, ...)

# 4. Setup wound configuration with multiple reinstallations
wound_cfg <- list(
  drill_bit_diameter_mm = 2.0,
  wound_addition_mm = 0.3,
  reinstall_dates = as.Date(c("2024-03-15", "2024-07-20", "2024-11-05")),
  wound_at_reinstall_mm = c(
    2.6,  # Jan-Mar: initial installation
    2.4,  # Mar-Jul: after 1st reinstall
    2.7,  # Jul-Nov: after 2nd reinstall
    2.5   # Nov-end: after 3rd reinstall
  )
)

# 5. Create wood properties object
wood_props <- list(
  wound_correction = wound_cfg,
  probe_spacing_mm = 5
)
class(wood_props) <- "WoodProperties"

# 6. Apply wound correction
vh_corrected <- apply_wound_correction(
  vh_sc,
  wood_properties = wood_props
)

# 7. Check wound diameters assigned
unique(vh_corrected$wound_diameter_cm)
# Should show: 0.26, 0.24, 0.27, 0.25 (in cm)

# 8. View correction factors
plot(vh_corrected$datetime, vh_corrected$wound_correction_factor,
     main = "Wound Correction Factor Over Time",
     xlab = "Date", ylab = "Correction Factor")
```

## Advantages Over Legacy Method

| Feature | Legacy (initial_date/final_date) | New (reinstall_dates) |
|---------|----------------------------------|----------------------|
| Number of periods | 1 (linear interpolation) | Unlimited |
| Semantics | Wound "grows" over time | Wound measured at each reinstall |
| Clarity | Assumes continuous growth | Clear discrete periods |
| Realism | Assumes probe stays in place | Handles probe movement |
| Flexibility | Only 2 time points | Any number of reinstallations |

## Backward Compatibility

The legacy format is still fully supported:

```r
# This still works
wound_cfg_old <- list(
  drill_bit_diameter_mm = 2.0,
  initial_date = "2024-01-01",
  final_date = "2024-12-31",
  final_diameter_mm = 2.8
)
```

But for new analyses, use the `reinstall_dates` format for clearer semantics.

## Common Use Cases

### Case 1: Single Installation (No Reinstallations)

```r
# Simple - no temporal variation needed
wound_cfg <- list(
  drill_bit_diameter_mm = 2.0,
  wound_addition_mm = 0.3
)
```

### Case 2: One Reinstallation

```r
wound_cfg <- list(
  drill_bit_diameter_mm = 2.0,
  wound_addition_mm = 0.3,
  reinstall_dates = as.Date("2024-06-01"),
  wound_at_reinstall_mm = c(2.6, 2.4)  # before and after
)
```

### Case 3: Seasonal Reinstallations

```r
# Quarterly reinstallations over 1 year
wound_cfg <- list(
  drill_bit_diameter_mm = 2.0,
  wound_addition_mm = 0.3,
  reinstall_dates = as.Date(c("2024-04-01", "2024-07-01", "2024-10-01")),
  wound_at_reinstall_mm = c(2.6, 2.5, 2.7, 2.4)
)
```

### Case 4: Multi-Year Study

```r
# Annual reinstallations over 3 years
wound_cfg <- list(
  drill_bit_diameter_mm = 2.0,
  wound_addition_mm = 0.3,
  reinstall_dates = as.Date(c("2023-01-01", "2024-01-01", "2025-01-01")),
  wound_at_reinstall_mm = c(2.6, 2.8, 3.0, 2.9)  # wound grows then fresh drill
)
```

## Tips and Best Practices

1. **Document reinstallations**: Keep detailed field notes of when probes were moved and wound measurements taken

2. **Measure wound diameter**: Always measure the wound diameter at each reinstallation for accurate correction

3. **Use consistent units**: Wound diameters in YAML/config should always be in mm

4. **Sort dates**: Ensure `reinstall_dates` are in chronological order

5. **Check segments**: After applying correction, verify the wound diameters make sense:
   ```r
   table(vh_corrected$wound_diameter_cm)
   ```

6. **Plot over time**: Visualise wound correction factors to spot any issues:
   ```r
   plot(vh_corrected$datetime, vh_corrected$wound_correction_factor)
   ```

## Troubleshooting

### Issue: "Got X wound diameters for Y reinstallations"

**Cause:** Mismatch between number of dates and wound values

**Solution:** Ensure `length(wound_at_reinstall_mm) = length(reinstall_dates) + 1`

### Issue: Unexpected wound diameters in output

**Cause:** Dates may not be parsing correctly

**Solution:** Always use explicit date conversion:
```r
reinstall_dates = as.Date(c("2024-03-01", "2024-06-01"))
```

### Issue: All timestamps get the same wound diameter

**Cause:** Config may be using static mode (no reinstall_dates specified)

**Solution:** Verify config contains both `reinstall_dates` and `wound_at_reinstall_mm`

## References

- Burgess et al. (2001) - Original wound correction methodology
- ICT International SFM1 Manual - Wound coefficient tables
- sapfluxr function reasoning documents - Implementation details

## See Also

- `?calc_wound_diameter` - Function documentation
- `?apply_wound_correction` - Wound correction application
- `vignette("wood-properties-workflows")` - Wood properties configuration
