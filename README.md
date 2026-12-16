# sapfluxr  <img src="man/figures/sapfluxr_logo.png" align="right" width=139 height=139 alt="" />

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![License: GPL-3](https://img.shields.io/badge/License-GPL%20v3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)
[![Project Status: Active](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
<!-- badges: end -->

## Overview

**sapfluxr** takes heat pulse sap flow data from the logger file to tree water
use. It reads raw temperature traces from ICT International loggers and any
temperature CSV, or velocities a logger has already calculated (ICT SFM1,
Implexx and Edaphic TOA5, or your own tables), with weather, dendrometer and
soil moisture records alongside.

* **One object per tree.** `sapflow()` holds the data, the probe, wood and site
  settings, and every result. Each step takes it and returns it.
* **Nothing is overwritten.** The uncorrected velocity is kept, and each
  correction writes its own column.
* **Every step is recorded.** `write_script()` turns the record into an R script
  that reruns the analysis from the original files.

## The pipeline

```r
library(sapfluxr)
tz <- site_standard_tz("Australia/Perth")

pulses <- read_heat_pulse("logger_export.txt") |>
  apply_clock_offset(utc_offset = 8, tz = tz)
weather <- read_weather("weather.csv") |>
  apply_clock_offset(utc_offset = 8, tz = tz)

x <- sapflow(pulses = pulses, weather = weather, probe = "symmetrical",
             wood = "my_tree.yaml", tree_id = "tree_1") |>
  calc_velocity(methods = c("HRM", "MHR")) |>   # heat pulse velocity
  flag_quality() |>                              # quality flags
  fill_gaps() |>                                 # short gaps
  find_zero_flow(sources = c("velocity", "vpd")) |>
  correct_spacing() |>                           # probe misalignment
  correct_wound() |>                             # wound effect
  calibrate_methods(secondary = "MHR") |>        # MHR onto HRM
  apply_sdma() |>                                # Peclet-based switching
  calc_flux_density() |>                         # sap flux density
  integrate_flux() |>                            # tree water use
  aggregate_flux()                               # hourly and daily totals

flux(x, "daily")
write_script(x, file = "tree_1_analysis.R")
```

Data with a single method skip calibration and sDMA; velocities from a logger
skip `calc_velocity()`.

## Documentation

* [Getting started](vignettes/sapfluxr.Rmd): the whole analysis on the bundled
  example.
* [Importing your data](vignettes/importing-data.Rmd): readers, presets,
  column mapping, clocks and choosing days.
* [Velocity methods](vignettes/velocity-methods.Rmd): HRM, MHR, Tmax,
  baselines, smoothing, and k from zero-flow peak times.
* [Zero flow and corrections](vignettes/zero-flow-and-corrections.Rmd):
  quality flags, zero-flow detection, spacing and wound corrections.
* [Several methods](vignettes/several-methods.Rmd): calibration and sDMA.
* [From velocity to water use](vignettes/water-use.Rmd): flux density,
  integration and totals.
* [Velocities calculated by a logger](vignettes/preprocessed-data.Rmd): SFM1,
  Implexx and your own tables.
* [Reproducible scripts](vignettes/reproducible-scripts.Rmd): the processing
  record and `write_script()`.

Moving from 0.9.3? `NEWS.md` maps every old function to its replacement.

## Installation

### Prerequisites

`sapfluxr` uses compiled C++ code (Rcpp). Before installing, make sure you have a working C++ toolchain:

| Platform | Requirement |
|---|---|
| **Windows** | [Rtools](https://cran.r-project.org/bin/windows/Rtools/) — install the version matching your R version |
| **macOS** | Xcode Command Line Tools: `xcode-select --install` |
| **Linux** | `gcc` / `g++` — usually already present; install via your package manager if not |

### Install sapfluxr

Once on CRAN:

```r
install.packages("sapfluxr")
```

Or install the development version from GitHub:

```r
if (!require(remotes)) install.packages("remotes")
remotes::install_github("neez777/sapfluxr")
```

### Companion Shiny application

The interactive app, [shinysapfluxr](https://github.com/neez777/shiny-sapfluxr),
runs the same pipeline page by page and exports the analysis as an R script that
repeats it. It needs **R >= 4.4.0**. Installing it also installs `sapfluxr` from
GitHub if you do not have version 1.0.0 or later:

```r
remotes::install_github("neez777/shiny-sapfluxr")
shinysapfluxr::run_app()
```

After updating either package, restart R before running the app again.

## License

This project is licensed under the GPL-3 License.

---

**Authors**: Grant Joyce, Tim Bleby, Gerald Page
**Contributors**: Gavan McGrath (original R implementation of the heat pulse velocity calculations)
**Maintainer**: Grant Joyce, <neez1977@gmail.com>
