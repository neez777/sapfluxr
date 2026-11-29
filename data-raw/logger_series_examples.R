# Build the synthetic dendrometer and soil moisture examples shipped with the package.
#
# Run from the package root. Both files are entirely synthetic TOMST-style exports
# (combined layout, UTC logger time) covering 1 to 10 November 2024 in Perth
# (UTC+8), the same days as the bundled heat pulse and weather examples. Values
# are invented and stay in raw logger units.

source("tests/testthat/helper-tomst-fixture.R")

dir.create("inst/extdata", showWarnings = FALSE, recursive = TRUE)
start <- "2024-10-31 16:00:00"   # 2024-11-01 00:00 in Perth

make_tomst_combined("inst/extdata/Sample_Dendrometer_Data.csv", days = 10,
                    series = c("tree_a", "tree_b"), start = start, value_base = 1000)
make_tomst_combined("inst/extdata/Sample_SoilMoisture_Data.csv", days = 10,
                    series = "plot_1", start = start, value_base = 1800)
