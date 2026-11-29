# Build the synthetic ICT SFM1 logger-summary example shipped with the package.
#
# Run from the package root. The file is entirely synthetic: it reproduces the
# structure and the hazards of real SFM1 exports (two header sections, a
# Windows-1252 degree symbol, "USB" in power fields, floor clamps, a failed
# thermistor, per-sensor diagnostics, a manual pulse and gaps between
# deployments) with invented values, so no contributor data ships.

source("tests/testthat/helper-sfm1-fixture.R")

dir.create("inst/extdata", showWarnings = FALSE, recursive = TRUE)
make_sfm1_fixture(
  path = "inst/extdata/Sample_SFM1_Summary.csv",
  long_deployment = TRUE
)
