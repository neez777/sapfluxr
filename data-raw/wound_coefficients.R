# data-raw/wound_coefficients.R
#
# Copies the modelled wound coefficients that sapfluxr ships (needle spacings
# of 7.5 and 8 mm, needle diameters of 1.0 to 2.0 mm, 2 s pulse) from the
# sapfluxrwound package, which models them. Spacings between the two are
# interpolated. Run from the package root with sapfluxrwound's source beside
# sapfluxr's:
#   Rscript data-raw/wound_coefficients.R

wound_pkg <- file.path("..", "sapfluxrwound")
grid <- utils::read.csv(file.path(wound_pkg, "inst", "extdata", "wound_coefficients_grid.csv"))
grid <- grid[grid$spacing_mm %in% c(7.5, 8), ]
version <- read.dcf(file.path(wound_pkg, "DESCRIPTION"), fields = "Version")[1]
grid$source <- paste("sapfluxrwound", version)
utils::write.csv(grid, file.path("inst", "extdata", "wound_coefficients_grid.csv"),
                 row.names = FALSE)
cat("Wrote", nrow(grid), "rows\n")
