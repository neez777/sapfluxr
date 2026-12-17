## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Test environments

* Windows 11 (local), R 4.6.2, Rtools 4.5: `R CMD check --as-cran` with the
  CRAN incoming checks, including the remote ones.
* win-builder, R-devel.

## Notes for the reviewer

* The package includes compiled C++ code (Rcpp) for one function,
  `model_wound_coefficients()`, which solves a two-dimensional heat model.
  Everything else is plain R.
* The example data in `inst/extdata` are synthetic. The raw heat pulse example
  is stored gzipped, and `read_heat_pulse()` reads compressed files directly.
* All vignettes are evaluated when the package is built; they run on the
  bundled example data.
