## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Test environments

* Windows 11 (local), R 4.5.1, Rtools 4.5: `R CMD check --as-cran` with the
  CRAN incoming checks, including the remote ones.

## Notes for the reviewer

* The package includes compiled C++ code (Rcpp) for the heat pulse velocity
  kernels.
* The example data in `inst/extdata` are synthetic. The raw heat pulse example
  is stored gzipped, and `read_heat_pulse()` reads compressed files directly.
* All vignettes are evaluated when the package is built; they run on the
  bundled example data.
