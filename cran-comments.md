## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.
* The possibly misspelled words in DESCRIPTION are cited authors (Bernal,
  Hatton, Kluitenberg), method names (Savitzky-Golay, Peclet number), "et al.",
  "dendrometer" (an instrument that measures stem diameter), "pre" (from
  "pre-pulse") and "selectable". All are spelled correctly.
* On win-builder the check of https://www.gnu.org/licenses/gpl-3.0 timed out
  connecting to www.gnu.org. The link is valid and passed the local remote URL
  check.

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
