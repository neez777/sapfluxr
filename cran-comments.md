## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.
* The possibly misspelled words in DESCRIPTION are cited authors (Bernal,
  Hatton, Kluitenberg), method names (Savitzky-Golay, Peclet number), "et al.",
  "dendrometer" (an instrument that measures stem diameter), "pre" (from
  "pre-pulse") and "selectable". All are spelled correctly.

## Test environments

* Windows 11 (local), R 4.6.2: `R CMD check --as-cran` with the CRAN incoming
  checks, including the remote ones.
* win-builder, R-release (R 4.6.2).
* win-builder, R-devel (2026-12-21 r91136).

## Notes for the reviewer

* The example data in `inst/extdata` are synthetic. The raw heat pulse example
  is stored gzipped, and `read_heat_pulse()` reads compressed files directly.
* All vignettes are evaluated when the package is built; they run on the
  bundled example data.
