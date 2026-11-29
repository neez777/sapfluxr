## R CMD check results

0 errors | 0 warnings | 1 note

## Test environments

* Windows 11 (local), R 4.5.1, TinyTeX, Rtools 4.5
* win-builder R-release (R 4.6.0, 2026-06-15) — 0 errors, 0 warnings, 1 note

## Notes

**NOTE: New submission**
This is a new submission to CRAN.

## R-devel note (transient)

A separate win-builder R-devel check reported:

  Packages required but not available: 'yaml', 'Rcpp'

Both 'yaml' and 'Rcpp' are established CRAN packages and were available on the
R-release win-builder where the package installed and checked cleanly. This is
a known transient condition on win-builder R-devel when binary packages for the
daily build have not yet been compiled.

## Package details

The package includes compiled C++ code (Rcpp), compiled cleanly on win-builder
with GCC 14.3.0 (g++ -std=gnu++20). Tested on Windows with Rtools 4.5.

The installed package size on local Windows is approximately 14.5 Mb (vignette
HTML output from 9 vignettes and bundled raw logger example data in
inst/extdata). The win-builder R-release size check reported OK with no note.
