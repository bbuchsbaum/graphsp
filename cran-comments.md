# cran-comments

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Notes

* Suggested package 'albersdown' (used only for optional vignette theming,
  guarded by requireNamespace()) is not on CRAN; it is available from the
  repository declared in Additional_repositories
  (<https://bbuchsbaum.r-universe.dev>).

* The package is an R port of the Python 'PyGSP' library (BSD-3-Clause,
  EPFL LTS2). EPFL LTS2 is credited as copyright holder in Authors@R and
  the original license is preserved in inst/COPYRIGHTS.

* Optional Python interoperability functions (NetworkX / graph-tool via
  'reticulate') are exercised only in tests that are skipped on CRAN.

## Test environments

* local macOS (arm64), R release
* win-builder (devel and release)
* macOS builder
* R-hub (Linux, Windows)
