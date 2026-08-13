# cran-comments

## Local release-candidate check

The exact final counts are recorded after rerunning `R CMD check` on the
release-candidate tarball.

The package is a new submission and an R port of the Python 'PyGSP' library
(BSD-3-Clause, EPFL LTS2). EPFL LTS2 is credited as a copyright holder in
Authors@R, and the original license is preserved in inst/COPYRIGHTS.

Optional Python interoperability functions (NetworkX and graph-tool via
'reticulate') are exercised only in tests that are skipped on CRAN.

## Publication gate

The GitHub repository and pkgdown URLs use the new `graphsp` name. Publish the
renamed repository and GitHub Pages site, then rerun URL, hosted, and
multi-platform checks before submission or tagging.
