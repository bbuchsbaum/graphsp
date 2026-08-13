# cran-comments

## Local release-candidate check

0 errors | 1 warning | 2 notes

The warning comes from the installed R framework header
`R_ext/Boolean.h`: Homebrew Clang 20 does not recognize that header's
`-Wfixed-enum-extension` diagnostic group. The package's own C++ sources
compile and install successfully.

The notes record that this is a new submission and that the local check could
not verify the current time. The pkgdown URL briefly returned 404 while GitHub
Pages was being published; it is now live and should be rechecked by the hosted
release gate.

The package is a new submission and an R port of the Python 'PyGSP' library
(BSD-3-Clause, EPFL LTS2). EPFL LTS2 is credited as a copyright holder in
Authors@R, and the original license is preserved in inst/COPYRIGHTS.

Optional Python interoperability functions (NetworkX and graph-tool via
'reticulate') are exercised only in tests that are skipped on CRAN.

## Hosted release gate

The renamed GitHub repository and pkgdown site are live. On commit `fbfbf22`,
GitHub Actions checks passed on Linux, Windows, and macOS; the pkgdown build and
PyGSP parity suite also passed. The local website-dependency cleanup in
DESCRIPTION was checked after that commit and must receive the same hosted gates
when it is published, before submission or tagging.
