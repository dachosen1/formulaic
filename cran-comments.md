## Test environments
* local macOS (arm64), R 4.6.2, data.table 1.18.6, `R CMD check --as-cran --no-manual`
* GitHub Actions R-CMD-check matrix: macOS-latest (R release, oldrel-1), windows-latest (R release, oldrel-1), ubuntu-latest (R devel, release, oldrel-1, oldrel-2, oldrel-4 and R 4.1), plus data.table CRAN release, development and oldest (1.14.0) jobs

## R CMD check results

0 errors | 0 warnings | 0 notes

* The PDF manual was not built locally because no LaTeX installation was available; the HTML manual and all Rd files check cleanly.

## Reverse dependencies

* getDTeval (Reverse Imports, 0.0.2): `R CMD check` was run against this version of formulaic with no errors or warnings.
