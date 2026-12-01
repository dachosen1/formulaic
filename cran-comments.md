## Test environments
* local macOS (arm64), R 4.6.2, `R CMD check --as-cran`
* GitHub Actions R-CMD-check matrix: macOS-latest (R release), windows-latest (R release), ubuntu-latest (R devel, R release, R oldrel-1)

## R CMD check results

0 errors | 0 warnings | 1 note

* The single NOTE is local-only: `checking CRAN incoming feasibility` reported a connection timeout for https://www.gnu.org/licenses/gpl-3.0.en.html from inside a network-restricted sandbox. The URL is valid; all CI check jobs are green.

## Reverse dependencies

* getDTeval (Reverse Imports): its examples and vignette were run against this version of formulaic with no failures.
