## Test environments
- local: Ubuntu 26.04, R 4.5
- win-builder: R-devel
- R-hub: linux (R-devel), windows (R-devel), macos-arm64 (R-devel),
  m1-san (R-devel, sanitizers)
- GitHub Actions: ubuntu (devel, release, oldrel-1), windows (release),
  macOS (release); and ubuntu (release) without Suggests

## R CMD check results

0 errors | 0 warnings | 0 notes

* Locally, the CRAN incoming check reported two URLs as (possibly) invalid,
  with status 403: https://stackoverflow.com/ (README.md) and
  https://stats.stackexchange.com/questions/576273/gam-model-warning-message-step-failure-in-theta-estimation
  (vignette `a3_troubleshooting`). Both open in a browser: Stack Exchange
  sites refuse automated requests. win-builder did not report them.
* R-hub reports, as INFO, that Imports includes 22 non-default packages:
  tidysdm builds on the tidymodels framework and on the spatial packages
  (sf, terra, stars), all of which it uses directly.

## Changes from previous version

This release makes most functions much faster (sampling, thinning,
collinearity filters, ensemble and raster prediction), adds quadratic GLMs to
`sdm_spec_glm()`, fixes a number of bugs (some of which change results, as
listed in NEWS.md), and adds examples to the help pages of all exported
functions.
