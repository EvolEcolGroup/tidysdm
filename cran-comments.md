## Test environments
- local: Ubuntu 26.04, R 4.5
- (remote checks to be added: R-hub, win-builder, mac-builder)

## R CMD check results

0 errors | 0 warnings | 1 note

* The CRAN incoming check reports two URLs as (possibly) invalid, with
  status 403: https://stackoverflow.com/ (README.md) and
  https://stats.stackexchange.com/questions/576273/gam-model-warning-message-step-failure-in-theta-estimation
  (vignette `a3_troubleshooting`). Both open in a browser: Stack Exchange
  sites refuse automated requests.

## Changes from previous version

This release makes most functions much faster (sampling, thinning,
collinearity filters, ensemble and raster prediction), adds quadratic GLMs to
`sdm_spec_glm()`, fixes a number of bugs (some of which change results, as
listed in NEWS.md), and adds examples to the help pages of all exported
functions.
