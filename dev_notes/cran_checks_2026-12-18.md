# CRAN pre-submission checks, 18 December 2026

Checks run with the `submit-to-cran` skill on `dev` at `3ebf09f9`
(version 1.0.4.9011; CRAN has 1.0.4), on laptopX1gen14 (Ubuntu 26.04,
R 4.5, GDAL from the system).

## Summary

**Not ready yet.** Four commits are on `cran-fixes-2026-12-18`: three
fixes, one of them blocking (examples), and the release version (1.1.0, as
Andrea decided). The NEWS layout and cran-comments still need your
decision. With the fixes, `R CMD check --as-cran`
gives 0 errors and 0 warnings. The notes left are listed under "Ignored" below.

| Step | Result |
|---|---|
| Docs up to date (`document()`) | OK, nothing regenerated |
| Spelling | 9 valid words, added to WORDLIST (fixed) |
| URLs (`urlchecker`) | OK |
| `@returns` | OK, all 71 pages |
| `@examples` | 26 exported pages had none (fixed) |
| Non-ASCII in R code | only `Rödder` in roxygen comments; PDF manual builds |
| Data compression | OK |
| Leftover top-level files | none |
| `R CMD check --as-cran` | 0 errors, 0 warnings; on the branch (at `ccf0790d`) only the 403 URLs and the local V8 notes are left |

## Fixed on `cran-fixes-2026-12-18`

- `42a0ea90` spelling: Anolis, Bimini, deduplicates, Engler, ENMTools,
  Grinnellian, quosure, Rödder and VIFs added to `inst/WORDLIST`. The
  `tests/spelling.R` test gave a NOTE in R CMD check because its output
  differed from `spelling.Rout.save`.
- `ae76f62d` examples on the 26 help pages of exported functions that had
  none, and a NEWS line. **Please read them** (new text): `add_member`,
  `add_repeat`, `check_sdm_presence`, `clamp_predictors`,
  `control_ensemble`, `extrapol_mess`, `filter_collinear`,
  `filter_high_cor`, `gam_formula`, `grid_cellsize`, `grid_offset`,
  `niche_overlap`, `predict_raster`, `predict.simple_ensemble`,
  `prob_metrics_sf`, `recipe.sf`, `repeat_ensemble`, `sample_background`,
  `sample_background_time`, `sample_pseudoabs`, `sample_pseudoabs_time`,
  `simple_ensemble`, `thin_by_cell`, `thin_by_cell_time`, `thin_by_dist`,
  `thin_by_dist_time`.
  - They use the package data (`lacerta`, `lacerta_ensemble`, the
    `extdata` rasters and `lacerta_thin_all_vars.rds`) and
    `workflowsets::two_class_res`. The `*_time()` examples build a small
    8 x 8 raster with three dates (`terra::time()`), so they do not need
    `pastclim`.
  - Each runs in under 0.5 s, with no warnings except `filter_high_cor()`,
    which warns that it is deprecated (deliberately).
  - The `repeat_ensemble`/`add_repeat` examples add `lacerta_ensemble`
    twice, as there is a single simple ensemble in the data.
- `6f51b745` version 1.1.0 (Andrea's decision) and NEWS heading
  `# tidysdm 1.1.0`.
- `ccf0790d` vignette `a3_troubleshooting`: the link to the Cross Validated
  answer was written `StackOverflow[url]` and showed as plain text; now
  `[Cross Validated](url)`.

## Needs your decision

1. **NEWS.md**: the 1.1.0 section is about 225 lines. As for pastclim
   2.3.0 (#122), consider grouping it (new features, changed results,
   speed-ups, bug fixes) with a short summary at the top.
2. **cran-comments.md**: still describes 1.0.4 (the `xgboost` fix, test
   environments on ubuntu-20.04, macOS "currently broken"). Draft:

   ```
   ## Test environments
   - local: Ubuntu 26.04, R 4.5.x
   - R-hub: linux, m1-san, macos-arm64, windows (R-devel)
   - win-builder: R-devel
   - mac-builder: R-release

   ## R CMD check results
   0 errors | 0 warnings | 0 notes

   ## Changes from previous version
   This release speeds up most functions (sampling, thinning, collinearity
   filters, prediction on rasters), adds `glm_quad_fit()`, fixes several
   bugs, and adds examples to all exported functions.

   The URLs https://stackoverflow.com/ and
   https://stats.stackexchange.com/questions/576273/... return 403 to
   automated checks, but work in a browser.
   ```

   Fill in the environments and results from the remote checks (step 9).

## Ignored false positives

- `https://stackoverflow.com/` (README.md) and
  `https://stats.stackexchange.com/questions/576273/...` (vignette a3):
  403 in CRAN's incoming check. Stack Exchange blocks bots; both open in a
  browser. Either keep them with the line in cran-comments above, or drop
  the README link (pastclim's cran-comments dropped its stackoverflow note
  in #124 after removing the link).
- "Version contains large components (1.0.4.9011)": gone with 1.1.0.
- "Skipping checking math rendering: package 'V8' unavailable": local
  only (V8 is not installed here); CRAN has it.

## Also noticed (not blocking)

- `R/prob_metrics.R`: "are are not relevant for SDMs" (doubled word, shows
  in `?prob_metrics_sf`).
- The `horses` data still have no `@source` (handover task 1).

## Commands to re-run once the branch is merged

```r
devtools::document()
spelling::spell_check_package()
source("~/.claude/skills/submit-to-cran/scripts/doc_checks.R")
check_examples_in_documentation("tidysdm", error = FALSE, skip_internal = TRUE)
devtools::check(remote = TRUE, manual = TRUE)
```

Then the remote checks (R-hub, win-builder, mac-builder), with the
`cran_submission` branch.
