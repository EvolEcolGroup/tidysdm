# CRAN pre-submission checks, 18 December 2026

Checks run with the `submit-to-cran` skill on `dev` at `3ebf09f9`
(version 1.0.4.9011; CRAN has 1.0.4), on laptopX1gen14 (Ubuntu 26.04,
R 4.5, GDAL from the system).

## Summary

**Ready for the remote checks** once `cran-fixes-2026-12-18` is merged:
three fixes (one blocking: examples), then version 1.1.0, a summarised NEWS
and new cran-comments, as Andrea decided. With the fixes, `R CMD check --as-cran`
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

## Decided (18 Dec)

- Version 1.1.0.
- NEWS.md: the 1.1.0 section is grouped and summarised (results that
  change, new features, speed, bug fixes, other changes).
- cran-comments.md: rewritten for 1.1.0, explaining the two 403 Stack
  Exchange URLs (kept). The test environments of the remote checks are
  still to be added. CRAN's checks of 1.0.4 are all OK (13 flavours), so
  the old "Issues with previous version" section is dropped.

## Remote checks (18 Dec, after #120 was merged as `c1528d93`)

- Branch `cran_submission` pushed from `dev` at `c1528d93`.
- R-hub (run 50392310039): linux, windows, macos-arm64, m1-san, all
  R-devel: Status OK. INFO only: installed size 5.4 MB (doc 3.0 MB, data
  1.1 MB); Imports includes 22 non-default packages (explained in
  cran-comments).
- win-builder R-devel (2026-12-17 r91109): Status OK, no notes; it did not
  flag the Stack Exchange URLs.
- mac-builder: not run. Its submission endpoint answered HTTP 502 three
  times (also to an empty request): a server problem. R-hub's macos-arm64
  and m1-san cover macOS.
- `cran-comments.md` filled in with these results (PR from
  `cran-comments-1.1.0`).

## Ignored false positives

- `https://stackoverflow.com/` (README.md) and
  `https://stats.stackexchange.com/questions/576273/...` (vignette a3):
  403 in CRAN's incoming check. Stack Exchange blocks bots; both open in a
  browser. Kept, and explained in cran-comments.md.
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

## Rejection of 19 Dec 2026: check time

The first submission of 1.1.0 failed the CRAN incoming pre-test with
"Overall checktime 12 min > 10 min" on Windows R-devel, although its status
was OK. Re-building the vignettes took 333 s, tests 110 s and examples 57 s.

- **Timings** (laptopX1gen14, 19 Dec): vignettes a2 52 s, tidysdm 24 s, a1
  17 s, a3 9 s; tests 30 s in all, of which `test_blockcv2rsample.R` 7.0 s
  and `test_explain_tidysdm.R` 4.5 s. win-builder was about 3.3 times slower.
- **Fix (Andrea agreed):** a1 and a2 became pkgdown-only articles
  (`vignettes/articles/`, in `.Rbuildignore`); `skip_on_cran()` on the two
  slowest test files; the README, `?tidysdm`, the overview and the
  troubleshooting vignettes now list the articles and say which are only
  online. Version stays 1.1.0. PR #122, squash-merged as `8f8e1484`.
- **Result:** win-builder R-devel OK, install 33 s plus check 499 s
  (vignettes 116 s, tests 70 s, examples 60 s): about a minute of margin, so
  do not add slow tests or vignettes before the next release.
- The `submit-to-cran` skill now checks the total check time.
