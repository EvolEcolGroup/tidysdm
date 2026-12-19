# tidysdm: handover

Updated 2026-12-19 (laptopX1gen14), after the resubmission. For the next
session: read this and `summary.md` first. History is in `progress.md`;
designs are in the topic documents listed in `README.md`.

## Branches

- `cran_submission` (on GitHub, = `dev` at `c1528d93`): the commit checked
  by R-hub and win-builder for the first submission. Delete it after the
  release is tagged.
- `cran-checktime` (pushed, and local): merged as PR #122 (`8f8e1484`);
  delete it.

Other branches on GitHub, kept by Andrea (18 Dec): `repeat_stack`,
`sample_time`, `stack_explain`, `update_vignette1_2` (collaborators' or
unfinished work).

## Next tasks

### 1. **P1** [andrea] Wait for CRAN on 1.1.0, then tag and bump

- 1.1.0 was resubmitted on 19 Dec (in the pre-test queue at 12:22 CET),
  after the check-time rejection (`cran_checks_2026-12-18.md`). If the
  pre-test fails again, its log is under
  `https://win-builder.r-project.org/incoming_pretest/`.
- After acceptance: tag the release (`usethis::use_github_release()`),
  merge `dev` into `main` if that is the release practice, bump to
  `1.1.0.9000` (`usethis::use_dev_version()`), delete `cran_submission`
  and `cran-checktime`.
- Check time is close to the limit (win-builder 499 s + 33 s install):
  keep new tests and vignettes short, or skip them on CRAN.

### 2. **P3** [andrea] Source of the `horses` data

- Andrea is asking the authors of the data (6 Dec). `horses` comes from
  `data-raw/data_files/example_horses.csv` (built by
  `data-raw/make_data/create_horses.R`), whose ids (e.g. `DB05306`) point to
  a radiocarbon database that nothing in the repository names. Once Andrea
  gives it, add `@source` (and a reference) to `horses` in
  `R/datasets_docs.R`, then `devtools::document()`; a docs-only PR into
  `dev` (with the version bump).

## Backlog

- `predict_raster(stars, filename = )`: the stars attribute is named after
  the file (e.g. `file3097b9f3d0b33.tif`) instead of `mean` or
  `binary_mean` (as before `predict_fixes`; found by the verifying agent).

- `extrapol_mess()`: block sizes assume 4 copies of the output; pass a
  larger `n` to `terra::writeStart()` if very large rasters run out of memory
  (see the report).

- Vignette text that did not match its output before the regeneration (see
  `example_data.md`, open questions): a3 "error A is repeated 12 times"
  (output `A: x24`); the overview's "clear signal" for bio06.

- `?prob_metrics_sf`: "are are not relevant" (doubled word, in
  `R/prob_metrics.R`).
