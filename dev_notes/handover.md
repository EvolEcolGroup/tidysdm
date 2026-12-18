# tidysdm: handover

Updated 2026-12-18 (laptopX1gen14). For the next session: read this and
`summary.md` first. History is in `progress.md`; designs are in the topic
documents listed in `README.md`.

## Branches

- `cran-fixes-2026-12-18` (from `dev` at `3ebf09f9`, pushed): PR #120, the
  CRAN fixes for 1.1.0 (examples, WORDLIST, a3 link, version 1.1.0, NEWS
  summarised, cran-comments). Report: `cran_checks_2026-12-18.md`.

Other local branches (`main`, `repeat_stack`, `sample_time`,
`stack_explain`, `speed`, `codereview`) are not part of this job; `speed`
was merged in #116 and can be deleted.

## Next tasks

### 1. **P1** [review] Review and merge PR #120

- Read the new examples (list in `cran_checks_2026-12-18.md`) and the
  summarised NEWS. No dev version bump: the PR sets 1.1.0.

### 2. **P1** [claude] Remote checks, after #120 is merged

- `submit-to-cran` skill, step 9, asking Andrea before each: push a
  `cran_submission` branch from `dev`; `rhub::rhub_check(branch =
  "cran_submission", platforms = c("linux", "m1-san", "macos-arm64",
  "windows"))` (`.github/workflows/rhub.yaml` exists, but must be on the
  default branch, `dev`); `devtools::check_win_devel()` and
  `devtools::check_mac_release()` (results by email to Andrea).
- Then fill in the test environments and results in `cran-comments.md`
  (still says "remote checks to be added").
- Done when cran-comments is complete; Andrea submits
  (`devtools::submit_cran()`), then tags the release and bumps to
  `1.1.0.9000`.

### 3. **P3** [andrea] Source of the `horses` data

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
