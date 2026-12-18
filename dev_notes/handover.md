# tidysdm: handover

Updated 2026-12-18 (laptopX1gen14), after the remote checks. For the next session: read this and
`summary.md` first. History is in `progress.md`; designs are in the topic
documents listed in `README.md`.

## Branches

- `cran-comments-1.1.0` (from `dev` at `c1528d93`, pushed): cran-comments
  with the remote results, and these notes. PR into `dev`; no version bump
  (only files in `.Rbuildignore`).
- `cran_submission` (on GitHub, = `dev` at `c1528d93`): the commit checked
  by R-hub and win-builder. Delete it after the release is tagged.

Other branches on GitHub, kept by Andrea (18 Dec): `repeat_stack`,
`sample_time`, `stack_explain`, `update_vignette1_2` (collaborators' or
unfinished work).

## Next tasks

### 1. **P1** [review] Merge the cran-comments PR

### 2. **P1** [andrea] Submit 1.1.0 to CRAN

- From `dev` after the PR: `devtools::submit_cran()`, then confirm the
  email from CRAN. Local check, R-hub (4 platforms) and win-builder are
  clean; mac-builder was down (HTTP 502), R-hub covers macOS.
- After acceptance: tag the release (`usethis::use_github_release()`),
  merge `dev` into `main` if that is the release practice, bump to
  `1.1.0.9000` (`usethis::use_dev_version()`), delete `cran_submission`.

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
