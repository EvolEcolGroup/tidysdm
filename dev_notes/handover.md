# tidysdm: handover

Updated 2026-12-21 (laptopX1gen14), after the 1.1.0 release. For the next
session: read this and `summary.md` first. History is in `progress.md`;
designs are in the topic documents listed in `README.md`.

## Branches

- `main`: at `v1.1.0` (`ff741b49`).
- `dev`: at `1.1.0.9000`.

Other branches on GitHub, kept by Andrea (18 Dec): `repeat_stack`,
`sample_time`, `stack_explain`, `update_vignette1_2` (collaborators' or
unfinished work).

## Next tasks

### 1. **P3** [andrea] Source of the `horses` data

- Andrea is asking the authors of the data (6 Dec). `horses` comes from
  `data-raw/data_files/example_horses.csv` (built by
  `data-raw/make_data/create_horses.R`), whose ids (e.g. `DB05306`) point to
  a radiocarbon database that nothing in the repository names. Once Andrea
  gives it, add `@source` (and a reference) to `horses` in
  `R/datasets_docs.R`, then `devtools::document()`; a docs-only PR into
  `dev` (with the version bump).

## Notes for future PRs

- CRAN check time is close to the 10-minute Windows limit (win-builder 499 s
  + 33 s install on 19 Dec): keep new tests and vignettes short, or skip them
  on CRAN.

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
