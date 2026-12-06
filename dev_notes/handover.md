# tidysdm: handover

Updated 2026-12-06 (laptopX1). For the next session: read this and
`summary.md` first. History is in `progress.md`; designs are in the topic
documents listed in `README.md`.

## Branches

No branch of this job is open. PR #118 (`refit_examples`, the example data
regenerated) was squash-merged into `dev` on 6 Dec (`f30ddd1e`, version
1.0.4.9011); its branch and the scratch folder are deleted. How the example
data are built and regenerated: `example_data.md`.

Other local branches (`main`, `repeat_stack`, `sample_time`,
`stack_explain`) track their remotes and are not part of this job.

## Next tasks

### 1. **P3** [andrea] Source of the `horses` data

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
