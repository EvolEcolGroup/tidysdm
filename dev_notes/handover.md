# tidysdm: handover

Updated 2026-12-06 (laptopX1). For the next session: read this and
`summary.md` first. History is in `progress.md`; designs are in the topic
documents listed in `README.md`.

## Branches

No branch of this job is open. PR #116 (`speed`, with the review branch
`speed_review`) and PR #117 (`predict_fixes`) were squash-merged into `dev`
on 6 Dec (`3176bdfb`, `c705622e`; version 1.0.4.9010), and their branches,
local and remote, are deleted, as are the worktrees and scratch files in
`/media/andrea/annex/tmp/claude/tidysdm/`. `notes_wrapup` (these notes, and
the October review moved into `dev_notes/`) is a notes-only PR into `dev`.

Andrea's own local branches in `/media/andrea/annex/git/tidysdm` were left
alone: `boyce_window` and `initial_split_strategy` (merged, remotes gone;
the checkout is on the latter) and a local `dev` 78 commits behind
`origin/dev`.

## Next tasks

### 1. **P3** [andrea] Source of the `horses` data

- Andrea is asking the authors of the data (6 Dec). `horses` comes from
  `data-raw/data_files/example_horses.csv` (built by
  `data-raw/make_data/create_horses.R`), whose ids (e.g. `DB05306`) point to
  a radiocarbon database that nothing in the repository names. Once Andrea
  gives it, add `@source` (and a reference) to `horses` in
  `R/datasets_docs.R`, then `devtools::document()`; a docs-only PR into
  `dev` (with the version bump).

### 2. **P3** [claude] Refit the example ensembles

- **Why:** parsnip keeps the class post-processing in each fitted model.
  The maxent members of `lacerta_ensemble` (1) and `lacerta_rep_ens` (3)
  were fitted with an older tidysdm, whose post-processing labels `NA`
  rows "background"; models fitted now keep `NA` (#117). Ensemble
  predictions are not affected (they classify the ensemble probability).
- **Do:** on a branch from `dev`, rerun the scripts in `data-raw/make_data/`
  that build them (`create_lacerta_data.R`, `example_repeated_ensemble.R`),
  with the current tidysdm installed. The second saves
  `inst/extdata/lacerta_rep_ens.rds`, but the package ships
  `data/lacerta_rep_ens.rda`: save it with `usethis::use_data()` instead,
  and check whether the `.rds` is still used; check that tests, examples and
  vignettes still pass (predictions change slightly if the refit is not
  identical: compare them), NEWS item, version bump.
- **Done when:** merged, and
  `predict(lacerta_ensemble$workflow[[4]], new_data_with_NA, type = "class")`
  gives `NA` for the incomplete rows.

## Backlog

- `predict_raster(stars, filename = )`: the stars attribute is named after
  the file (e.g. `file3097b9f3d0b33.tif`) instead of `mean` or
  `binary_mean` (as before `predict_fixes`; found by the verifying agent).

- `extrapol_mess()`: block sizes assume 4 copies of the output; pass a
  larger `n` to `terra::writeStart()` if very large rasters run out of memory
  (see the report).
