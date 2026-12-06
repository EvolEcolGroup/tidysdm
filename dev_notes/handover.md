# tidysdm: handover

Updated 2026-12-06 (laptopX1). For the next session: read this and
`summary.md` first. History is in `progress.md`; designs are in the topic
documents listed in `README.md`.

## Branches

| branch | purpose | base | pushed | merged |
|---|---|---|---|---|
| `speed` | speed-ups across the package | `dev` | yes | no (PR #116) |
| `speed_review` | review fixes, tests and report for PR #116 | `speed` at `0a464692` | yes, as `speed` (all three rounds, 6 Dec) | no |

`speed_review` lives in the laptop's clone `/media/andrea/annex/git/tidysdm`
(worktree `/media/andrea/annex/tmp/claude/tidysdm/review`). Each round was
fast-forwarded into `speed`: fixes (`6a5a84f7`..`cd38e163`), CodeRabbit's
points (`8d51b14b`..`621c459f`), and tests for coverage (`d3ce1b68`..
`02dd63c3`), each followed by a notes commit. `speed_review` holds nothing
that `speed` lacks.

## Next tasks

### 1. **P1** [review] Review, then merge PR #116

- **Branch:** `speed` (PR #116) holds all review commits and the notes.
- **Read first:** `dev_notes/code_review_2026-12.md`.
- **Do:** Andrea ticks or reverts each commit (`git revert <hash>`, never a
  rewrite), checks CI and codecov on the PR (CodeRabbit reviews each push),
  then merges PR #116 into `dev` (the version is already bumped to
  1.0.4.9009). The decisions on bias sampling and `vif_step` are taken
  (accepted, 6 Dec), and Warren's I is fixed (`937d46ed`).
- **Check:** `NOT_CRAN=true Rscript -e 'devtools::test()'` (about 2 min);
  `lintr::lint_package()` with the branch installed (as CI does).
- **Done when:** PR #116 is merged.

### 2. **P2** [decide] `niche_overlap()` with missing values in different cells

- **Read first:** "Decision needed" in `dev_notes/code_review_2026-12.md`;
  `R/niche_overlap.R`; `dismo::nicheOverlap()` (its `mask = TRUE`).
- **Do:** if Andrea agrees, mask both rasters to the cells where both have
  values before scaling (in the in-memory and the block-wise paths), with a
  test comparing with `dismo::nicheOverlap()` values computed by hand
  (dismo is not a dependency), and a NEWS item; on `speed` before the merge,
  or on a branch from `dev` after it.
- **Done when:** decided, and done or documented.

### 3. **P2** [claude] `maxnet_predict()` and rows with `NA`

- **Branch:** new, from `dev` after PR #116 is merged.
- **Read first:** `maxnet_predict()` in `R/maxnet_fit.R`.
- **Do:** predict on complete rows only and return `NA` for the others (for
  both `type = "prob"` and `"class"`); test with `lacerta_ensemble` and
  `new_data` with `NA` in `bio05` (20 rows give 17 predictions now).
- **Done when:** `predict(lacerta_ensemble, new_data)` returns one row per
  row of `new_data`, with `NA` where predictors are missing.

### 4. **P3** [claude] `predict_raster(filename = )` loses names and categories

- **Branch:** new, from `dev` after PR #116 is merged.
- **Read first:** `pred_raster_core()` in `R/predict_raster.R`: names and
  categories are set on the raster object after `terra::writeStart()` has
  created the file (and before `writeStop()`), and do not reach the file:
  it has `lyr1`, `lyr2`, ... and no categories, for class and probability
  predictions alike (dev and `speed`; checked 6 Dec).
- **Do:** set names (and `set.cats()`) before `writeStart()`, or rewrite the
  file's metadata after `writeStop()`; test that `terra::rast(filename)`
  has the names and levels of the returned raster.
- **Done when:** the file reads back as the returned raster.

### 5. **P3** [claude] `horses` documentation

- See `summary.md`; `R/datasets_docs.R`, then `devtools::document()`.

### 6. **P3** [cleanup] After PR #116 is merged

- Move `data-raw/code_review.md` to `dev_notes/` with `git mv`, and add it
  to `README.md`.
- Remove the worktrees `dev`, `speed`, `review`, `check` in
  `/media/andrea/annex/tmp/claude/tidysdm/` (`git worktree remove`, from
  `/media/andrea/annex/git/tidysdm`); then delete the local branch
  `speed_review` (git refuses while the `review` worktree has it checked
  out); then delete the rest of that folder (about 80 MB): the libraries
  `lib_*`, the sources `src_tip*/`, the outputs `cmp/`, `cov/`, `bench*/`,
  `vign_out*/` and the logs.

## Backlog

- `extrapol_mess()`: block sizes assume 4 copies of the output; pass a
  larger `n` to `terra::writeStart()` if very large rasters run out of memory
  (see the report).
