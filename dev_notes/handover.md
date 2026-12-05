# tidysdm: handover

Updated 2026-12-05 (laptopX1). For the next session: read this and
`summary.md` first. History is in `progress.md`; designs are in the topic
documents listed in `README.md`.

## Branches

| branch | purpose | base | pushed | merged |
|---|---|---|---|---|
| `speed` | speed-ups across the package | `dev` | yes | no (PR #116) |
| `speed_review` | review fixes and report for PR #116 | `speed` at `0a464692` | no (laptop only) | no |

`speed_review` lives in the laptop's clone `/media/andrea/annex/git/tidysdm`
and is checked out in the worktree
`/media/andrea/annex/tmp/claude/tidysdm/review`.

## Next tasks

### 1. **P1** [review] Review `speed_review`, then push it to `speed`

- **Branch:** `speed_review` (exists, local).
- **Read first:** `dev_notes/code_review_2026-12.md`.
- **Do:** Andrea ticks or reverts each commit (`git revert <hash>`, never a
  rewrite). With the go-ahead, fast-forward `speed` to it
  (`git push origin speed_review:speed`), which updates PR #116.
- **Check:** `NOT_CRAN=true Rscript -e 'devtools::test()'` (about 2 min);
  `lintr::lint_package()` with the branch installed (as CI does).
- **Done when:** PR #116 holds the commits and CI passes.

### 2. **P1** [decide] Seeds of `sample_background(method = "bias")`

- **Read first:** "Findings not fixed" in `dev_notes/code_review_2026-12.md`.
- **Do:** if Andrea wants parity, replace the exponential-key sampler in
  `sample_background_xy()` (`R/sample_background.R`) by
  `sample(cell_id, n, prob = bias)` and drop the NEWS sentence.
- **Done when:** decided, and the NEWS item matches.

### 3. **P2** [decide] `vif_step` with exactly collinear variables

- **Read first:** the report, as above; `vif_from_cor()` in `R/filter_vif.R`.
- **Done when:** decided; nothing to do if accepted.

### 4. **P2** [decide] Warren's I in `niche_overlap()`

- See the item in `summary.md`; `R/niche_overlap.R` (rewritten in PR #116,
  same formula).

### 5. **P2** [claude] `maxnet_predict()` and rows with `NA`

- **Branch:** new, from `dev` after PR #116 is merged.
- **Read first:** `maxnet_predict()` in `R/maxnet_fit.R`.
- **Do:** predict on complete rows only and return `NA` for the others (for
  both `type = "prob"` and `"class"`); test with `lacerta_ensemble` and
  `new_data` with `NA` in `bio05` (20 rows give 17 predictions now).
- **Done when:** `predict(lacerta_ensemble, new_data)` returns one row per
  row of `new_data`, with `NA` where predictors are missing.

### 6. **P3** [claude] `horses` documentation

- See `summary.md`; `R/datasets_docs.R`, then `devtools::document()`.

### 7. **P3** [cleanup] Old notes

- Move `data-raw/code_review.md` (on `dev`) to `dev_notes/` with `git mv`,
  and add it to `README.md`.

### 8. **P3** [cleanup] Laptop scratch

- In `/media/andrea/annex/tmp/claude/tidysdm/`: worktrees `dev`, `speed`,
  `review` (`git worktree remove`, from `/media/andrea/annex/git/tidysdm`;
  the branch stays), libraries `lib_old`, `lib_new`, `lib_rev`, `lib_rev2`,
  `lib_tip`, comparison outputs `cmp/`, `bench/`, `bench2/`. Keep `review`
  until `speed_review` is pushed.

## Backlog

- `extrapol_mess()`: block sizes assume 4 copies of the output; pass a
  larger `n` to `terra::writeStart()` if very large rasters run out of memory
  (see the report).
