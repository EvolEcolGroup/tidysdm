# tidysdm: handover

Updated 2026-12-06 (laptopX1). For the next session: read this and
`summary.md` first. History is in `progress.md`; designs are in the topic
documents listed in `README.md`.

## Branches

| branch | purpose | base | pushed | merged |
|---|---|---|---|---|
| `speed` | speed-ups across the package | `dev` | yes | no (PR #116) |
| `speed_review` | review fixes and report for PR #116 | `speed` at `0a464692` | up to `cd38e163` (as `speed`, 6 Dec); the 9 commits after it and the notes are local | no |

`speed_review` lives in the laptop's clone `/media/andrea/annex/git/tidysdm`
(worktree `/media/andrea/annex/tmp/claude/tidysdm/review`). Its first round
was fast-forwarded into `speed` on 6 Dec; the second round (`8d51b14b` to
`621c459f`, CodeRabbit's points) and the notes commit after it are ahead of
`speed` and fast-forward onto it.

## Next tasks

### 1. **P1** [review] Push the second round, review, then merge PR #116

- **Branch:** `speed` (PR #116) holds the first 9 review commits
  (`6a5a84f7`..`cd38e163`); `speed_review` adds 9 more and the notes.
- **Read first:** `dev_notes/code_review_2026-12.md`.
- **Do:** with Andrea's go-ahead, `git push origin speed_review:speed` from
  the worktree (a fast-forward; CodeRabbit will review again). Andrea ticks
  or reverts each commit (`git revert <hash>`, never a rewrite), takes the
  two decisions below, then merges PR #116 into `dev` (the version is
  already bumped to 1.0.4.9009).
- **Check:** `NOT_CRAN=true Rscript -e 'devtools::test()'` (about 2 min);
  `lintr::lint_package()` with the branch installed (as CI does).
- **Done when:** PR #116 is merged.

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

### 5. **P2** [claude] Tests for the PR's untested code

- **Branch:** `speed` (after the push above), one commit per area.
- **Read first:** "Test coverage" in `dev_notes/code_review_2026-12.md`;
  codecov's comment on PR #116 lists the missing lines.
- **Do:** tests in the existing test files, few and fast, for the quadratic
  GLM of `sdm_spec_glm()`, `predict_raster()`, `niche_overlap()`,
  `boyce_cont()`, `filter_vif.R`, `add_repeat()`, `confusion_matrix_df.R`.
- **Done when:** codecov's patch and project checks pass on PR #116, or
  Andrea accepts the lower coverage.

### 6. **P2** [claude] `maxnet_predict()` and rows with `NA`

- **Branch:** new, from `dev` after PR #116 is merged.
- **Read first:** `maxnet_predict()` in `R/maxnet_fit.R`.
- **Do:** predict on complete rows only and return `NA` for the others (for
  both `type = "prob"` and `"class"`); test with `lacerta_ensemble` and
  `new_data` with `NA` in `bio05` (20 rows give 17 predictions now).
- **Done when:** `predict(lacerta_ensemble, new_data)` returns one row per
  row of `new_data`, with `NA` where predictors are missing.

### 7. **P3** [claude] `horses` documentation

- See `summary.md`; `R/datasets_docs.R`, then `devtools::document()`.

### 8. **P3** [cleanup] After PR #116 is merged

- Move `data-raw/code_review.md` to `dev_notes/` with `git mv`, and add it
  to `README.md`.
- Delete the local branch `speed_review`, and in
  `/media/andrea/annex/tmp/claude/tidysdm/` the worktrees `dev`, `speed`,
  `review`, `check` (`git worktree remove`, from
  `/media/andrea/annex/git/tidysdm`), the libraries `lib_*`, the sources
  `src_tip3/`, the outputs `cmp/`, `bench*/`, `vign_out*/` and the logs.

## Backlog

- `extrapol_mess()`: block sizes assume 4 copies of the output; pass a
  larger `n` to `terra::writeStart()` if very large rasters run out of memory
  (see the report).
