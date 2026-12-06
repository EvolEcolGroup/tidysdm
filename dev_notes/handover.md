# tidysdm: handover

Updated 2026-12-06 (laptopX1). For the next session: read this and
`summary.md` first. History is in `progress.md`; designs are in the topic
documents listed in `README.md`.

## Branches

| branch | purpose | base | pushed | merged |
|---|---|---|---|---|
| `speed` | speed-ups across the package, with the review | `dev` | yes | yes: PR #116, squashed as `3176bdfb` (6 Dec) |
| `speed_review` | review fixes, tests and report for PR #116 | `speed` at `0a464692` | yes, as `speed` | yes, with `speed` |
| `predict_fixes` | fixes of bugs dev also had (maxnet `NA` rows, `predict_raster()` files, `horses` docs) | `dev` at `3176bdfb` | yes | no (its PR into `dev`) |
| `predict_fixes_speed` | the first version of `predict_fixes`, on `speed` | `speed` at `9d0e0a74` | no (local) | superseded |

All live in the laptop's clone `/media/andrea/annex/git/tidysdm`; the
worktrees are in `/media/andrea/annex/tmp/claude/tidysdm/` (`review` for
`speed_review`, `fixes` for `predict_fixes`).

`predict_fixes` was first built on `speed` (now `predict_fixes_speed`).
As #116 was squashed, its commits were replayed onto `dev` with
`git cherry-pick` (Andrea's choice, 6 Dec), with the same code:
`ff5306c5` (maxnet `NA` rows) and `25173d26` (its docs), `eeebdeb2`
(`predict_raster(filename = )`), `db3be371` (no empty category table) and
`fbbcfa67` (its test), `371d6784` (`horses` docs), then the notes and the
version bump (1.0.4.9010). A separate agent checked the two code fixes
(tests fail before and pass after; complete-row and in-memory outputs
identical to before; files read back as the returned raster) and found the
case fixed in `db3be371`.

## Next tasks

### 1. **P1** [review] Review, then merge the PR of `predict_fixes`

- **Branch:** `predict_fixes`, PR into `dev` (version already bumped to
  1.0.4.9010; NEWS items under the development heading).
- **Do:** Andrea reviews and merges; fix CI or CodeRabbit points with new
  commits (never a rewrite).
- **Check:** `NOT_CRAN=true Rscript -e 'devtools::test()'` (905 tests pass
  on the same code before the replay, `73fec9ca`), lint and examples (pass
  there too); the 4 vignettes rendered on `caa619f7` (the later commits
  change nothing they run), 6 Dec.
- **Done when:** the PR is merged.

### 2. **P3** [andrea] Source of the `horses` data

- Andrea is asking the authors of the data (6 Dec). `horses` comes from
  `data-raw/data_files/example_horses.csv` (built by
  `data-raw/make_data/create_horses.R`), whose ids (e.g. `DB05306`) point to
  a radiocarbon database that nothing in the repository names. Once Andrea
  gives it, add `@source` (and a reference) to `horses` in
  `R/datasets_docs.R`, then `devtools::document()`.

### 3. **P3** [cleanup] Worktrees, branches and scratch

- Move `data-raw/code_review.md` to `dev_notes/` with `git mv`, and add it
  to `README.md` (on a branch from `dev`).
- Remove the worktrees `dev`, `speed`, `review`, `check` in
  `/media/andrea/annex/tmp/claude/tidysdm/` (`git worktree remove`, from
  `/media/andrea/annex/git/tidysdm`), and `fixes` once the PR of
  `predict_fixes` is merged; then delete the local branches `speed_review`
  and `predict_fixes_speed` (git refuses while a worktree has them checked
  out; `git branch -D`, as their commits reached `dev` squashed or
  replayed); then delete the rest of that folder (about 120 MB): the
  libraries `lib_*`, the sources `src_*/`, the outputs `cmp/`, `cov/`,
  `bench*/`, `vign_out*/` and the logs.

## Backlog

- `predict_raster(stars, filename = )`: the stars attribute is named after
  the file (e.g. `file3097b9f3d0b33.tif`) instead of `mean` or
  `binary_mean` (as before `predict_fixes`; found by the verifying agent).

- The example objects `lacerta_ensemble` and `lacerta_rep_ens` were fitted
  with an older tidysdm: parsnip keeps the class post-processing in each
  fitted model, and their maxent members' old one labels `NA` rows
  "background" (ensemble predictions are not affected; models fitted now
  keep `NA`). Refitting them (`data-raw/make_data/`) would update it.

- `extrapol_mess()`: block sizes assume 4 copies of the output; pass a
  larger `n` to `terra::writeStart()` if very large rasters run out of memory
  (see the report).
