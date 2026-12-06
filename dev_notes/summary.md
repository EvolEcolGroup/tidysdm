# tidysdm: summary

Updated 2026-12-06 (laptopX1). One section: the package's issue in
dramanica/claude_jobs, with the single list of its tasks. Its first
paragraph, status and next steps are copied into the issue
(`scripts/sync_issue.py`).

## tidysdm: dramanica/claude_jobs#19

Fixes and speed-ups for tidysdm (EvolEcolGroup/tidysdm): the review of the
speed PR #116, and fixes found while building tidyniches (claude_jobs#16).

**Status.** PR #116 (`speed`, with its review) was merged into `dev` on
6 Dec (squashed, `3176bdfb`). Three fixes of bugs dev also had are in the
PR of `predict_fixes` into `dev` (version 1.0.4.9010), waiting for
Andrea's review. Handover: `dev_notes/handover.md` on `predict_fixes`.

The PR itself is sound: in 90 cases its results match dev, or differ for
reasons now in NEWS (exact thresholds, which also fix dev's wrong
thresholds in 33 of 60 random cases). It is much faster for ensemble and
raster prediction (repeat ensemble 3.2 s to 0.1 s), thresholds and
thinning. The report is `dev_notes/code_review_2026-12.md`. Andrea
accepted the two changes that needed a decision (bias sampling seeds,
`vif_step` ties) and had `niche_overlap()` fixed: Warren's I, and rasters
with missing values in different cells (now as `dismo`). The new
tests found a bug
that dev has too (`predict_raster()` failed with several categorical
layers), now fixed on `speed`. Thinning 5,000 projected points takes 0.32 s
(PR before review: 9.6 s; dev: 3.0 s). On `predict_fixes`: ensemble
`predict()` with a maxent member no longer fails on rows with missing
predictors (they get `NA`), files written by `predict_raster()` keep layer
names, categories and time, and the `horses` docs give the sign of
`time_bp`.

**Next steps**
- [ ] **P1** [review] Review and merge the PR of `predict_fixes` into `dev` (maxent `NA` rows, `predict_raster()` files, `horses` docs; version 1.0.4.9010): done when merged.
- [ ] **P3** [andrea] Give the source of the `horses` data (Andrea is asking its authors; the radiocarbon database behind `data-raw/data_files/example_horses.csv`, ids such as `DB05306`), to cite in `R/datasets_docs.R`.
- [ ] **P3** [cleanup] Move `data-raw/code_review.md` to `dev_notes/`; remove the worktrees in `/media/andrea/annex/tmp/claude/tidysdm/` (`review`, `check`, `dev`, `speed` now; `fixes` once `predict_fixes` is merged), then delete the local branches `speed_review` and `predict_fixes_speed` and the rest of that folder (laptop, about 120 MB).

**Done**
- PR #116 (`speed`, with the review) merged into `dev`, squashed as `3176bdfb`, 6 Dec.
- Decisions on PR #116 (Andrea): bias sampling seeds accepted, with their own NEWS item (`0918e1ea`); `vif_step` ties accepted; Warren's I fixed to `1 - H^2 / 2` (`937d46ed`); `niche_overlap()` restricted to the cells both rasters share, as dismo (`50fa984c`); CodeRabbit's 2 points on it (`0008da85`, `865a0afb`), 6 Dec.
- Pre-existing bugs fixed on `predict_fixes` (from `dev`, replayed from `speed`): maxnet `NA` rows (`ff5306c5`, docs `25173d26`), `predict_raster(filename = )` metadata (`eeebdeb2`, follow-up `db3be371`, test `fbbcfa67`), `horses` docs (`371d6784`; the row count was already fixed in `f7fd9e69`); checked by a separate agent, 6 Dec.
- Tests for the PR's untested code (12 test commits, `make_glm_quad()` left to `.covrignore`): `d3ce1b68`..`02dd63c3` on `speed`, 6 Dec.
