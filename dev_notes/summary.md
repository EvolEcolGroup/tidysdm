# tidysdm: summary

Updated 2026-12-06 (laptopX1). One section: the package's issue in
dramanica/claude_jobs, with the single list of its tasks. Its first
paragraph, status and next steps are copied into the issue
(`scripts/sync_issue.py`).

## tidysdm: dramanica/claude_jobs#19

Fixes and speed-ups for tidysdm (EvolEcolGroup/tidysdm): the review of the
speed PR #116, and fixes found while building tidyniches (claude_jobs#16).

**Status.** PR #116 (`speed` into `dev`) is reviewed, and all review
commits are on `speed` (three rounds, the last pushed 6 Dec): fixes,
CodeRabbit's 10 points, and tests that raise the coverage of the PR's new
lines from 88.5% to 96.7% (local covr). Tests, lint, examples and vignettes
pass; thinning 5,000 projected points takes 0.32 s (PR before review: 9.6 s;
dev: 3.0 s). Handover: `dev_notes/handover.md` on `speed`.

The PR itself is sound: in 90 cases its results match dev, or differ for
reasons now in NEWS (exact thresholds, which also fix dev's wrong
thresholds in 33 of 60 random cases). It is much faster for ensemble and
raster prediction (repeat ensemble 3.2 s to 0.1 s), thresholds and
thinning. The report is `dev_notes/code_review_2026-12.md`. Andrea
accepted the two changes that needed a decision (bias sampling seeds,
`vif_step` ties) and had Warren's I in `niche_overlap()` fixed. The new
tests found a bug
that dev has too (`predict_raster()` failed with several categorical
layers), now fixed on `speed`, and a limitation left for later (files
written by `predict_raster()` lose layer names and categories). The
tidyniches items below are not started.

**Next steps**
- [ ] **P1** [review] Review the review commits on `speed` (report: `dev_notes/code_review_2026-12.md`; tick or revert each), check CI and codecov on PR #116, then merge PR #116 into `dev`: done when merged.
- [ ] **P2** [decide] `niche_overlap()` scales each raster over its own cells, then sums over the cells where both have values; `dismo::nicheOverlap()` first masks both to the shared cells (lacerta present vs future: I 0.96529 vs 0.96505; same in dev). Options: mask as dismo; keep and document. Recommended: mask, because the indices then compare two distributions on the same cells.
- [ ] **P2** [claude] Fix `maxnet_predict()`, which drops rows with `NA` predictors, so that ensemble `predict()` fails on them: branch from `dev` after PR #116; done when such rows get `NA`.
- [ ] **P3** [claude] Fix `predict_raster(filename = )`, whose file has no layer names (`lyr1`, ...) and no categories for class predictions (dev too): branch from `dev` after PR #116; done when `terra::rast(filename)` matches the returned raster.
- [ ] **P3** [claude] Fix the `horses` documentation (`R/datasets_docs.R`): it says "An `tibble` with 1,297 rows" (copied from `lacerta`), but the data have 788 rows, and it gives no source. Done when the Rd matches the data.
- [ ] **P3** [cleanup] After PR #116 is merged: move `data-raw/code_review.md` to `dev_notes/`, remove the review worktrees in `/media/andrea/annex/tmp/claude/tidysdm/`, then delete the local branch `speed_review` and the rest of that folder (laptop, about 80 MB).

**Done**
- Decisions on PR #116 (Andrea): bias sampling seeds accepted, with their own NEWS item (`0918e1ea`); `vif_step` ties accepted; Warren's I fixed to `1 - H^2 / 2` (`937d46ed`), 6 Dec.
- Tests for the PR's untested code (12 test commits, `make_glm_quad()` left to `.covrignore`): `d3ce1b68`..`02dd63c3` on `speed`, 6 Dec.
