# tidysdm: summary

Updated 2026-12-06 (laptopX1). One section: the package's issue in
dramanica/claude_jobs, with the single list of its tasks. Its first
paragraph, status and next steps are copied into the issue
(`scripts/sync_issue.py`).

## tidysdm: dramanica/claude_jobs#19

Fixes and speed-ups for tidysdm (EvolEcolGroup/tidysdm): the review of the
speed PR #116, and fixes found while building tidyniches (claude_jobs#16).

**Status.** PR #116 (`speed` into `dev`) is reviewed: 9 review commits are
on `speed` (pushed 6 Dec; CI passes except codecov), and 9 more, fixing the
10 points CodeRabbit raised on them, are on the local branch `speed_review`,
awaiting the go-ahead to push; tests, lint, examples and vignettes pass.
Thinning 5,000 projected points takes 0.32 s (PR before review: 9.6 s; dev:
3.0 s). Handover: `dev_notes/handover.md` on `speed_review`.

The PR itself is sound: in 90 cases its results match dev, or differ for
reasons now in NEWS (exact thresholds, which also fix dev's wrong
thresholds in 33 of 60 random cases). It is much faster for ensemble and
raster prediction (repeat ensemble 3.2 s to 0.1 s), thresholds and
thinning. The report is `dev_notes/code_review_2026-12.md`. Two of its
changes need Andrea's decision before merging, and its new code lowers test
coverage (codecov fails: patch 85.8% for a 94.2% target). The tidyniches
items below are not started.

**Next steps**
- [ ] **P1** [review] Give the go-ahead to push the 9 second-round commits of `speed_review` (`8d51b14b`..`621c459f`, CodeRabbit's points) to `speed`, review all review commits (report: `dev_notes/code_review_2026-12.md`), then merge PR #116 into `dev`: done when merged.
- [ ] **P1** [decide] Accept that `sample_background(method = "bias")` samples different points for a given seed (PR #116)? Options: accept; keep `sample()` for parity. Recommended: accept, because the new sampler has the same distribution (set and order) and takes 0.08 s instead of 13.7 s for 10,000 points from 10^6 cells. Blocks merging PR #116.
- [ ] **P2** [decide] Accept that `filter_collinear(method = "vif_step")` now removes the first of exactly collinear variables (PR #116)? Options: accept; restore dev's choice. Recommended: accept, because dev's choice came from rounding errors.
- [ ] **P2** [decide] `niche_overlap()` computes Warren's I as 1 − H/√2 (`R/niche_overlap.R`). ENMTools, ecospat, dismo and tidyniches use the corrected I = 1 − H²/2 = Σ√(p₁p₂) (Warren, ENMTools blog, 7 Sep 2010, after Rödder & Engler 2011, doi:10.1111/j.1466-8238.2011.00659.x). Switch to the corrected I, or keep the current rescaling and document it? Options: switch; keep and document. Recommended: switch, keeping the current value under a deprecated option, because tidysdm's I disagrees with every reference tool (0.5 where the corrected I is 0.75).
- [ ] **P2** [claude] Add tests for the PR's untested code (`sdm_spec_glm()` quadratic GLM, `predict_raster()`, `niche_overlap()`, `boyce_cont()`; list in the report), on `speed` before merging: done when codecov passes on PR #116, unless Andrea accepts the lower coverage.
- [ ] **P2** [claude] Fix `maxnet_predict()`, which drops rows with `NA` predictors, so that ensemble `predict()` fails on them: branch from `dev` after PR #116; done when such rows get `NA`.
- [ ] **P3** [claude] Fix the `horses` documentation (`R/datasets_docs.R`): it says "An `tibble` with 1,297 rows" (copied from `lacerta`), but the data have 788 rows, and it gives no source. Done when the Rd matches the data.
- [ ] **P3** [cleanup] After PR #116 is merged: move `data-raw/code_review.md` to `dev_notes/`, delete the local branch `speed_review`, and the review worktrees and libraries in `/media/andrea/annex/tmp/claude/tidysdm/` (laptop, about 60 MB).
