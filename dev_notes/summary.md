# tidysdm: summary

Updated 2026-12-06 (laptopX1). One section: the package's issue in
dramanica/claude_jobs, with the single list of its tasks. Its first
paragraph, status and next steps are copied into the issue
(`scripts/sync_issue.py`).

## tidysdm: dramanica/claude_jobs#19

Fixes and speed-ups for tidysdm (EvolEcolGroup/tidysdm): the review of the
speed PR #116, and fixes found while building tidyniches (claude_jobs#16).

**Status.** PRs #116 and #117 are merged into `dev`. The example data
are now regenerated on `refit_examples` (PR into `dev`, version
1.0.4.9011, tests, examples and vignettes passing), waiting for review;
only the source of the `horses` data is left besides it (Andrea is asking
its authors). Handover: `dev_notes/handover.md` on `refit_examples`.

PR #116 was sound: in 90 cases its results matched dev, or differed for
reasons now in NEWS (exact thresholds, which also fix dev's wrong
thresholds in 33 of 60 random cases). It is much faster for ensemble and
raster prediction (repeat ensemble 3.2 s to 0.1 s), thresholds and
thinning (5,000 projected points: 0.32 s, against 3.0 s in dev). The
review, its decisions (bias sampling seeds, `vif_step` ties, Warren's I and
missing cells in `niche_overlap()`) and its findings are in
`dev_notes/code_review_2026-12.md`. PR #117 fixed maxent models that
dropped rows with missing predictors (so ensemble `predict()` failed),
files written by `predict_raster()` that lost names, categories and time,
and the `horses` docs.

**Next steps**
- [ ] **P2** [review] Merge the PR of `refit_examples` (example data regenerated through the overview vignette: refit ensembles whose maxent members now give `NA` classes, new background points in `lacerta_thin_all_vars.rds`, a3 seed and a2 text adjusted): the website rebuilds on the merge; then delete the branch and the scratch folder.
- [ ] **P3** [andrea] Give the source of the `horses` data (Andrea is asking its authors; the radiocarbon database behind `data-raw/data_files/example_horses.csv`, ids such as `DB05306`), to cite in `R/datasets_docs.R`.

**Done**
- Example data regenerated on `refit_examples` (`385b16f8`, `e9cd5066`), 6 Dec; see `dev_notes/example_data.md`.
- PR #117 (`predict_fixes`) merged into `dev`, squashed as `c705622e` (version 1.0.4.9010), 6 Dec.
- PR #116 (`speed`, with the review) merged into `dev`, squashed as `3176bdfb`, 6 Dec.
- Clean-up: October review moved to `dev_notes/code_review_2026-10.md` (`d35cd72a`); worktrees, local branches, the remote `predict_fixes` and the scratch folder deleted, 6 Dec.
