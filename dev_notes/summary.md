# tidysdm: summary

Updated 2026-12-18 (laptopX1gen14). One section: the package's issue in
dramanica/claude_jobs, with the single list of its tasks. Its first
paragraph, status and next steps are copied into the issue
(`scripts/sync_issue.py`).

## tidysdm: dramanica/claude_jobs#19

Fixes and speed-ups for tidysdm (EvolEcolGroup/tidysdm): the review of the
speed PR #116, and fixes found while building tidyniches (claude_jobs#16).

**Status.** Release 1.1.0 is being prepared for CRAN: PR #120
(`cran-fixes-2026-12-18`) adds examples to all exported functions, sets the
version, summarises NEWS and rewrites cran-comments; `R CMD check --as-cran`
gives 0 errors and 0 warnings. Next: merge #120, then the remote checks.
Handover: `dev_notes/handover.md` on `cran-fixes-2026-12-18`.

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
- [ ] **P1** [review] Review and merge PR #120 (CRAN 1.1.0: new examples, NEWS summary, cran-comments): blocks the remote checks.
- [ ] **P1** [claude] Run R-hub, win-builder and mac-builder on a `cran_submission` branch after #120, and complete cran-comments: then Andrea submits.
- [ ] **P3** [andrea] Give the source of the `horses` data (Andrea is asking its authors; the radiocarbon database behind `data-raw/data_files/example_horses.csv`, ids such as `DB05306`), to cite in `R/datasets_docs.R`.

**Done**
- CRAN pre-submission checks, fixes in PR #120 (open), 18 Dec; report `dev_notes/cran_checks_2026-12-18.md`.
