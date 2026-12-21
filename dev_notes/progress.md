# tidysdm: progress

Newest entry first. Never rewrite old entries: add corrections as new ones.

## 2026-12-21 (laptopX1gen14): 1.1.0 released, main updated, dev bumped to 1.1.0.9000

- **Done (Andrea's request):** `main` fast-forwarded to `dev` (`ff741b49`,
  version 1.1.0) and pushed; GitHub release `v1.1.0` published on `main`.
- **Dev bump & clean-up:** `dev` bumped to `1.1.0.9000` (`5c482d72`, with
  `# tidysdm (development version)` in `NEWS.md`); local `CRAN-SUBMISSION`
  removed; `cran_submission` and `cran-checktime` deleted (remote and local).
- **Notes changed:** `handover.md`, `summary.md`, `claude_jobs#19`.

## 2026-12-19 (laptopX1gen14): check-time rejection fixed, 1.1.0 resubmitted

- **Problem:** CRAN pre-test rejected 1.1.0: "Overall checktime 12 min > 10
  min" on Windows R-devel (vignettes 333 s, tests 110 s).
- **Done:** a1 and a2 vignettes moved to pkgdown-only articles; slowest two
  test files skipped on CRAN; README, `?tidysdm` and the remaining vignettes
  point to the articles (also fixed a dead README link to the overview).
  PR #122 squash-merged into `dev` as `8f8e1484`; version stays 1.1.0
  (Andrea).
- **Result:** win-builder R-devel OK, check 499 s + install 33 s.
- **Andrea resubmitted** 1.1.0 (in CRAN's pre-test queue at 12:22 CET).
- **Notes changed:** `cran_checks_2026-12-18.md`, `handover.md`,
  `summary.md`; `submit-to-cran` skill now checks the total check time.

## 2026-12-18 (laptopX1gen14): #120 merged; remote checks clean

- **Done:** no-Suggests CI failed on the new examples (`earth`, `ranger`);
  fixed (`78d93a6e`, checked locally with a hard-deps-only library). #120
  squash-merged into `dev` as `c1528d93` after all CI passed. Branches
  `speed`, `codereview`, `ci-parallel-builds` and `sample_time2` deleted;
  `repeat_stack`, `sample_time`, `stack_explain`, `update_vignette1_2`
  kept (Andrea).
- **Remote checks** on `cran_submission`: R-hub 4 platforms OK, win-builder
  R-devel OK with no notes; mac-builder down (HTTP 502).
- **Where:** cran-comments filled in on `cran-comments-1.1.0` (PR).
- **Notes changed:** `cran_checks_2026-12-18.md`, `handover.md`,
  `summary.md`.

## 2026-12-18 (laptopX1gen14): CRAN checks for 1.1.0, PR #120

- **Done:** pre-submission checks (`submit-to-cran` skill) on `dev`
  (`3ebf09f9`); fixes on `cran-fixes-2026-12-18`: WORDLIST (`42a0ea90`),
  examples on the 26 exported help pages that had none (`ae76f62d`), a3
  vignette link (`ccf0790d`), version 1.1.0 (`6f51b745`), NEWS grouped and
  summarised (`54ae6aa2`), cran-comments (`97db319d`).
- **Where:** PR #120 into `dev` (open).
- **Result:** `R CMD check --as-cran` 0 errors, 0 warnings; notes left: two
  Stack Exchange URLs with status 403, and V8 missing locally.
- **Decisions (Andrea):** version 1.1.0; summarise NEWS; keep the Stack
  Exchange links and explain them in cran-comments.
- **Notes changed:** `cran_checks_2026-12-18.md` (new), `handover.md`,
  `summary.md`, `README.md`.

## 2026-12-06 (laptopX1): example data regenerated (`refit_examples`)

- **Asked by Andrea:** refit the example ensembles (their maxent members
  labelled `NA` rows "background"), then a PR to rebuild the website,
  checking the text. **Decisions (Andrea):** full regeneration through the
  overview vignette (`create_sample_data <- TRUE`, CoordinateCleaner
  installed); remove the unused `inst/extdata/lacerta_rep_ens.rds`; ship
  the new `lacerta_thin_all_vars.rds`; generic wording for the a2 stack.
- **Done** on `refit_examples`: `153ebc49` (rds removed), `3895724f`,
  `385b16f8` (ensembles refit, with a test that fails on the old object),
  `e9cd5066` (thin data; filter_collinear test; a3 seed 123 to 8),
  `8003dd40` (a2 stack sentence, already wrong before).
- **Result:** presences and rasters unchanged; the background points differ
  (bias sampling since #116). Details in `example_data.md` (new).
- **PR #118** passed CI on all platforms; CodeRabbit's three points on the
  recipe in `example_data.md` fixed (`fbd594a0`). Merged into `dev` by
  Andrea, squashed as `f30ddd1e` (version 1.0.4.9011); the branch and the
  scratch folder deleted.

## 2026-12-06 (laptopX1): #117 merged; clean-up and wrap-up

- **Merged:** PR #117 (`predict_fixes`) into `dev` by squash (`c705622e`,
  version 1.0.4.9010), at Andrea's request; CI passed on all platforms,
  codecov: every changed line covered (CodeRabbit had reached its free
  review limit).
- **Clean-up (Andrea's request):** moved `data-raw/code_review.md` to
  `dev_notes/code_review_2026-10.md` (`d35cd72a`); deleted the remote
  `predict_fixes`, the local `speed_review`, `predict_fixes` and
  `predict_fixes_speed`, the worktrees and the scratch folder on the annex
  drive. These notes go to `dev` through the notes-only branch
  `notes_wrapup`.
- **Left:** the `horses` source (Andrea), refitting the example ensembles.

## 2026-12-06 (laptopX1): #116 merged; `predict_fixes` replayed onto `dev`, PR opened

- **Merged:** PR #116 into `dev` by Andrea, squashed (`3176bdfb`), so
  `dev` had `speed`'s tree (checked identical) but not its commits.
- **Decision (Andrea):** replay `predict_fixes` onto `dev` with
  `git cherry-pick` rather than merge `dev` into it; the first version is
  kept locally as `predict_fixes_speed`. The hashes in the entry below are
  those of the replayed commits; the code is identical to the tested
  `73fec9ca`.
- **Done:** version bumped to 1.0.4.9010; `predict_fixes` pushed and its PR
  into `dev` opened. Andrea is asking the authors of `horses` for its
  source.
- **Notes changed:** `summary.md`, `handover.md`.

## 2026-12-06 (laptopX1): `predict_fixes`, three bugs dev also has

- **Asked by Andrea:** fix the remaining known bugs, on a new branch
  `predict_fixes` from `speed` (for a PR after #116); local, not pushed.
- **Done:** maxent models dropped rows with `NA` predictors, so ensemble
  `predict()` failed: now `NA` (`ff5306c5`, `25173d26`).
  `predict_raster(filename = )` wrote files without names, categories and
  time: now set before `writeStart()` (`eeebdeb2`, `db3be371`, `fbbcfa67`).
  `horses` docs give the sign of `time_bp` (`371d6784`); its source is for
  Andrea to give.
- **Checks:** a separate agent verified both code fixes and found the
  empty-category case; 905 tests, lint, examples pass on `fbbcfa67`;
  vignettes on `371d6784`. PR #116 CI passed on `9d0e0a74`.
- **Notes changed:** `summary.md`, `handover.md`, `code_review_2026-12.md`.

## 2026-12-06 (laptopX1): CodeRabbit on the fourth round

- **CI on `6f21ae36`:** all pass (codecov patch 97.2%, project 95.9%).
- **CodeRabbit:** 2 valid points on `niche_overlap()`. A raster with no
  mass in the shared cells gave `D = I = 1`; now an error (`865a0afb`).
  The conversion of old I values holds only for the same missing cells;
  the help says so (`0008da85`).
- **Result:** 883 tests, lint and examples pass on `865a0afb`; pushed to
  `speed` (Andrea's go-ahead).
- **Notes changed:** `code_review_2026-12.md`, `summary.md`, `handover.md`.

## 2026-12-06 (laptopX1): `niche_overlap()` restricted to shared cells; fourth round pushed

- **Decision (Andrea, 6 Dec):** `niche_overlap()` uses only the cells where
  both rasters have values, as `dismo::nicheOverlap()` (the `[decide]` item
  of the previous entry).
- **Done:** `50fa984c`, with a test that fails before it (in memory and on
  disk) and a NEWS item; lacerta present vs future now equals `dismo` to 12
  digits (I 0.96505, was 0.96529).
- **Result:** 881 tests, lint and examples pass on `50fa984c`; the fourth
  round (`0918e1ea`..`50fa984c` and notes) pushed to `speed`.
- **Notes changed:** `code_review_2026-12.md`, `summary.md`, `handover.md`.

## 2026-12-06 (laptopX1): Andrea's decisions on PR #116; Warren's I fixed

- **Decisions (Andrea, 6 Dec):** accept the new points of
  `sample_background(method = "bias")` for a seed, with their own NEWS item;
  accept `vif_step`'s choice among exactly collinear variables; fix Warren's
  I in `niche_overlap()`.
- **Done:** NEWS item (`0918e1ea`); `niche_overlap()` now gives the
  corrected I = 1 - H^2 / 2 (`937d46ed`), equal to `ecospat` and `dismo` to
  12 digits; docs give the history and the conversion of old values.
- **Result:** 879 tests, lint and examples pass (with the updated terra 1.9-60 and sf 1.1-4).
- **New finding:** `niche_overlap()` with missing values in different cells
  differs from `dismo` (I 0.96529 vs 0.96505 for lacerta); a `[decide]` item.
- **Notes changed:** `code_review_2026-12.md`, `summary.md`, `handover.md`.

## 2026-12-06 (laptopX1): tests for PR #116's coverage; all review rounds on `speed`

- **Done:** pushed the second round to `speed` (`cd38e163..fd594cae`), then
  added tests for the PR's untested code, in the existing test files
  (`niche_overlap()`, `predict_raster()`, ensemble aggregation, `boyce_cont()`,
  `conf_matrix_df()`, `add_repeat()`, VIFs, `thin_by_cell_time()`, `pairs()`,
  `glm_quad_fit()`, `optim_thresh()`); `make_glm_quad()` to `.covrignore`.
- **Where:** `d3ce1b68`..`02dd63c3` (14 commits), pushed to `speed`.
- **Result:** patch coverage 88.5% to 96.7%, project 87.3% to 93.5% (local
  covr); 876 tests, lint, examples pass. The tests found a bug in dev too:
  `predict_raster()` failed with several categorical layers (`5d124b30`).
- **Decisions:** benchmark whole operations at user scale (Andrea; skills
  updated). The earlier entry's "not pushed" for the second round is outdated.
- **Notes changed:** `code_review_2026-12.md`, `summary.md`, `handover.md`.

## 2026-12-06 (laptopX1): review pushed to PR #116; CodeRabbit's points fixed

- **Done:** fast-forwarded `speed` to `speed_review` (`0a464692..cd38e163`),
  so PR #116 holds the 9 review commits. CodeRabbit then raised 10 points
  on them; all were valid. Fixed 7 thinning and sampling bugs (4 from the
  PR, 2 from my grid search, 1 of key length), added a NEWS item.
- **Where:** `speed_review`, `8d51b14b`..`621c459f` (9 commits, not pushed).
- **Result:** CI on `cd38e163` passes except codecov (patch 85.8% for a
  94.2% target, from the PR's new code). On `621c459f`: 772 tests, lint,
  examples, vignettes pass; timings unchanged.
- **Decisions:** Andrea gave the go-ahead to push the first round (6 Dec);
  a few-ms slowdown on small cases is not worth optimising (Andrea).
- **Notes changed:** `code_review_2026-12.md`, `summary.md`, `handover.md`.

## 2026-12-05 (laptopX1): review of PR #116 (`speed`)

- **Done:** reviewed every file of PR #116 against `dev`, with a 90-case
  harness comparing the two; fixed thinning speed (projected data were 3x
  slower than dev) and seed reproducibility, ensemble preprocessing (forge
  instead of bake), a warning count, dead code; added NEWS for the PR's
  user-visible changes, and the report.
- **Where:** local branch `speed_review`, commits `6a5a84f7`..`54f49673`
  (not pushed).
- **Result:** tests, lint, examples and vignettes pass; thinning 5,000
  projected points 9.6 s (PR) to 0.32 s, `thin_by_cell_time()` 0.69 s to
  0.07 s (50,000 points, 100 slices).
- **Decisions:** none yet; two needed (bias sampling seeds, `vif_step` ties).
- **Notes changed:** `code_review_2026-12.md` (new), `summary.md`,
  `handover.md`, `README.md` (new).
