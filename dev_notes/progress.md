# tidysdm: progress

Newest entry first. Never rewrite old entries: add corrections as new ones.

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
