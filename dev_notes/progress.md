# tidysdm: progress

Newest entry first. Never rewrite old entries: add corrections as new ones.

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
