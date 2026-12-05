# tidysdm: progress

Newest entry first. Never rewrite old entries: add corrections as new ones.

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
