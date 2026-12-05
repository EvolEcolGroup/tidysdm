# Review of PR #116 (`speed`), December 2026

## Summary

- **Branch reviewed:** `speed` (PR #116 into `dev`), at `0a464692`; `dev` at
  `e1f38c4e`.
- **Review branch:** `speed_review` (local), from `0a464692`, with
  7 commits: 6 fixes (2 of them for speed, 1 clean-up) and 1 NEWS commit.
- **Findings not fixed:** 4 (2 need a decision, 1 pre-existing bug, 1 nit).
- **Verdict:** the PR is sound. Outside the fixed points below, its results
  match `dev` (identical, or equal to 1e-8) in all 90 cases compared, or
  differ for documented reasons. It is much faster where it matters
  (ensemble and raster prediction, thresholds, thinning). Two changes need
  a decision before merging (see "Findings not fixed").

## Verification

On the tip of `speed_review`:

| Check | Result |
|---|---|
| Full test suite (`NOT_CRAN=true`, `devtools::test()`) | 759 expectations pass; no failures, warnings or skips |
| `lintr::lint_package()` (with the tip installed, as in CI) | no lints |
| `devtools::run_examples(run_donttest = TRUE)` | all run |
| Vignettes (all 4, rendered with the tip installed) | all render, no errors in the output |
| `dev` vs `speed` vs tip, 90 cases (harness) | tip = `speed` except the thinning fixed to match `dev` |
| Thresholds against brute force, 60 random cases | `speed`: 60/60 exact; `dev`: 33/60 wrong |
| Thinning, `dev` vs tip, 15 seeds x 8 settings | same points, order and RNG stream |
| Each new test fails before its fix | yes, except as listed below |

Exceptions to "each test fails before its fix":

- `6a5a84f7` is a performance fix: its test (sparse neighbours equal those
  of a full distance matrix, and points exactly `dist_min` apart are not
  neighbours) passes on `speed` too.
- `4c8fb701` is a performance fix: its test of the new helper fails before
  only because the helper does not exist; the thinning is unchanged.
- `6254ad42` (dead code) and `766c4db9` (NEWS) have no test.

## How the review was done

- Read every file changed by the PR (67 files: 44 in `R/`, 14 test files),
  against `dev`.
- Wrote a harness of 90 cases covering every changed function (metrics,
  thresholds, ensemble and raster prediction, calibration, collinearity
  filters, thinning, background and pseudo-absence sampling, MESS, niche
  overlap, splits, recipes), run under the same seed with `dev` and `speed`
  installed in separate libraries, comparing values, warnings and messages.
- Followed every difference to its cause; checked the new exact thresholds
  against brute force, the recipe cache against `predict.workflow()` (factor
  levels reordered or subset, factors as character, integers), and the
  sparse neighbour search against full distance matrices.
- Timed the fixes against `dev` and `speed` (installed builds, separate
  processes, balanced order). The laptop's timings are indicative only.

## Changes in behaviour to check before merging

From the PR (all now in NEWS):

- `optim_thresh()`, `tss_max()`, `kap_max()` (and so `calib_class_thresh()`
  and class predictions) are now exact. `dev` used quantiles above 1,000
  points and rounded thresholds to 8 decimals, which could move a threshold
  past a data value: wrong in 33 of 60 random cases, small datasets
  included. Thresholds and class predictions change (11 to 18 of 5,000
  points in the harness).
- `sample_background(method = "bias")` and `sample_background_time()` draw
  with exponential keys: same distribution, different points for a seed
  (decision below).
- `filter_collinear(method = "vif_step")`: among exactly collinear
  variables, the first in column order is removed (decision below).
- `thin_by_dist()` and `thin_by_dist_time()` return the rows of a
  `data.frame` as they were (`dev` moved the coordinates to the last
  columns and left `sf` attributes); the points kept are the same.
- `extrapol_mess()` for a `data.frame` gives `NA` for all-`NA` rows (was
  `Inf`, with a warning), as the raster methods do.
- Class predictions are `NA` where the probability is `NA` (`dev` gave the
  second class, usually background).
- `boyce_cont()` works with `hardhat` case weights (`dev` failed).
- `gam_formula()` works with recipes that derive new columns (`step_pca()`).

From the review fixes:

- `thin_by_cell_time()` keeps the row names of `data` (`dev` reset them in
  `bind_rows()`; the points kept and their order are as in `dev`).
- `hardhat` is added to Imports (it was already a hard dependency of
  `workflows`, `parsnip` and `recipes`).

## Fixes by area

### Thinning

- [ ] `6a5a84f7` · `thin_by_dist()`, `thin_by_dist_time()` — `speed` was 3x
  slower than `dev` on projected data (GEOS compares all pairs), and lonlat
  data could be faster: grid binning for planar points, and a haversine
  pre-filter with exact `sf::st_distance()` only within 1e-9 of `dist_min`
  *[speed; same points kept]*
- [ ] `3d695c93` · `thin_by_cell(agg_fact = )`, `thin_by_cell_time()` —
  `speed` drew fewer random numbers than `dev`, so a seed kept different
  points (the seeded tests had been loosened); now the same draws as `dev`,
  still vectorised across time slices *[reproducibility]*
- [ ] `4c8fb701` · `thin_by_cell_time()` — with `drop_na = TRUE`, one
  `terra::extract()` per time slice took 95% of the time; now one call per
  block of cells for all slices *[speed]*

### Ensemble prediction

- [ ] `7218f5ec` · `predict()` for ensembles, `predict_raster()`,
  `explain_tidysdm()` — the cache used `recipes::bake()`, bypassing the
  checks of `hardhat::forge()` (a spurious warning for a factor given as
  character), and only for recipes without steps; now forges once per
  identical blueprint, the same path as `predict.workflow()`, so members
  sharing any preprocessor share the work *[correctness, speed]*

### Sampling

- [ ] `f7d28eb4` · `sample_background_time()` — the warning about too few
  cells always said "(2 presences)" with `method = "random"` or `"bias"`
  *[message]*

### Clean-up and documentation

- [ ] `6254ad42` · `.messi()`, `vif_fast()` — internal helpers left unused
  *[clean-up]*
- [ ] `766c4db9` · NEWS — user-visible changes of the PR were not mentioned
  *[docs]*

## Timings

laptopX1 (4 cores, indicative only), 5 December 2026, 23:30 to 23:40,
load 1.1 before the runs (no other heavy jobs). `dev` `e1f38c4e`, `speed`
`0a464692`, tip `4c8fb701`, each installed in its own library and run in its
own process pinned to one core, in the order A B C C B A A B C. Seconds,
median (min to max) of 3 runs.

| Case | `dev` | `speed` | tip | Outputs |
|---|---|---|---|---|
| `thin_by_dist()`, 5,000 lonlat points, 20 km | 27.0 (26.5-27.3) | 2.13 (2.08-2.15) | 1.04 (1.03-1.04) | all identical |
| `thin_by_dist()`, the same projected, Euclidean | 3.01 (2.99-3.74) | 9.63 (6.75-9.86) | 0.32 (0.32-0.32) | all identical |
| `thin_by_cell_time()`, 50,000 points, 100 time slices | 2.99 (2.99-3.00) | 0.69 (0.69-0.69) | 0.07 (0.07-0.08) | tip = `dev` |
| the same, `agg_fact = 2` | 4.68 (3.89-4.93) | 0.95 (0.70-1.02) | 0.08 (0.08-0.09) | tip = `dev` |
| `predict()`, `lacerta_ensemble`, 20,000 rows, mean and median | 2.87 (2.86-2.88) | 2.09 (2.09-2.11) | 2.08 (2.08-2.10) | tip = `speed` |
| `predict()`, `lacerta_rep_ens`, the same | 3.24 (3.23-3.26) | 0.114 (0.114-0.115) | 0.118 (0.117-0.118) | tip = `speed` |

Ensemble prediction is dominated by the members' own predictions (random
forest and gbm); the tip's extra 4 ms (3.5%) with the repeat ensemble is the
cost of `hardhat::forge()`'s checks, within the 5% threshold. Predictions of
`dev` and `speed` differ by up to 1e-16 (the order of aggregation), and the
`maxent` member's by 1 ulp depending on the number of OpenBLAS threads.

The harness's single runs (test-scale data) show the PR's other gains, e.g.
predictions of the repeat ensemble 2.42 s to 0.08 s, `optim_thresh()` 0.99 s
to 0.02 s, `kap_max()` on 23,000 points 0.62 s to 0.004 s, calibration and
class predictions of the repeat ensemble 1.57 s to 0.17 s. Cases that looked
slower in single runs were re-timed (3 runs each, quiet machine):
`sample_pseudoabs(dist_min)` 0.14 s to 0.13 s, `niche_overlap()` with two
raster predictions 1.03 s to 0.64 s; `sample_background()` and
`sample_pseudoabs()` with `dist_max` are 10 ms slower at 0.05 s and 0.11 s, a
fixed cost at this small scale.

## Findings not fixed

### Decision needed

- `sample_background(method = "bias")` (and `sample_background_time()`):
  the exponential-key sampler gives the same distribution as
  `sample(prob = )` but different points for a seed. It is much faster:
  10,000 points from 10^6 cells take 0.08 s instead of 13.7 s (10^5 cells,
  1,000 points: 0.01 s instead of 0.12 s). **Decision needed:** accept the
  change of points for a given seed (recommended; now in NEWS), or keep
  `sample()` for parity?
- `filter_collinear(method = "vif_step")` with exactly collinear variables:
  their VIFs are all infinite; `dev` removed the one whose regression
  rounding gave the largest value, `speed` removes the first in column
  order. E.g. with `combo = bio01 + 2 * bio02` among bio01 to bio06, `dev`
  keeps bio01, bio02, bio03 and `speed` bio02, bio03, bio06. Both are valid.
  **Decision needed:** accept (recommended; now in NEWS)?

### Pre-existing bug

- `predict()` for ensembles fails when `new_data` has `NA` in a predictor
  and a member is a `maxent` model: `maxnet_predict()` drops the incomplete
  rows (17 predictions for 20 rows), so the members do not line up (`dev`:
  "arguments imply differing number of rows: 20, 17"; `speed`: "number of
  items to replace is not a multiple of replacement length").
  `predict_raster()` is not affected (it drops `NA` cells first). Fix:
  predict on complete rows in `maxnet_predict()` and return `NA` for the
  others. Not in the PR's diff.

### Nit

- `extrapol_mess()`: block sizes come from `terra::writeStart()` (default
  `n = 4` copies of the output), but a block holds about 8 copies of the
  output with a `SpatRasterDataset` and `nlyr(x) + 6` with a multi-layer
  `SpatRaster`. Very large rasters may use more memory than terra plans
  for. `dev` used more memory per block than `speed`, so this is not a
  regression.
