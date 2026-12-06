# Review of PR #116 (`speed`), December 2026

## Summary

- **Branch reviewed:** `speed` (PR #116 into `dev`), at `0a464692`; `dev` at
  `e1f38c4e`.
- **Review branch:** `speed_review`, from `0a464692`.
  - First round, pushed to `speed` on 6 Dec 2026 (`cd38e163`): 7 commits,
    6 fixes (2 of them for speed, 1 clean-up) and 1 NEWS commit, then the
    report and the notes.
  - Second round, from CodeRabbit's review of `cd38e163`: 9 commits,
    `8d51b14b` to `621c459f` (7 fixes, 1 lint follow-up, 1 NEWS commit),
    pushed to `speed` on 6 Dec (`fd594cae`).
  - Third round, for test coverage: 14 commits, `d3ce1b68` to `02dd63c3`
    (12 test commits, 1 file move, and 1 fix of a pre-existing bug found by
    the new tests).
  - Fourth round, after Andrea's decisions (6 Dec): 3 commits, `0918e1ea`
    (NEWS), `937d46ed` (Warren's I in `niche_overlap()`) and `50fa984c`
    (`niche_overlap()` with missing values in different cells), pushed to
    `speed` (`6f21ae36`); then 2 commits from CodeRabbit's review of it,
    `0008da85` (docs) and `865a0afb` (a fix).
- **Decisions taken** (Andrea, 6 Dec): accept the new points of
  `sample_background(method = "bias")` for a seed, with their own NEWS
  item; accept the `vif_step` choice among exactly collinear variables; fix
  Warren's I in `niche_overlap()`, and restrict it to the cells where both
  rasters have values, as `dismo`.
- **Findings not fixed:** 3 (2 pre-existing bugs, 1 nit).
- **Verdict:** the PR is sound. Outside the fixed points below, its results
  match `dev` (identical, or equal to 1e-8) in all 90 cases compared, or
  differ for documented reasons. It is much faster where it matters
  (ensemble and raster prediction, thresholds, thinning). Andrea accepted
  the two changes that needed a decision.

## Verification

On the tip of `speed_review` (first round `4c8fb701`; second round
`621c459f`; third round `78fd9013`; fourth round `865a0afb`, where they
differ):

| Check | Result |
|---|---|
| Full test suite (`NOT_CRAN=true`, `devtools::test()`) | 883 expectations pass on `865a0afb` (876 in the third round, 772 in the second, 759 in the first); no failures, warnings or skips (third round: 1 warning from terra in a new test, silenced in `02dd63c3`) |
| `lintr::lint_package()` (with the tip installed, as in CI) | no lints |
| `devtools::run_examples()` | all run |
| Vignettes (all 4, rendered with the tip installed) | all render, no errors in the output (third round; the fourth changes no code they run) |
| GitHub CI on `cd38e163` (first round, pushed) | R CMD check on 5 platforms, lint and test coverage pass; codecov fails (see "Test coverage") |
| GitHub CI on `f5fa9c62` (third round, pushed) | all pass: R CMD check on 5 platforms, lint, test coverage; codecov patch 97.1%, project 95.9% |
| GitHub CI on `6f21ae36` (fourth round, pushed) | all pass: R CMD check on 5 platforms, lint, test coverage; codecov patch 97.2%, project 95.9% |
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
- `bc35b4e6`: its test covers the exact cell keys; the wider cell margin it
  also adds has no test, as a close pair two cells apart could not be built
  (the coordinates' own precision prevents it in practice).
- `70d3d02c` (a test name, for lint) and `621c459f` (NEWS) have no test.
- Fourth round: `937d46ed`'s tests fail before it (6 failures),
  `50fa984c`'s (2 failures, in memory and on disk) and `865a0afb`'s (2
  failures); `0918e1ea` (NEWS) and `0008da85` (docs) have no test.
- Third round: the 11 test commits add tests for existing code, so they
  pass before and after; `d3ce1b68` moves code and `02dd63c3` silences a
  warning in a test, so neither has a test of its own.
  `5d124b30` (fix) has a test that fails before it.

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
- Second round: CodeRabbit reviewed the pushed commits (`cd38e163`, 10
  comments: 7 on code, 3 on NEWS and the notes). Each was checked against
  the code and reproduced with `dev` and the tip installed; all 10 were
  valid. The 7 code findings are fixed, the missing NEWS item added, the
  sampler made to match its claim (rather than qualifying the claim), and
  the handover updated. Fixes were checked against full distance matrices
  (400 random point sets) and `which.min()` (3,000 random cases).
- Third round: CodeRabbit's review of `f5fa9c62` made 3 comments. Two, on
  the handover (the order of the raster writes, and removing the `review`
  worktree before its branch), were valid and are fixed in the notes. The
  third, that POINT Z data with a missing Z break the grid used for
  thinning (`q_max` in `planar_pairs_within()`), does not hold: sf (1.1.3)
  counts such a point as empty (`st_coordinates()` gives `NA` for X and Y
  too), so it never reaches the grid; `thin_by_dist()` on POINT Z data keeps
  the same points as `dev`, with and without a missing Z.
- Fourth round: CodeRabbit's review of `6f21ae36` made 2 comments on
  `niche_overlap()`, both valid. A raster with no mass in the shared cells
  gave `D = I = 1` (division by zero, then `na.rm`); it is now an error
  (`865a0afb`). The conversion of old I values holds only when the missing
  cells are the same; the help now says so (`0008da85`).

Test coverage of the PR's new lines (local `covr`, `R/` lines added or
changed against `dev`): 88.5% (1,768 of 1,998) before the third round,
96.7% (1,933 of 1,998) after it; project coverage 87.3% to 93.5%. Codecov's
target is 94.2% (the coverage of `dev`).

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
  (accepted by Andrea, 6 Dec).
- `filter_collinear(method = "vif_step")`: among exactly collinear
  variables, the first in column order is removed (accepted by Andrea,
  6 Dec).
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
- `sample_background(method = "bias")` returns the sampled points in the
  order `sample(prob = )` would (by key), not shuffled.
- `niche_overlap()` returns Warren's corrected I, `1 - H^2 / 2`, as
  ENMTools, `dismo` and `ecospat` do: larger values than before (0.5 where
  the old I was 0.29); the old value is `1 - sqrt(1 - I)`.
- `niche_overlap()` uses only the cells where both rasters have values, as
  `dismo::nicheOverlap()`: results change when the missing values differ
  (lacerta present and future: I 0.96505 instead of 0.96529).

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
- [ ] `8d51b14b` · `thin_by_dist()`, `thin_by_dist_time()` — `dist_min = 0`
  failed on projected points (from `6a5a84f7`); all points are kept, as in
  `dev` *[correctness]*
- [ ] `bc35b4e6` · `thin_by_dist()`, `thin_by_dist_time()` — grid keys of
  projected points went above 2^53 when the extent is over about 1e8 times
  `dist_min`, so cells matched themselves: isolated points were removed (4
  points kept 2) and close pairs could be missed (from `6a5a84f7`); compact
  bin numbers, and a cell margin that grows with the coordinates
  *[correctness]*
- [ ] `cdb87f0d` · `thin_by_dist()`, `thin_by_dist_time()` — with a
  geometry precision and a `dist_min` in units, the spatial index rounded
  coordinates and missed close pairs (2 points 0.02 m apart both kept;
  `dev` kept 1) *[correctness]*
- [ ] `24cc93cf`, `70d3d02c` · `thin_by_cell(drop_na = TRUE)` — a cell of a
  categorical raster whose code is missing from the category table was
  dropped (`dev` kept it); raw values are tested *[correctness]*
- [ ] `fa759463` · `thin_by_cell()`, `thin_by_cell_time()` — moving `X` to
  `X_original` when that column existed silently lost a column (`dev`
  stopped); now an informative error *[data integrity]*
- [ ] `3398a35e` · `thin_by_cell_time()`, `sample_background_time()`,
  `sample_pseudoabs_time()` — the nearest layer differed from `dev`'s
  `which.min()` for unsorted or repeated layer times and for fractional
  times on a rounded midpoint (2,420 of 3,000 random cases; 338 with sorted
  distinct times); now the same in all *[parity]*
- [ ] `a38abc3d` · `thin_by_cell_time()` — on grids too large for numeric
  keys, string keys wrote cell numbers with 15 digits, merging cells such
  as 1e15 and 1e15 + 1 *[correctness, very large grids only]*

### Ensemble prediction

- [ ] `7218f5ec` · `predict()` for ensembles, `predict_raster()`,
  `explain_tidysdm()` — the cache used `recipes::bake()`, bypassing the
  checks of `hardhat::forge()` (a spurious warning for a factor given as
  character), and only for recipes without steps; now forges once per
  identical blueprint, the same path as `predict.workflow()`, so members
  sharing any preprocessor share the work *[correctness, speed]*

- [ ] `5d124b30` · `predict_raster()` — predictions with several
  categorical layers (e.g. `type = "class"` with two `fun`, or with
  `by_repeat = TRUE`) failed with "cannot close a file that is not open"
  (pre-existing: `dev` failed too); categories are now set in place
  *[correctness]*

### Sampling

- [ ] `f7d28eb4` · `sample_background_time()` — the warning about too few
  cells always said "(2 presences)" with `method = "random"` or `"bias"`
  *[message]*
- [ ] `3f59753c` · `sample_background(method = "bias")`,
  `sample_background_time()` — the sampled cells were shuffled, so their
  order did not follow `sample(prob = )` (first cell with probability 5/24
  instead of 1/6 for weights 1:2:3); now in key order, which matches
  `sample()` for both the set and its order *[distribution]*

### Clean-up and documentation

- [ ] `6254ad42` · `.messi()`, `vif_fast()` — internal helpers left unused
  *[clean-up]*
- [ ] `766c4db9` · NEWS — user-visible changes of the PR were not mentioned
  *[docs]*
- [ ] `621c459f` · NEWS — class predictions that are `NA` where the
  probability is `NA` (`dev` gave the second class) were not mentioned
  *[docs]*
- [ ] `0918e1ea` · NEWS — the new points of `sample_background(method =
  "bias")` for a seed were mentioned only at the end of a speed-up item;
  now an item of their own, as Andrea asked *[docs]*

### Niche overlap

- [ ] `937d46ed` · `niche_overlap()` — Warren's I was `1 - H / sqrt(2)`, a
  rescaling of the formula printed in Warren et al. (2008), which was
  wrong; now the corrected `1 - H^2 / 2` (Warren 2010), equal to
  `ecospat::ecospat.niche.overlap()` and `dismo::nicheOverlap()` to 12
  digits on random rasters. Decided by Andrea, 6 Dec *[correctness]*
- [ ] `50fa984c` · `niche_overlap()` — with missing values in different
  cells of `x` and `y`, each raster was scaled over its own cells and the
  sums ran over the shared ones, so niches identical where they overlap had
  D = 0.917; both are now restricted to the shared cells, as
  `dismo::nicheOverlap()`: equal to it to 12 digits on the lacerta present
  and future predictions (to 1e-9 on disk, from float32 GeoTIFFs). Decided
  by Andrea, 6 Dec *[correctness, pre-existing]*
- [ ] `0008da85` · `niche_overlap()` docs — the conversion of old I values,
  `1 - sqrt(1 - I)`, holds only when `x` and `y` have missing values in the
  same cells; now said (CodeRabbit) *[docs]*
- [ ] `865a0afb` · `niche_overlap()` — a raster summing to zero over the
  shared cells (e.g. `x = c(1, 0)`, `y = c(NA, 1)`, or no shared cells)
  gave `D = I = 1`; now an error, in memory and on disk (CodeRabbit). An
  error rather than `NA`, as for the function's other invalid inputs
  *[correctness]*

### Test coverage

- [ ] `d3ce1b68` · `make_glm_quad()` — engine registration, run at load
  time, counted as untested; moved to its own file and listed in
  `.covrignore`, as `make_maxent()` *[coverage]*
- [ ] `f3e56f44`, `6a33f1ff`, `89038ca3`, `7916aaf4`, `c28e80d1`,
  `0216cb27`, `00fa083d`, `e5131e7e`, `d812efaa`, `8e5c2a74`, `78fd9013` ·
  tests for the PR's untested code: `niche_overlap()`, `predict_raster()`,
  ensemble aggregation and argument checks, `boyce_cont()`,
  `conf_matrix_df()`, `add_repeat()` on lists, VIFs with exact collinearity,
  `thin_by_cell_time(agg_fact)`, `pairs()` for stars, `glm_quad_fit()`,
  `optim_thresh()`. Each compares with a reference (definitions, `predict()`
  on a data frame, `stats` functions, `dev`'s output for a seed) where one
  exists *[coverage]*
- [ ] `02dd63c3` · test of `predict_raster()` on an all-NA raster — left
  terra's sampling warning in the test output *[tests]*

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

Second round (tip `621c459f` against `4c8fb701`, 6 December 2026, 05:05,
load 1.3, same cases, 3 runs each): `thin_by_dist()` unchanged (projected
0.323 s against 0.324 s; lonlat 1.14 s against 1.15 s); `thin_by_cell_time()`
5 ms slower (0.077 s against 0.072 s, 50,000 points), the cost of the
`which.min()` parity of `3398a35e`, trivial; outputs identical.

## Findings not fixed

### Decisions taken

- `sample_background(method = "bias")` (and `sample_background_time()`):
  the exponential-key sampler gives the same distribution as
  `sample(prob = )`, for the set of points and their order (since
  `3f59753c`), but different points for a seed. It is much faster:
  10,000 points from 10^6 cells take 0.08 s instead of 13.7 s (10^5 cells,
  1,000 points: 0.01 s instead of 0.12 s). **Decided (Andrea, 6 Dec):**
  accepted, with an item of its own in NEWS (`0918e1ea`).
- `filter_collinear(method = "vif_step")` with exactly collinear variables:
  their VIFs are all infinite; `dev` removed the one whose regression
  rounding gave the largest value, `speed` removes the first in column
  order. E.g. with `combo = bio01 + 2 * bio02` among bio01 to bio06, `dev`
  keeps bio01, bio02, bio03 and `speed` bio02, bio03, bio06. Both are valid.
  **Decided (Andrea, 6 Dec):** accepted (already in NEWS).
- `niche_overlap()` with missing values in different cells of `x` and `y`
  (pre-existing, as in `dev`): each raster was scaled to sum to 1 over its
  own cells, and the sums ran over the cells where both have values.
  `dismo::nicheOverlap()` first masks both to the shared cells (its default
  `mask = TRUE`). **Decided (Andrea, 6 Dec):** mask to the shared cells, as
  `dismo` (`50fa984c`).

### Pre-existing bug

- `predict()` for ensembles fails when `new_data` has `NA` in a predictor
  and a member is a `maxent` model: `maxnet_predict()` drops the incomplete
  rows (17 predictions for 20 rows), so the members do not line up (`dev`:
  "arguments imply differing number of rows: 20, 17"; `speed`: "number of
  items to replace is not a multiple of replacement length").
  `predict_raster()` is not affected (it drops `NA` cells first). Fix:
  predict on complete rows in `maxnet_predict()` and return `NA` for the
  others. Not in the PR's diff. **Fixed** on `predict_fixes` (`ff5306c5`,
  for a PR after this one).

- `predict_raster(filename = )`: the file written has no layer names
  (`lyr1`, `lyr2`, ...), and no categories for class predictions; only the
  returned object has them, as they are set after `writeStart()` has
  created the file (`dev` and `speed` alike). Fix: set names and
  categories before `writeStart()`, or rewrite them after `writeStop()`.
  **Fixed** on `predict_fixes` (`eeebdeb2`, for a PR after this one).

### Nit

- `extrapol_mess()`: block sizes come from `terra::writeStart()` (default
  `n = 4` copies of the output), but a block holds about 8 copies of the
  output with a `SpatRasterDataset` and `nlyr(x) + 6` with a multi-layer
  `SpatRaster`. Very large rasters may use more memory than terra plans
  for. `dev` used more memory per block than `speed`, so this is not a
  regression.
