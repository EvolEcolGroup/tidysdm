# Changelog

## tidysdm (development version)

- [`blockcv2rsample()`](https://evolecolgroup.github.io/tidysdm/dev/reference/blockcv2rsample.md)
  and
  [`blockcv2initial_split()`](https://evolecolgroup.github.io/tidysdm/dev/reference/blockcv2initial_split.md)
  now support `cv_knndm` and `cv_group` objects from `blockCV`
  ([\#123](https://github.com/EvolEcolGroup/tidysdm/issues/123))

## `tidysdm` 1.1.0

CRAN release: 2026-12-19

Most functions are much faster, quadratic GLMs can be fitted in a
workflow set, and many bugs are fixed. Some results change: see below.

### Results that change

- Thresholds are now exact:
  [`tss_max()`](https://evolecolgroup.github.io/tidysdm/dev/reference/tss_max.md),
  [`kap_max()`](https://evolecolgroup.github.io/tidysdm/dev/reference/kap_max.md)
  and
  [`optim_thresh()`](https://evolecolgroup.github.io/tidysdm/dev/reference/optim_thresh.md)
  (and thus
  [`calib_class_thresh()`](https://evolecolgroup.github.io/tidysdm/dev/reference/calib_class_thresh.md))
  build exact confusion matrices, rather than approximating with 1,000
  quantiles on large datasets and rounding thresholds to 8 decimals.
  Optimal thresholds and these metrics can change.
- [`sample_background()`](https://evolecolgroup.github.io/tidysdm/dev/reference/sample_background.md)
  and
  [`sample_background_time()`](https://evolecolgroup.github.io/tidysdm/dev/reference/sample_background_time.md)
  with `method = "bias"` sample different points for a given seed (from
  the same distribution).
- Warren’s I in
  [`niche_overlap()`](https://evolecolgroup.github.io/tidysdm/dev/reference/niche_overlap.md)
  now uses the corrected formula, `1 - H^2 / 2` (as ENMTools, `dismo`
  and `ecospat`), instead of `1 - H / sqrt(2)`; the previous values are
  `1 - sqrt(1 - I)`. Only cells with values in both rasters are now used
  (as `dismo::nicheOverlap()`).
- [`boyce_cont()`](https://evolecolgroup.github.io/tidysdm/dev/reference/boyce_cont.md)
  returns `NA`, with a warning, when fewer than `min_windows` (a new
  argument, default 3) distinct windows are left; with two windows the
  index was always 1 or -1
  ([\#95](https://github.com/EvolEcolGroup/tidysdm/issues/95),
  [\#111](https://github.com/EvolEcolGroup/tidysdm/issues/111)). Set
  `min_windows = 2` for the previous behaviour.
- [`filter_collinear()`](https://evolecolgroup.github.io/tidysdm/dev/reference/filter_collinear.md):
  `method = "cor_caret"` compares mean absolute correlations correctly
  (a bug inherited from `caret::findCorrelation()`), and among exactly
  collinear variables `method = "vif_step"` removes the first one (ties
  were broken by rounding errors).
- [`explain_tidysdm()`](https://evolecolgroup.github.io/tidysdm/dev/reference/explain_tidysdm.md)
  passes the response to DALEX as 1 (presence) / 0 (absence) rather than
  1/2, which corrupted the default loss of
  [`DALEX::model_parts()`](https://modeloriented.github.io/DALEX/reference/model_parts.html)
  and
  [`DALEX::model_performance()`](https://modeloriented.github.io/DALEX/reference/model_performance.html).
- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  for `simple_ensemble` gives rank 1 to the best workflow, as documented
  (it ranked the worst first for metrics such as AUC).
- The threshold for a target sensitivity
  (e.g. `class_thresh = c("sensitivity", 0.9)`) is now the highest one
  that reaches the target (it could fall below it).
- The weighted median used to combine ensemble predictions is now
  correct for ties and equal weights, and `"weighted_mean"` uses the
  weights.
- Class predictions of ensembles are `NA` where the probability is `NA`
  (they were the second class).
- The example ensembles `lacerta_ensemble` and `lacerta_rep_ens`, and
  `inst/extdata/lacerta_thin_all_vars.rds`, are refitted with this
  version, as in the overview vignette.

### New features

- [`sdm_spec_glm()`](https://evolecolgroup.github.io/tidysdm/dev/reference/sdm_spec_glm.md)
  gains `quadratic = TRUE` (and `raw = FALSE`) to fit a quadratic
  logistic GLM (orthogonal degree-2 polynomials of the continuous
  predictors) inside a shared `workflow_set()`.
- [`calib_class_thresh()`](https://evolecolgroup.github.io/tidysdm/dev/reference/calib_class_thresh.md)
  and
  [`collect_class_thresh()`](https://evolecolgroup.github.io/tidysdm/dev/reference/collect_class_thresh.md)
  work on `repeat_ensemble` objects, and their predictions are grouped
  by repeat.
- [`control_ensemble_grid()`](https://evolecolgroup.github.io/tidysdm/dev/reference/control_ensemble.md),
  [`control_ensemble_resamples()`](https://evolecolgroup.github.io/tidysdm/dev/reference/control_ensemble.md)
  and
  [`control_ensemble_bayes()`](https://evolecolgroup.github.io/tidysdm/dev/reference/control_ensemble.md)
  accept `save_pred`, `save_workflow` and `...` (e.g. `parallel_over`
  and `pkgs`).
- [`spatial_initial_split()`](https://evolecolgroup.github.io/tidysdm/dev/reference/spatial_initial_split.md):
  `strategy` can be given by name (e.g. `"spatial_block_cv"`) or as a
  function stored in a variable
  ([\#113](https://github.com/EvolEcolGroup/tidysdm/issues/113)), and
  `prop` is renamed `prop_test`, the testing proportion (`prop` is
  deprecated).
- All the methods of `blockCV` are supported, and an initial split can
  be made from a `blockCV` object.
- [`tss()`](https://evolecolgroup.github.io/tidysdm/dev/reference/tss.md)
  has a method for `sf` objects.
- Every exported function now has examples in its help page.

### Speed

- Sampling
  ([`sample_background()`](https://evolecolgroup.github.io/tidysdm/dev/reference/sample_background.md),
  [`sample_pseudoabs()`](https://evolecolgroup.github.io/tidysdm/dev/reference/sample_pseudoabs.md)
  and their `_time()` versions,
  [`make_mask_from_presence()`](https://evolecolgroup.github.io/tidysdm/dev/reference/make_mask_from_presence.md)):
  faster bias sampling, cropping to `dist_max` before masking, and
  matching of times in O(N log T).
- Thinning:
  [`thin_by_dist()`](https://evolecolgroup.github.io/tidysdm/dev/reference/thin_by_dist.md)
  and
  [`thin_by_dist_time()`](https://evolecolgroup.github.io/tidysdm/dev/reference/thin_by_dist_time.md)
  find neighbours on a grid or with a spatial index instead of dense
  distance matrices (5,000 projected points in 0.3 s rather than 3 s);
  [`thin_by_cell()`](https://evolecolgroup.github.io/tidysdm/dev/reference/thin_by_cell.md)
  and
  [`thin_by_cell_time()`](https://evolecolgroup.github.io/tidysdm/dev/reference/thin_by_cell_time.md)
  only read the cells they need. For a given seed, they keep the same
  points as before.
- Prediction:
  [`predict()`](https://rspatial.github.io/terra/reference/predict.html)
  for `simple_ensemble` and `repeat_ensemble` is vectorised,
  preprocesses new data once for members sharing a recipe, and only
  predicts with the members that pass `metric_thresh`;
  [`predict_raster()`](https://evolecolgroup.github.io/tidysdm/dev/reference/predict_raster.md)
  has dedicated ensemble methods and makes fewer copies (a repeat
  ensemble in 0.1 s rather than 3.2 s).
- [`extrapol_mess()`](https://evolecolgroup.github.io/tidysdm/dev/reference/extrapol_mess.md),
  [`filter_collinear()`](https://evolecolgroup.github.io/tidysdm/dev/reference/filter_collinear.md)
  (VIFs from the inverse correlation matrix, correlations streamed from
  rasters),
  [`niche_overlap()`](https://evolecolgroup.github.io/tidysdm/dev/reference/niche_overlap.md),
  [`boyce_cont()`](https://evolecolgroup.github.io/tidysdm/dev/reference/boyce_cont.md),
  [`tss_max()`](https://evolecolgroup.github.io/tidysdm/dev/reference/tss_max.md),
  [`kap_max()`](https://evolecolgroup.github.io/tidysdm/dev/reference/kap_max.md),
  [`optim_thresh()`](https://evolecolgroup.github.io/tidysdm/dev/reference/optim_thresh.md),
  [`maxnet_fit()`](https://evolecolgroup.github.io/tidysdm/dev/reference/maxnet_fit.md),
  [`blockcv2rsample()`](https://evolecolgroup.github.io/tidysdm/dev/reference/blockcv2rsample.md)
  and
  [`blockcv2initial_split()`](https://evolecolgroup.github.io/tidysdm/dev/reference/blockcv2initial_split.md)
  (less memory for leave-one-out),
  [`check_splits_balance()`](https://evolecolgroup.github.io/tidysdm/dev/reference/check_splits_balance.md),
  [`dist_pres_vs_bg()`](https://evolecolgroup.github.io/tidysdm/dev/reference/dist_pres_vs_bg.md),
  [`pairs()`](https://rspatial.github.io/terra/reference/pairs.html),
  [`explain_tidysdm()`](https://evolecolgroup.github.io/tidysdm/dev/reference/explain_tidysdm.md),
  [`add_repeat()`](https://evolecolgroup.github.io/tidysdm/dev/reference/add_repeat.md)
  and the `spatial_recipe` methods are faster.

### Bug fixes

- Ensembles and prediction:
  - [`predict()`](https://rspatial.github.io/terra/reference/predict.html)
    for
    [`maxent()`](https://evolecolgroup.github.io/tidysdm/dev/reference/maxent.md)
    models with missing values in `new_data` dropped those rows (so
    ensembles with a
    [`maxent()`](https://evolecolgroup.github.io/tidysdm/dev/reference/maxent.md)
    member failed); they are now predicted as `NA`.
  - `predict_raster(filename = )` writes the layer names, categories and
    time of the returned raster, and works with several categorical
    layers (e.g. `type = "class"` with two `fun`, or
    `by_repeat = TRUE`).
  - [`predict()`](https://rspatial.github.io/terra/reference/predict.html)
    for ensembles no longer fails with `metric_thresh` when a model has
    a missing value for that metric (the model fails the threshold), and
    [`predict.simple_ensemble()`](https://evolecolgroup.github.io/tidysdm/dev/reference/predict.simple_ensemble.md)
    gives an error when a requested aggregating `fun` is missing from
    the calibration table.
  - [`predict.repeat_ensemble()`](https://evolecolgroup.github.io/tidysdm/dev/reference/predict.repeat_ensemble.md)
    class predictions: a numeric `class_thresh` (or the default 0.5)
    needs no calibration, a missing calibration gives a clear error
    instead of skipping repeats, and the first level of the response is
    the presence class (as for `simple_ensemble`).
  - [`add_repeat()`](https://evolecolgroup.github.io/tidysdm/dev/reference/add_repeat.md)
    removes any class threshold calibration (with a warning), and checks
    that the added repeat has the same metrics.
  - [`calib_class_thresh()`](https://evolecolgroup.github.io/tidysdm/dev/reference/calib_class_thresh.md),
    `predict.simple_ensemble(new_data = NULL)` and
    [`gam_formula()`](https://evolecolgroup.github.io/tidysdm/dev/reference/gam_formula.md)
    work with recipes with steps such as `step_poly()`, `step_dummy()`
    or `step_pca()`;
    [`gam_formula()`](https://evolecolgroup.github.io/tidysdm/dev/reference/gam_formula.md)
    only adds smooths for numeric predictors and accepts a single one.
  - [`optim_thresh()`](https://evolecolgroup.github.io/tidysdm/dev/reference/optim_thresh.md)
    gives an error for an invalid `metric`.
  - [`explain_tidysdm()`](https://evolecolgroup.github.io/tidysdm/dev/reference/explain_tidysdm.md)
    with `by_workflow = TRUE`: labels of `repeat_ensemble` explainers
    include the repeat id, and recipes with steps are detected.
- Predictors:
  - [`clamp_predictors()`](https://evolecolgroup.github.io/tidysdm/dev/reference/clamp_predictors.md)
    and
    [`extrapol_mess()`](https://evolecolgroup.github.io/tidysdm/dev/reference/extrapol_mess.md)
    match `training` to the layers of `x` by name, not by position;
    [`extrapol_mess()`](https://evolecolgroup.github.io/tidysdm/dev/reference/extrapol_mess.md)
    works with tibbles and returns `NA` for rows where all predictors
    are `NA`.
  - [`filter_collinear()`](https://evolecolgroup.github.io/tidysdm/dev/reference/filter_collinear.md):
    the `to_keep` checks use absolute correlations and catch any missing
    variable, `to_remove` is right with `names = FALSE`, and one
    variable left (or all in `to_keep`) no longer gives an error.
  - [`dist_pres_vs_bg()`](https://evolecolgroup.github.io/tidysdm/dev/reference/dist_pres_vs_bg.md)
    and
    [`plot_pres_vs_bg()`](https://evolecolgroup.github.io/tidysdm/dev/reference/plot_pres_vs_bg.md)
    only use numeric variables.
- Sampling and thinning:
  - The `*_time()` functions handle the time axis of `stars` objects
    consistently, work with rasters with a single time step, and with
    `sf` objects whose geometry column is not called “geometry”.
  - [`thin_by_dist_time()`](https://evolecolgroup.github.io/tidysdm/dev/reference/thin_by_dist_time.md)
    with times within a day of 1970-01-01, and
    [`thin_by_dist()`](https://evolecolgroup.github.io/tidysdm/dev/reference/thin_by_dist.md)
    with a `data.frame` (rows are returned unchanged).
  - [`thin_by_cell()`](https://evolecolgroup.github.io/tidysdm/dev/reference/thin_by_cell.md)
    with conflicting coordinate names, and
    [`thin_by_cell_time()`](https://evolecolgroup.github.io/tidysdm/dev/reference/thin_by_cell_time.md)
    passes the coordinate names on.
  - [`sample_background()`](https://evolecolgroup.github.io/tidysdm/dev/reference/sample_background.md)
    and
    [`sample_pseudoabs()`](https://evolecolgroup.github.io/tidysdm/dev/reference/sample_pseudoabs.md)
    no longer warn when exactly `n` cells are available.
- Other:
  - [`check_splits_balance()`](https://evolecolgroup.github.io/tidysdm/dev/reference/check_splits_balance.md)
    swapped the counts of the analysis and assessment sets.
  - [`boyce_cont()`](https://evolecolgroup.github.io/tidysdm/dev/reference/boyce_cont.md)
    with case weights from `hardhat` (e.g. when tuning with case
    weights).
  - [`maxnet_fit()`](https://evolecolgroup.github.io/tidysdm/dev/reference/maxnet_fit.md)
    with a plain `data.frame`,
    [`maxent()`](https://evolecolgroup.github.io/tidysdm/dev/reference/maxent.md)
    quosure capture, `tunable.maxent()` metadata and single-class
    prediction.
  - [`check_sdm_presence()`](https://evolecolgroup.github.io/tidysdm/dev/reference/check_sdm_presence.md)
    evaluates `presence_level` as a normal argument.
  - `prep()` and `bake()` for `spatial_recipe` objects pass `verbose`
    on, accept `new_data` by position, and avoid a deprecation warning
    from `recipes` \>= 1.3.0.
  - Clearer error and warning messages.

### Other changes

- Requires `dplyr` \>= 1.2.0.
- `inst/extdata/lacerta_rep_ens.rds`, an unused early copy of the
  example repeat ensemble, is removed (use the dataset
  `lacerta_rep_ens`).
- The articles on palaeodata and on additional `tidymodels` features are
  no longer vignettes: they are only on the package website.

## `tidysdm` 1.0.4

CRAN release: 2025-12-13

- improve documentation of `calib_class_threshold` and implement
  `collect_calib_thresh`
- update saved objects to the new version of `xgboost`

## `tidysdm` 1.0.3

CRAN release: 2025-09-05

- add `mgcv` to suggested packages to deal with upcoming changes in
  `ggplot2` 4.0.0

## `tidysdm` 1.0.2

CRAN release: 2025-08-22

- when using
  [`predict_raster()`](https://evolecolgroup.github.io/tidysdm/dev/reference/predict_raster.md),
  process the raster in chunks if it is too large to fit in memory.
- run tests relying on suggested packages on if those packages are
  already installed

## `tidysdm` 1.0.0

CRAN release: 2025-03-05

- add interoperability with `stars` (thanks to
  [@btupper](https://github.com/btupper))
- fixed inverted plots for `explain_tidysdm` when plotting for all
  workflows.
- when using `explain_tidysdm` with a recipe that contains steps, data
  have to be passed explicitly to the `data` argument
- implement `make_mask_from_presence` to define the area of interest
- check time units of rasters for
  [`sample_background_time()`](https://evolecolgroup.github.io/tidysdm/dev/reference/sample_background_time.md)
  and `sample_pseudo_absences_time()` (thanks to
  [@zpmdal](https://github.com/zpmdal))
- show the use of map projections in the overview vignette, and make
  sure that projections are properly handled in functions such as
  `thin_by_cell` and `thin_by_dist`

## `tidysdm` 0.9.5

CRAN release: 2024-06-23

- implement clamping and MESS to manage extrapolation
- clearly separate sampling of background vs pseudo-absences
- update vignettes

## `tidysdm` 0.9.4

CRAN release: 2024-03-05

- fix a but in the `predict*` functions that prevented a fixed threshold
  to be used to assign classes
- ensure compatibility with upcoming changes in `tune`

## `tidysdm` 0.9.3

CRAN release: 2024-01-17

- fix bug in `filter_high_cor` due to changes in `terra` 1.6.75
- implement `collect_metrics` for ensembles.

## `tidysdm` 0.9.2

CRAN release: 2023-11-13

- Release on CRAN

## `tidysdm` 0.9.1

- Add a `spatial_recipe` class. This is a BREAKING change that makes
  previously saved objects unusable, but old code will work as expected.
- Additional articles showing how to use additional `tidymodels`
  features, and how to debug errors.
- Integration of DALEX to explain models.
- More functions to select variables.

## `tidysdm` 0.9.0

- Initial release on GitHub.
