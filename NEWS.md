# tidysdm (development version)

* `blockcv2rsample()` and `blockcv2initial_split()` now support `cv_knndm` and
  `cv_group` objects from `blockCV` (#123)

# `tidysdm` 1.1.0

Most functions are much faster, quadratic GLMs can be fitted in a workflow
set, and many bugs are fixed. Some results change: see below.

## Results that change

* Thresholds are now exact: `tss_max()`, `kap_max()` and `optim_thresh()`
  (and thus `calib_class_thresh()`) build exact confusion matrices, rather
  than approximating with 1,000 quantiles on large datasets and rounding
  thresholds to 8 decimals. Optimal thresholds and these metrics can change.
* `sample_background()` and `sample_background_time()` with
  `method = "bias"` sample different points for a given seed (from the same
  distribution).
* Warren's I in `niche_overlap()` now uses the corrected formula,
  `1 - H^2 / 2` (as ENMTools, `dismo` and `ecospat`), instead of
  `1 - H / sqrt(2)`; the previous values are `1 - sqrt(1 - I)`. Only cells
  with values in both rasters are now used (as `dismo::nicheOverlap()`).
* `boyce_cont()` returns `NA`, with a warning, when fewer than `min_windows`
  (a new argument, default 3) distinct windows are left; with two windows
  the index was always 1 or -1 (#95, #111). Set `min_windows = 2` for the
  previous behaviour.
* `filter_collinear()`: `method = "cor_caret"` compares mean absolute
  correlations correctly (a bug inherited from `caret::findCorrelation()`),
  and among exactly collinear variables `method = "vif_step"` removes the
  first one (ties were broken by rounding errors).
* `explain_tidysdm()` passes the response to DALEX as 1 (presence) / 0
  (absence) rather than 1/2, which corrupted the default loss of
  `DALEX::model_parts()` and `DALEX::model_performance()`.
* `autoplot()` for `simple_ensemble` gives rank 1 to the best workflow, as
  documented (it ranked the worst first for metrics such as AUC).
* The threshold for a target sensitivity (e.g. `class_thresh =
  c("sensitivity", 0.9)`) is now the highest one that reaches the target
  (it could fall below it).
* The weighted median used to combine ensemble predictions is now correct
  for ties and equal weights, and `"weighted_mean"` uses the weights.
* Class predictions of ensembles are `NA` where the probability is `NA`
  (they were the second class).
* The example ensembles `lacerta_ensemble` and `lacerta_rep_ens`, and
  `inst/extdata/lacerta_thin_all_vars.rds`, are refitted with this version,
  as in the overview vignette.

## New features

* `sdm_spec_glm()` gains `quadratic = TRUE` (and `raw = FALSE`) to fit a
  quadratic logistic GLM (orthogonal degree-2 polynomials of the continuous
  predictors) inside a shared `workflow_set()`.
* `calib_class_thresh()` and `collect_class_thresh()` work on
  `repeat_ensemble` objects, and their predictions are grouped by repeat.
* `control_ensemble_grid()`, `control_ensemble_resamples()` and
  `control_ensemble_bayes()` accept `save_pred`, `save_workflow` and `...`
  (e.g. `parallel_over` and `pkgs`).
* `spatial_initial_split()`: `strategy` can be given by name (e.g.
  `"spatial_block_cv"`) or as a function stored in a variable (#113), and
  `prop` is renamed `prop_test`, the testing proportion (`prop` is
  deprecated).
* All the methods of `blockCV` are supported, and an initial split can be
  made from a `blockCV` object.
* `tss()` has a method for `sf` objects.
* Every exported function now has examples in its help page.

## Speed

* Sampling (`sample_background()`, `sample_pseudoabs()` and their `_time()`
  versions, `make_mask_from_presence()`): faster bias sampling, cropping to
  `dist_max` before masking, and matching of times in O(N log T).
* Thinning: `thin_by_dist()` and `thin_by_dist_time()` find neighbours on a
  grid or with a spatial index instead of dense distance matrices (5,000
  projected points in 0.3 s rather than 3 s); `thin_by_cell()` and
  `thin_by_cell_time()` only read the cells they need. For a given seed,
  they keep the same points as before.
* Prediction: `predict()` for `simple_ensemble` and `repeat_ensemble` is
  vectorised, preprocesses new data once for members sharing a recipe, and
  only predicts with the members that pass `metric_thresh`;
  `predict_raster()` has dedicated ensemble methods and makes fewer copies
  (a repeat ensemble in 0.1 s rather than 3.2 s).
* `extrapol_mess()`, `filter_collinear()` (VIFs from the inverse
  correlation matrix, correlations streamed from rasters), `niche_overlap()`,
  `boyce_cont()`, `tss_max()`, `kap_max()`, `optim_thresh()`,
  `maxnet_fit()`, `blockcv2rsample()` and `blockcv2initial_split()` (less
  memory for leave-one-out), `check_splits_balance()`, `dist_pres_vs_bg()`,
  `pairs()`, `explain_tidysdm()`, `add_repeat()` and the `spatial_recipe`
  methods are faster.

## Bug fixes

* Ensembles and prediction:
  * `predict()` for `maxent()` models with missing values in `new_data`
    dropped those rows (so ensembles with a `maxent()` member failed); they
    are now predicted as `NA`.
  * `predict_raster(filename = )` writes the layer names, categories and
    time of the returned raster, and works with several categorical layers
    (e.g. `type = "class"` with two `fun`, or `by_repeat = TRUE`).
  * `predict()` for ensembles no longer fails with `metric_thresh` when a
    model has a missing value for that metric (the model fails the
    threshold), and `predict.simple_ensemble()` gives an error when a
    requested aggregating `fun` is missing from the calibration table.
  * `predict.repeat_ensemble()` class predictions: a numeric `class_thresh`
    (or the default 0.5) needs no calibration, a missing calibration gives a
    clear error instead of skipping repeats, and the first level of the
    response is the presence class (as for `simple_ensemble`).
  * `add_repeat()` removes any class threshold calibration (with a warning),
    and checks that the added repeat has the same metrics.
  * `calib_class_thresh()`, `predict.simple_ensemble(new_data = NULL)` and
    `gam_formula()` work with recipes with steps such as `step_poly()`,
    `step_dummy()` or `step_pca()`; `gam_formula()` only adds smooths for
    numeric predictors and accepts a single one.
  * `optim_thresh()` gives an error for an invalid `metric`.
  * `explain_tidysdm()` with `by_workflow = TRUE`: labels of
    `repeat_ensemble` explainers include the repeat id, and recipes with
    steps are detected.
* Predictors:
  * `clamp_predictors()` and `extrapol_mess()` match `training` to the
    layers of `x` by name, not by position; `extrapol_mess()` works with
    tibbles and returns `NA` for rows where all predictors are `NA`.
  * `filter_collinear()`: the `to_keep` checks use absolute correlations and
    catch any missing variable, `to_remove` is right with `names = FALSE`,
    and one variable left (or all in `to_keep`) no longer gives an error.
  * `dist_pres_vs_bg()` and `plot_pres_vs_bg()` only use numeric variables.
* Sampling and thinning:
  * The `*_time()` functions handle the time axis of `stars` objects
    consistently, work with rasters with a single time step, and with `sf`
    objects whose geometry column is not called "geometry".
  * `thin_by_dist_time()` with times within a day of 1970-01-01, and
    `thin_by_dist()` with a `data.frame` (rows are returned unchanged).
  * `thin_by_cell()` with conflicting coordinate names, and
    `thin_by_cell_time()` passes the coordinate names on.
  * `sample_background()` and `sample_pseudoabs()` no longer warn when
    exactly `n` cells are available.
* Other:
  * `check_splits_balance()` swapped the counts of the analysis and
    assessment sets.
  * `boyce_cont()` with case weights from `hardhat` (e.g. when tuning with
    case weights).
  * `maxnet_fit()` with a plain `data.frame`, `maxent()` quosure capture,
    `tunable.maxent()` metadata and single-class prediction.
  * `check_sdm_presence()` evaluates `presence_level` as a normal argument.
  * `prep()` and `bake()` for `spatial_recipe` objects pass `verbose` on,
    accept `new_data` by position, and avoid a deprecation warning from
    `recipes` >= 1.3.0.
  * Clearer error and warning messages.

## Other changes

* Requires `dplyr` >= 1.2.0.
* `inst/extdata/lacerta_rep_ens.rds`, an unused early copy of the example
  repeat ensemble, is removed (use the dataset `lacerta_rep_ens`).
* The articles on palaeodata and on additional `tidymodels` features are no
  longer vignettes: they are only on the package website.

# `tidysdm` 1.0.4
* improve documentation of `calib_class_threshold` and implement 
  `collect_calib_thresh`
* update saved objects to the new version of `xgboost`

# `tidysdm` 1.0.3
* add `mgcv` to suggested packages to deal with upcoming changes in `ggplot2`
  4.0.0

# `tidysdm` 1.0.2
* when using `predict_raster()`, process the raster in chunks if it is too
  large to fit in memory.
* run tests relying on suggested packages on if those packages are already
  installed

# `tidysdm` 1.0.0
* add interoperability with `stars` (thanks to @btupper)
* fixed inverted plots for `explain_tidysdm` when plotting for all workflows.
* when using `explain_tidysdm` with a recipe that contains steps, data have to be
  passed explicitly to the `data` argument
* implement `make_mask_from_presence` to define the area of interest
* check time units of rasters for `sample_background_time()` and 
  `sample_pseudo_absences_time()` (thanks to @zpmdal)
* show the use of map projections in the overview vignette, and make sure that
  projections are properly handled in functions such as `thin_by_cell`
  and `thin_by_dist`

# `tidysdm` 0.9.5
* implement clamping and MESS to manage extrapolation
* clearly separate sampling of background vs pseudo-absences
* update vignettes

# `tidysdm` 0.9.4
* fix a but in the `predict*` functions that prevented a fixed threshold to be used
  to assign classes
* ensure compatibility with upcoming changes in `tune`


# `tidysdm` 0.9.3
* fix bug in `filter_high_cor` due to changes in `terra` 1.6.75
* implement `collect_metrics` for ensembles.

# `tidysdm` 0.9.2
* Release on CRAN

# `tidysdm` 0.9.1
* Add a `spatial_recipe` class. This is a BREAKING change that makes previously
saved objects unusable, but old code will work as expected.
* Additional articles showing how to use additional `tidymodels` features, and
how to debug errors.
* Integration of DALEX to explain models.
* More functions to select variables.

# `tidysdm` 0.9.0
* Initial release on GitHub.
