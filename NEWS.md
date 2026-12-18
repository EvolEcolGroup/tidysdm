# `tidysdm` 1.1.0
* add examples to the help pages of all exported functions.
* speed up `extrapol_mess()` by pre-sorting training columns, streaming
  predictors with `pmin.int()` (eliminating pixel-wise `apply()` loops),
  skipping `NA` cells, and processing `SpatRasterDataset` time series in a
  single pass
* speed up `sample_background()`, `sample_pseudoabs()`,
  `sample_background_time()`, `sample_pseudoabs_time()`, and
  `make_mask_from_presence()`: use O(M) exponential-key sampling and layer-1
  reads for `method = "bias"`, crop to `dist_max` before masking, match times
  in O(N log T) without repeated `bind_rows()`/`sf` rebuilds, and use
  `sf::st_combine()` for presence masks
* `sample_background()` and `sample_background_time()` with
  `method = "bias"` now sample different points for a given seed than
  earlier versions (from the same distribution), so results based on them
  change
* speed up spatial thinning: `thin_by_dist()` and `thin_by_dist_time()` now
  find neighbours on a grid (projected data) or with a spatial index (lonlat
  data) and thin a sparse adjacency graph, instead of dense O(N^2) matrices;
  `thin_by_cell()` extracts only candidate cells instead of scanning all
  raster cells, and `thin_by_cell_time()` matches times in O(N log T) and
  thins all time slices in a single pass; for a given seed, all keep the same
  points as before
* `thin_by_dist()` and `thin_by_dist_time()` now return the rows of a
  `data.frame` unchanged (the coordinates were moved to the last columns, and
  `sf` attributes were left behind)
* optimize `blockcv2rsample()` and `blockcv2initial_split()` to share a single
  copy of `data` via integer indices (O(n) instead of O(n^2) memory for LOO),
  stream `niche_overlap()` in 1-2 passes without temporary rasters, and speed
  up `check_splits_balance()`, `dist_pres_vs_bg()`, `pairs()`, and `recipe.sf()`
* speed up `filter_collinear()`: compute VIFs in O(p^3) via correlation matrix
  inversion instead of repeated regressions, stream exact Pearson correlations
  from `SpatRaster` objects in chunks without full-raster materialisation, and
  optimize `stars`, `data.frame`, and `cor_caret` paths; among exactly
  collinear variables, `method = "vif_step"` now removes the first one (ties
  between infinite VIFs were broken by rounding errors)
* optimize `predict_raster()` by removing per-chunk `dplyr` overhead and triple
  output copies, and add dedicated `simple_ensemble` and `repeat_ensemble`
  methods that hoist setup out of the chunk loop
* vectorize `predict()` for `simple_ensemble` and `repeat_ensemble` (replacing
  row-wise `apply()` loops and preprocessing new data once for members that
  share a preprocessor),
  stream repeat aggregations in `predict.repeat_ensemble()`, and speed up
  `bake.spatial_recipe()`, `explain_tidysdm()`, and `add_repeat()`
* fix `gam_formula()` failing on recipes that derive new numeric columns
  (such as `step_pca()`) and avoid re-prepping already trained recipes
* fix `calib_class_thresh()` and `predict.simple_ensemble(new_data = NULL)`
  failing on ensembles whose recipes contain preprocessing steps such as
  `step_poly()` or `step_dummy()`
* `sdm_spec_glm()` gains `quadratic = TRUE` (and `raw = FALSE`) to fit a
  quadratic logistic GLM (orthogonal degree-2 polynomials on continuous
  predictors) directly inside a shared `workflow_set()`
* `control_ensemble_grid()`, `control_ensemble_resamples()`, and
  `control_ensemble_bayes()` now accept `save_pred`, `save_workflow`, and `...`
  to forward options such as `parallel_over` and `pkgs`
* `maxnet_fit()` now deduplicates presences against background in O(n) before
  calling `maxnet::maxnet()` and forwards `...`; fix `maxent()` quosure
  capture, `tunable.maxent()` package metadata, and single-class prediction
* `boyce_cont()` now computes overlapping window counts in O(N log N) via
  `findInterval()` (and prefix sums for case weights)
* fix `boyce_cont()` with case weights from `hardhat` (e.g.
  `hardhat::importance_weights()`, used when tuning with case weights)
* fix class predictions of ensembles where the probability is `NA`: they
  are now `NA` (they were the second class)
* fix Warren's I in `niche_overlap()`: it now uses the corrected formula,
  `1 - H^2 / 2` (as ENMTools, `dismo` and `ecospat`), instead of
  `1 - H / sqrt(2)`; the previous values are `1 - sqrt(1 - I)`
* fix `niche_overlap()` for rasters with missing values in different cells:
  only the cells where both have values are now used (as in
  `dismo::nicheOverlap()`), and an error is raised if either raster has no
  values above zero there (it gave `D = I = 1`)
* fix `predict_raster()` with several categorical layers (e.g.
  `type = "class"` with two `fun`, or with `by_repeat = TRUE`), which failed
  with "cannot close a file that is not open"
* fix `predict()` for `maxent()` models when `new_data` has missing values:
  they dropped those rows (so that ensembles with a `maxent()` member
  failed); the rows are now predicted as `NA`
* fix `predict_raster(filename = )`: the file now has the layer names,
  categories and time of the returned raster (it had `lyr1`, `lyr2`, ...,
  no categories for class predictions, and no time)
* remove `inst/extdata/lacerta_rep_ens.rds`, an unused early copy of the
  example repeat ensemble (use the dataset `lacerta_rep_ens`)
* refit the example ensembles `lacerta_ensemble` and `lacerta_rep_ens` with
  this version: their `maxent()` members now predict the class `NA` for rows
  with missing values (they gave "background"), and `lacerta_ensemble` is
  fitted to the background points that `sample_background(method = "bias")`
  draws in this version, as in the overview vignette
* `inst/extdata/lacerta_thin_all_vars.rds` now has the same background
  points as `lacerta_ensemble` (as drawn in the overview vignette)
* `tss_max()`, `kap_max()`, and `optim_thresh()` now compute exact confusion
  matrices in a single O(N log N) pass (removing the 1,000-quantile
  approximation for large datasets, and the rounding of thresholds to 8
  decimals, which could shift them past a data value) and add a `tss()`
  method for `sf` objects; optimal thresholds and the metrics can change
* `spatial_initial_split()`: `strategy` can now also be given by name (e.g.
  `"spatial_block_cv"`, from a configuration file), as
  `spatialsample::spatial_block_cv`, or as a function stored in a variable
  (#113)
* `boyce_cont()` gains a `min_windows` argument (default 3): if fewer distinct
  windows are left, it now returns `NA` with a warning, rather than a
  meaningless value (with two windows, the index was always 1 or -1, however
  weak the predictions). This only changes results where fewer than 3 distinct
  windows were left; set `min_windows = 2` for the previous behaviour. With a
  single window left, the new warning replaces the uninformative "the standard
  deviation is zero" (#95, #111)
* `predict()` for `simple_ensemble` and `repeat_ensemble` objects no longer
  fails with `metric_thresh` if a model has a missing value for that metric
  (e.g. `boyce_cont` was `NA` in all folds); such models now fail the threshold
* `predict()` for `simple_ensemble` objects now only predicts with the models
  that pass `metric_thresh`, rather than predicting with all models and then
  discarding some: this saves time (e.g. in `predict_raster()`), and a model
  excluded by the threshold can no longer make the prediction fail
* fix bug in predict.simple_ensemble where weights were ignored 
  for "weighted mean"
* implement better prediction logic for `repeat_ensembles`, grouping
  by repeat
* implement `calib_class_thresh` method for `repeat_ensembles`
* `add_repeat()` now removes any class threshold calibration from the
  `repeat_ensemble` (with a warning), as it might be inconsistent with the
  added repeats; previously, the new repeats were left uncalibrated, and
  a reused `rep_id` could inherit a stale calibration
* fix `predict.repeat_ensemble` for class predictions: a numeric
  `class_thresh` (or the default of 0.5) no longer requires calibration;
  a metric `class_thresh` gives a clear error if the ensemble is not
  calibrated for that combination of `class_thresh` and `metric_thresh`,
  rather than silently skipping repeats; the message about the default
  threshold is given only once
* implement `collect_calib_thresh` method for `repeat_ensembles`
* resolve conflicting coords names in `thin_by_cell()`
* make sure that coords name is passed on by `thin_by_cell_time()`
* extend support for all methods from `blockCV`, and allow the creation of
  an initial split from a `blockCV` object
* fix `explain_tidysdm()` passing the response to DALEX as 1/2 rather than
  1 (presence) / 0 (absence); this corrupted the default loss used by
  `DALEX::model_parts()` (variable importance) and `DALEX::model_performance()`
* fix labels of explainers created by `explain_tidysdm()` with
  `by_workflow = TRUE` for `repeat_ensemble` objects, which now include the
  repeat id
* `explain_tidysdm()` with `by_workflow = TRUE` now correctly detects recipes
  with steps (and asks for `data` to be provided), as it already did for the
  whole ensemble
* fix `check_splits_balance()`, which swapped the counts for the analysis and
  assessment sets (and for the training and testing sets of an initial split)
* fix the `to_remove` attribute returned by `filter_collinear()` with
  `names = FALSE`, which listed the indices of all variables
* fix errors in `filter_collinear()` when only one variable is left to
  evaluate (e.g. when removing one of two collinear variables, or after
  removing the variables correlated with those in `to_keep`), or when all
  variables are in `to_keep`
* `filter_collinear()` now gives an informative error if any of the variables
  in `to_keep` is missing (previously only if all of them were), and checks
  the absolute correlation among the variables in `to_keep`, so that strong
  negative correlations are also caught
* fix `clamp_predictors()` for `SpatRaster` objects, which applied the limits
  from `training` by position rather than by name, giving wrong results if
  the columns of `training` were in a different order from the layers of `x`,
  or if `x` had additional layers; layers (or datasets of a
  `SpatRasterDataset`) that are not in `training` are now left unchanged
* fix `extrapol_mess()`, which matched the columns of `training` to the layers
  of `x` (or the columns of a `data.frame`) by position rather than by name;
  the `data.frame` method now also works with tibbles
* `extrapol_mess()` for a `data.frame` now returns `NA` for rows where all
  predictors are `NA`, as the raster methods do (it returned `Inf`, with a
  warning)
* fix `maxnet_fit()` (and thus fitting a `maxent()` model) when `data` is a
  plain `data.frame` rather than a tibble
* fix `gam_formula()`, which added smooths for all predictors (including
  factors), malformed the formula when factors were present, and refused
  recipes with a single numeric predictor
* `autoplot()` for `simple_ensemble` now gives rank 1 to the best workflow,
  as documented (previously the workflow with the lowest value of the
  metric was ranked first, i.e. the worst one for metrics such as AUC)
* `optim_thresh()` (and thus `calib_class_thresh()`) now gives an error for an
  invalid `metric`, rather than returning the string "invalid metric"
* fix the threshold for a target sensitivity (e.g. `class_thresh =
  c("sensitivity", 0.9)`), which could give a sensitivity below the target,
  and returned the lowest possible threshold (i.e. a sensitivity of 1) for
  targets below the minimum achievable sensitivity; the highest threshold
  that achieves at least the target sensitivity is now used
* fix the `weighted_median` used to combine predictions in ensembles, which
  returned multiple values (and thus a malformed prediction) when two values
  were equally close to half of the cumulative weight, and differed from the
  median when all weights were equal
* `add_repeat()` now checks that the repeat being added has the same set of
  metrics as the `repeat_ensemble` (previously, only metrics that were all
  different were caught, and the same metrics in a different order gave an
  error)
* class predictions from `predict.repeat_ensemble()` now treat the first level
  of the response as the presence class (as for `simple_ensemble`), rather
  than requiring it to be called "presence"
* `check_sdm_presence()` now evaluates `presence_level` as a normal argument,
  so that it can be passed as a variable (previously the name of the variable
  was used as the level)
* fix `sample_background_time()` and `sample_pseudoabs_time()` with
  `return_pres = TRUE` for `sf` objects whose geometry column is not called
  "geometry"
* consistent handling of the time axis of `stars` objects in
  `sample_background_time()` (which previously lost the time axis unless
  times were `POSIXct`), `sample_pseudoabs_time()` and `thin_by_cell_time()`
  (which previously failed if times were `POSIXct` or `Date`)
* fix the `*_time()` functions (e.g. `sample_pseudoabs_time()` and
  `thin_by_cell_time()`) for rasters with a single time step (warning if any
  date differs from that time step)
* fix `thin_by_dist_time()` when times are within a day of 1970-01-01, for
  which time intervals were computed in seconds rather than days
* `sample_background()` and `sample_pseudoabs()` no longer warn that there are
  fewer available cells than requested when the number of available cells is
  exactly `n`
* the `verbose` argument of `prep()` is now passed on for `spatial_recipe`
  objects (it was always set to `FALSE`)
* fix `bake()` and `prep()` for `spatial_recipe` objects when `new_data` (or
  `training`) is given by position (e.g. `bake(rec, data)`, which failed with
  "Can't select columns with `new_data`"), and avoid the deprecation warning
  for `strings_as_factors` from `recipes` >= 1.3.0
* require `dplyr` >= 1.2.0, which provides `dplyr::recode_values()` (used by
  `maxnet_fit()` and `autoplot()` for spatial initial splits)
* improve the formatting of several error and warning messages
* `dist_pres_vs_bg()` and `plot_pres_vs_bg()` now only use numeric variables
  (as intended), rather than failing if other columns (e.g. factors or ids)
  are present
* `predict.simple_ensemble()` now errors if a requested aggregating `fun` is
  missing from the ensemble's calibration table
* `filter_collinear(method = "cor_caret")`: fix comparison of mean absolute
  correlations to compare variable `i` against variable `j` rather than all
  rows except `j` (a bug inherited from `caret::findCorrelation()`)
* `spatial_initial_split()`: rename `prop` to `prop_test` to clarify that it
  gives the testing proportion (`prop` is deprecated)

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
