skip_if_not_installed("earth")
test_that("calibrate class thresholds for simple_ensemble", {
  # class predictions
  ## now add some models (the first 3) using default metric
  test_ens <- simple_ensemble() %>% add_member(two_class_res[1:3, ],
    metric = "roc_auc"
  )
  # first we calibrate the model
  test_ens <- calib_class_thresh(test_ens, class_thresh = "tss_max")
  expect_true(nrow(attr(test_ens, "class_thresholds")) == 4)
  expect_message(
    test_ens <- calib_class_thresh(test_ens, class_thresh = "tss_max"),
    "this ensemble is already calibrated"
  )
  # now add another calibration
  test_ens <- calib_class_thresh(test_ens, class_thresh = c("sens", 0.9))
  expect_true(nrow(attr(test_ens, "class_thresholds")) == 8)

  # test collection of thresholds
  class_thresh_df <- collect_class_thresh(test_ens)
  expect_true(nrow(class_thresh_df) == 8)
  # check that we get an error if we try to collect from a non-ensemble object
  expect_error(
    collect_class_thresh(two_class_res),
    "no method available for this object type:"
  )
})

test_that("calib_class_thresh errors for non-ensemble objects", {
  expect_error(
    calib_class_thresh(two_class_res, class_thresh = "tss_max"),
    "no method available for this object type"
  )
})

test_that("calibrate class thresholds for repeat_ensemble", {
  # check that we have no calibration info for the lacerta_rep_ens
  expect_null(attr(lacerta_rep_ens, "class_thresholds_list"))
  # extract the last simple ensemble for later
  test_ens <- get_repeat(lacerta_rep_ens, 3)
  # this should not have any class thresholds
  expect_null(attr(test_ens, "class_thresholds"))


  # first we calibrate the model
  lacerta_rep_ens <- calib_class_thresh(lacerta_rep_ens,
    class_thresh = c("sens", 0.9)
  )
  expect_true(length(attr(lacerta_rep_ens, "class_thresholds_list")) == 3)
  # the names of the three elements should be the same as the names of the three
  # repeats
  expect_true(
    all(
      names(
        attr(
          lacerta_rep_ens, "class_thresholds_list"
        )
      ) %in%
        unique(lacerta_rep_ens$rep_id)
    )
  )
  # extract the first repeat and check that its class thresholds are the same
  # as those from a simple_ensemble with the same modelslass
  extracted_ens <- get_repeat(lacerta_rep_ens, 3)
  # this should have a class thresholds attribute
  expect_true(!is.null(attr(extracted_ens, "class_thresholds", exact = TRUE)))
  # now check that the class thresholds are the same as those from a
  # simple_ensemble
  test_ens <- calib_class_thresh(test_ens, class_thresh = c("sens", 0.9))
  expect_equal(
    attr(extracted_ens, "class_thresholds", exact = TRUE),
    attr(test_ens, "class_thresholds", exact = TRUE)
  )
})

test_that("warns when metric_thresh excludes all models in some repeats", {
  # with boyce_cont > 0.85, only rep_01 has a model passing the threshold
  expect_warning(
    calib_rep_ens <- calib_class_thresh(
      lacerta_rep_ens,
      class_thresh = c("sens", 0.9),
      metric_thresh = c("boyce_cont", 0.85)
    ),
    "Skipped repeats with no models passing metric_thresh: rep_02, rep_03"
  )
  expect_identical(
    names(attr(calib_rep_ens, "class_thresholds_list")),
    "rep_01"
  )
})

test_that("errors when metric_thresh excludes all models in ALL repeats", {
  expect_error(
    suppressWarnings(
      calib_class_thresh(
        lacerta_rep_ens,
        class_thresh = c("sens", 0.9),
        metric_thresh = c("boyce_cont", 1.0)
      )
    ),
    "No repeats had any models passing metric_thresh"
  )
})

test_that("calib_class_thresh works with stepped recipes (step_poly)", {
  lacerta_df <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
    package = "tidysdm"
  )) %>%
    sf::st_drop_geometry() %>%
    dplyr::select(class, bio05, bio06)
  rec_poly <- recipes::recipe(class ~ ., data = lacerta_df) %>%
    recipes::step_poly(bio05, bio06, degree = 2)
  rec_base <- recipes::recipe(class ~ ., data = lacerta_df)

  set.seed(123)
  folds <- rsample::vfold_cv(lacerta_df, v = 3)
  wset <- workflowsets::workflow_set(
    preproc = list(poly = rec_poly, base = rec_base),
    models = list(glm = sdm_spec_glm(), glm2 = sdm_spec_glm()),
    cross = FALSE
  )
  res <- wset %>%
    workflowsets::workflow_map(
      "fit_resamples",
      resamples = folds,
      metrics = sdm_metric_set(),
      control = control_ensemble_resamples()
    )
  ens <- simple_ensemble() %>% add_member(res, metric = "roc_auc")
  ens <- calib_class_thresh(ens, class_thresh = "tss_max")
  expect_identical(nrow(collect_class_thresh(ens)), 4L)
  preds <- stats::predict(ens, new_data = lacerta_df, type = "class",
    class_thresh = "tss_max"
  )
  expect_identical(nrow(preds), nrow(lacerta_df))
  expect_true(is.factor(preds$mean))
})
