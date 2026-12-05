test_that("predict correctly a repeated ensemble", {
  # create a dataset to predict from the dataset used in the first simple
  # ensemble
  new_data_ex <- workflowsets::extract_mold(
    lacerta_rep_ens$workflow[[1]]
  )$predictors
  # now predict the individual repeats
  pred_reps <- predict(lacerta_rep_ens, new_data = new_data_ex, fun = "none")
  # this should have 6 columns (3 repeat and 2 algorithms)
  expect_true(ncol(pred_reps) == 6)
  # now output predictions by repeat for weighted mean
  pred_by_repeat_wmean <- predict(lacerta_rep_ens,
    new_data = new_data_ex,
    fun = "weighted_mean", by_repeat = TRUE
  )
  # this should have 3 columns (one for each repeat)
  expect_true(ncol(pred_by_repeat_wmean) == 3)
  # now aggregate over repeats with the weighted mean
  pred_wmean <- predict(lacerta_rep_ens,
    new_data = new_data_ex,
    fun = "weighted_mean"
  )
  # this should have 1 column (the weighted mean across
  # repeats and members)
  expect_true(ncol(pred_wmean) == 1)
  # compute the mean across the three repeats of the weighted mean by hand
  apply(pred_by_repeat_wmean, 1, mean) %>% expect_equal(pred_wmean[, 1])
  # now predict the normal mean and check that it differs from the weighted mean
  pred_mean <- predict(lacerta_rep_ens, new_data = new_data_ex, fun = "mean")
  expect_false(all(pred_mean == pred_wmean))
  # now predict for all aggregating functions together
  pred_multi <- predict(lacerta_rep_ens,
    new_data = new_data_ex,
    fun = c("mean", "weighted_mean", "median", "weighted_median")
  )
  # this should have 3 columns (one for each function)
  expect_true(ncol(pred_multi) == 4)


  # each column in the multi-function output should match the corresponding
  # single-function prediction; this checks that mean is not accidentally
  # computed from both mean and weighted_mean columns, etc.
  pred_mean <- predict(lacerta_rep_ens,
    new_data = new_data_ex,
    fun = "mean"
  )
  pred_weighted_mean <- predict(lacerta_rep_ens,
    new_data = new_data_ex,
    fun = "weighted_mean"
  )
  pred_median <- predict(lacerta_rep_ens,
    new_data = new_data_ex,
    fun = "median"
  )
  pred_weighted_median <- predict(lacerta_rep_ens,
    new_data = new_data_ex,
    fun = "weighted_median"
  )

  expect_equal(pred_multi$mean, pred_mean$mean)
  expect_equal(pred_multi$weighted_mean, pred_weighted_mean$weighted_mean)
  expect_equal(pred_multi$median, pred_median$median)
  expect_equal(pred_multi$weighted_median, pred_weighted_median$weighted_median)


  # by_repeat should return one column per repeat for each requested function
  pred_multi_by_repeat <- predict(lacerta_rep_ens,
    new_data = new_data_ex,
    fun = c("mean", "weighted_mean", "median", "weighted_median"),
    by_repeat = TRUE
  )

  expect_equal(
    ncol(pred_multi_by_repeat),
    length(unique(lacerta_rep_ens$rep_id)) * 4
  )

  # check exact column matching by suffix
  expect_true(all(endsWith(
    names(pred_multi_by_repeat)[grepl("\\.mean$", names(pred_multi_by_repeat))],
    ".mean"
  )))
  expect_true(all(endsWith(
    names(pred_multi_by_repeat)[grepl(
      "\\.weighted_mean$",
      names(pred_multi_by_repeat)
    )],
    ".weighted_mean"
  )))

  # the aggregated mean should equal the row-wise mean of only the .mean columns
  mean_cols <- pred_multi_by_repeat[
    ,
    endsWith(names(pred_multi_by_repeat), ".mean"),
    drop = FALSE
  ]
  expect_equal(pred_multi$mean, rowMeans(mean_cols))

  # the aggregated weighted_mean should equal the row-wise mean of only the
  # .weighted_mean columns
  weighted_mean_cols <- pred_multi_by_repeat[
    ,
    endsWith(names(pred_multi_by_repeat), ".weighted_mean"),
    drop = FALSE
  ]
  expect_equal(pred_multi$weighted_mean, rowMeans(weighted_mean_cols))

  # same check for median and weighted_median
  median_cols <- pred_multi_by_repeat[
    ,
    endsWith(names(pred_multi_by_repeat), ".median"),
    drop = FALSE
  ]
  expect_equal(pred_multi$median, apply(median_cols, 1, stats::median))

  weighted_median_cols <- pred_multi_by_repeat[
    ,
    endsWith(names(pred_multi_by_repeat), ".weighted_median"),
    drop = FALSE
  ]
  expect_equal(
    pred_multi$weighted_median,
    apply(weighted_median_cols, 1, stats::median)
  )


  # check thresholding for repeated ensembles
  lacerta_rep_ens_calib <- calib_class_thresh(lacerta_rep_ens,
    class_thresh = c("tss_max")
  )

  # ensembles make prediction by class thresholding with a metric threshold
  pred_class_mean <- predict(lacerta_rep_ens_calib,
    new_data = new_data_ex,
    fun = "mean", type = "class", class_thresh = c("tss_max")
  )
  # this should have 1 column
  expect_true(ncol(pred_class_mean) == 1)
  # check with multiple fun
  pred_class_mean_mult <- predict(lacerta_rep_ens_calib,
    new_data = new_data_ex,
    fun = c("mean", "weighted_mean", "median"),
    type = "class", class_thresh = c("tss_max")
  )
  # expect mean to be the same independently if obtained by multiple fun
  expect_equal(
    pred_class_mean$mean.majority,
    pred_class_mean_mult$mean.majority
  )

  # check for error if we use "none" with multiple functions
  expect_error(
    predict(
      lacerta_rep_ens,
      new_data = new_data_ex,
      fun = c("mean", "none")
    ), "if 'fun' has length >1, it cannot be 'none'"
  )

  # throw an error if metric_thresh removes every model in every repeat
  expect_error(
    suppressWarnings(
      predict(
        lacerta_rep_ens,
        new_data = new_data_ex,
        fun = "mean",
        metric_thresh = c("boyce_cont", 0.99)
      )
    ),
    "All repeats were excluded by metric_thresh"
  )

  # check that binary prediction works with metric_thresh set
  # and class_fun = "majority"
  lacerta_rep_ens_calib_thresh <- calib_class_thresh(
    lacerta_rep_ens,
    class_thresh = "tss_max",
    metric_thresh = c("boyce_cont", 0.5)
  )
  pred_class_metric_thresh <- predict(
    lacerta_rep_ens_calib_thresh,
    new_data = new_data_ex,
    fun = "median",
    type = "class",
    class_fun = "majority",
    class_thresh = "tss_max",
    metric_thresh = c("boyce_cont", 0.5)
  )
  # should have 1 column and be a factor with presence/background levels
  expect_true(ncol(pred_class_metric_thresh) == 1)
  expect_true(is.factor(pred_class_metric_thresh[[1]]))
  # check that predict for repeated ensemble with type = "class"
  # and class_fun = "majority" outputs factor
  expect_true(is.factor(pred_class_metric_thresh[[1]]))


  # check that class_fun = "prop" returns the proportion of repeats
  # predicting "presence"
  pred_class_by_repeat <- predict(
    lacerta_rep_ens_calib_thresh,
    new_data = new_data_ex,
    fun = "median",
    type = "class",
    class_thresh = "tss_max",
    metric_thresh = c("boyce_cont", 0.5),
    by_repeat = TRUE
  )

  manual_prop <- rowSums(pred_class_by_repeat == "presence") /
    ncol(pred_class_by_repeat)

  pred_class_prop <- predict(
    lacerta_rep_ens_calib_thresh,
    new_data = new_data_ex,
    fun = "median",
    type = "class",
    class_fun = "prop",
    class_thresh = "tss_max",
    metric_thresh = c("boyce_cont", 0.5)
  )

  expect_equal(pred_class_prop$median.prop, manual_prop)

  # check that class_fun = "majority" maps majority presence to "presence",
  # independently of the order of factor levels
  pred_class_majority <- predict(
    lacerta_rep_ens_calib_thresh,
    new_data = new_data_ex,
    fun = "median",
    type = "class",
    class_fun = "majority",
    class_thresh = "tss_max",
    metric_thresh = c("boyce_cont", 0.5)
  )

  class_levels <- levels(pred_class_majority$median.majority)
  absence_level <- setdiff(class_levels, "presence")

  manual_majority <- factor(
    ifelse(manual_prop > 0.5, "presence", absence_level),
    levels = class_levels
  )

  expect_equal(pred_class_majority$median.majority, manual_majority)
})

test_that("predict skips repeats not calibrated because of metric_thresh", {
  new_data_ex <- workflowsets::extract_mold(
    lacerta_rep_ens$workflow[[1]]
  )$predictors

  # with boyce_cont > 0.85, only rep_01 has a model passing the threshold,
  # so only rep_01 is calibrated
  lacerta_rep_ens_calib <- suppressWarnings(calib_class_thresh(
    lacerta_rep_ens,
    class_thresh = c("sens", 0.9),
    metric_thresh = c("boyce_cont", 0.85)
  ))

  # predicting with the same metric_thresh skips the other repeats
  warns <- testthat::capture_warnings(
    pred_class <- predict(
      lacerta_rep_ens_calib,
      new_data = new_data_ex,
      type = "class",
      fun = "mean",
      class_thresh = c("sens", 0.9),
      metric_thresh = c("boyce_cont", 0.85)
    )
  )
  expect_length(warns, 2)
  expect_match(warns, "Skipping repeat rep_0[23] because all models")
  # the prediction is the one from rep_01 alone
  pred_rep_01 <- predict(
    get_repeat(lacerta_rep_ens_calib, "rep_01"),
    new_data = new_data_ex,
    type = "class",
    fun = "mean",
    class_thresh = c("sens", 0.9),
    metric_thresh = c("boyce_cont", 0.85)
  )
  expect_equal(pred_class$mean.majority, pred_rep_01$mean)

  # but the ensemble is not calibrated without metric_thresh
  expect_error(
    predict(
      lacerta_rep_ens_calib,
      new_data = new_data_ex,
      type = "class",
      fun = "mean",
      class_thresh = c("sens", 0.9)
    ),
    "this ensemble needs to be first calibrated"
  )
  # we can fix it if we calibrate with the same class_thresh but without
  # metric_thresh
  lacerta_rep_ens_calib <- suppressWarnings(calib_class_thresh(
    lacerta_rep_ens_calib,
    class_thresh = c("sens", 0.9)
  ))
  preds <- predict(
    lacerta_rep_ens_calib,
    new_data = new_data_ex,
    type = "class",
    fun = "mean",
    class_thresh = c("sens", 0.9)
  )
  expect_equal(nrow(unique(preds)), 2)

})

test_that("predict errors for a repeat missing its calibration", {
  new_data_ex <- workflowsets::extract_mold(
    lacerta_rep_ens$workflow[[1]]
  )$predictors

  lacerta_rep_ens_calib <- calib_class_thresh(
    lacerta_rep_ens,
    class_thresh = c("sens", 0.9)
  )
  # manually remove one repeat's calibration; this should not happen, but if
  # it does, we should not silently drop the repeat
  attr(lacerta_rep_ens_calib, "class_thresholds_list")[["rep_01"]] <- NULL

  expect_error(
    predict(
      lacerta_rep_ens_calib,
      new_data = new_data_ex,
      type = "class",
      fun = "mean",
      class_thresh = c("sens", 0.9)
    ),
    "needs to be first calibrated"
  )
})

test_that("predict errors if not calibrated for this class_thresh", {
  new_data_ex <- workflowsets::extract_mold(
    lacerta_rep_ens$workflow[[1]]
  )$predictors

  # uncalibrated ensemble
  expect_error(
    predict(
      lacerta_rep_ens,
      new_data = new_data_ex,
      type = "class",
      fun = "mean",
      class_thresh = "tss_max"
    ),
    "calibrated with this combination of class and metric thresholds"
  )

  # calibrated for a different class_thresh
  lacerta_rep_ens_calib <- calib_class_thresh(
    lacerta_rep_ens,
    class_thresh = "tss_max"
  )
  expect_error(
    predict(
      lacerta_rep_ens_calib,
      new_data = new_data_ex,
      type = "class",
      fun = "mean",
      class_thresh = c("sens", 0.9)
    ),
    "this ensemble needs to be first calibrated"
  )

  # calibrated without metric_thresh, predicting with it
  expect_error(
    predict(
      lacerta_rep_ens_calib,
      new_data = new_data_ex,
      type = "class",
      fun = "mean",
      class_thresh = "tss_max",
      metric_thresh = c("boyce_cont", 0.5)
    ),
    "this ensemble needs to be first calibrated"
  )
})

test_that("numeric class_thresh needs no calibration", {
  new_data_ex <- workflowsets::extract_mold(
    lacerta_rep_ens$workflow[[1]]
  )$predictors
  rep_ids <- unique(lacerta_rep_ens$rep_id)

  # an uncalibrated ensemble can predict classes with a numeric threshold
  expect_no_warning(
    pred_num <- predict(
      lacerta_rep_ens,
      new_data = new_data_ex,
      type = "class",
      fun = "mean",
      class_thresh = 0.7
    )
  )

  # the prediction should match a majority vote built manually from the
  # individual repeats
  pred_by_rep <- lapply(rep_ids, function(i) {
    predict(
      get_repeat(lacerta_rep_ens, i),
      new_data = new_data_ex,
      type = "class",
      fun = "mean",
      class_thresh = 0.7
    )$mean
  })
  class_levels <- levels(pred_by_rep[[1]])
  absence_level <- setdiff(class_levels, "presence")
  prop_presence <- rowMeans(
    sapply(pred_by_rep, function(x) x == "presence")
  )
  manual_majority <- factor(
    ifelse(prop_presence > 0.5, "presence", absence_level),
    levels = class_levels
  )
  expect_equal(pred_num$mean.majority, manual_majority)

  # the default threshold (0.5) does not require calibration either, and the
  # message about the default is only given once
  expect_message(
    expect_no_warning(
      predict(
        lacerta_rep_ens,
        new_data = new_data_ex,
        type = "class",
        fun = "mean"
      )
    ),
    "a default of 0.5 will be used"
  )
  msgs <- testthat::capture_messages(
    predict(
      lacerta_rep_ens,
      new_data = new_data_ex,
      type = "class",
      fun = "mean"
    )
  )
  expect_length(msgs, 1)
})

test_that("predict errors for an invalid metric_thresh", {
  new_data_ex <- workflowsets::extract_mold(
    lacerta_rep_ens$workflow[[1]]
  )$predictors
  expect_error(
    predict(
      lacerta_rep_ens,
      new_data = new_data_ex,
      metric_thresh = c("not_a_metric", 0.5)
    ),
    "'metric_thresh' is not among the metrics"
  )
})

test_that("predict errors when all repeats excluded by metric_thresh", {
  new_data_ex <- workflowsets::extract_mold(
    lacerta_rep_ens$workflow[[1]]
  )$predictors

  expect_error(
    suppressWarnings(
      predict(
        lacerta_rep_ens,
        new_data = new_data_ex,
        fun = "mean",
        metric_thresh = c("boyce_cont", 0.99)
      )
    ),
    "All repeats were excluded by metric_thresh"
  )
})

test_that("class predictions use the first level as presence", {
  skip_if_not_installed("earth")
  # two_class_res uses levels Class1 and Class2, rather than "presence"
  test_ens <- simple_ensemble() %>%
    add_member(two_class_res[1:3, ], metric = "roc_auc")
  test_rep_ens <- repeat_ensemble() %>%
    add_repeat(list(test_ens, test_ens))
  new_data <- workflows::extract_mold(test_ens$workflow[[1]])$predictors
  pred_class <- predict(test_rep_ens,
    new_data = new_data,
    type = "class", class_thresh = 0.5
  )
  # the repeats are identical, so we should get the same as the simple
  # ensemble
  pred_simple <- predict(test_ens,
    new_data = new_data,
    type = "class", class_thresh = 0.5
  )
  expect_identical(levels(pred_class$mean.majority), c("Class1", "Class2"))
  expect_identical(pred_class$mean.majority, pred_simple$mean)
  pred_prop <- predict(test_rep_ens,
    new_data = new_data,
    type = "class", class_thresh = 0.5, class_fun = "prop"
  )
  expect_identical(
    pred_prop$mean.prop,
    as.numeric(pred_simple$mean == "Class1")
  )
})
