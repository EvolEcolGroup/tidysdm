skip_if_not_installed("earth")
data.table::setDTthreads(2)
test_that("simple_ensemble predictions", {
  ## now add some models (the first 3) using default metric
  test_ens <- simple_ensemble() %>% add_member(two_class_res[1:3, ],
    metric = "roc_auc"
  )
  # default mean prediction across the 3 models
  mean_pred <- predict(test_ens, new_data = two_class_dat)
  # now test the median
  median_pred <- predict(test_ens, new_data = two_class_dat, fun = "median")
  # mean and median should differ!
  expect_false(identical(mean_pred, median_pred))
  # but the mean requested with a string should be the same as the default
  mean_pred_string <- predict(test_ens, new_data = two_class_dat, fun = "mean")
  expect_true(identical(mean_pred, mean_pred_string))
  # now extract individual member predictions
  mean_pred_members <- predict(test_ens,
    new_data = two_class_dat,
    members = TRUE
  )
  # this should have 4 times the columns of a mean prediction (it has the mean
  # as well as the three models)
  expect_true(ncol(mean_pred_members) == (ncol(mean_pred) * 4))
  # now get predictions just for the individual members
  pred_members <- predict(test_ens, new_data = two_class_dat, fun = "none")
  # this should have 3 times the columns of a mean prediction (from the three
  # member models)
  expect_true(ncol(pred_members) == (ncol(mean_pred) * 3))
  # now create weighted predictions
  weighted_preds <- predict(test_ens,
    new_data = two_class_dat,
    fun = c("mean", "median", "weighted_mean", "weighted_median")
  )
  # check that we have 4 columns
  expect_true(ncol(weighted_preds) == (ncol(mean_pred) * 4))
  # predict with threshold (should only contain 2 models)
  pred_thresh <- predict(test_ens,
    new_data = two_class_dat,
    fun = "none", metric_thresh = c("roc_auc", 0.88)
  )
  expect_true(ncol(pred_thresh) == (ncol(mean_pred) * 2))
  pred_thresh_m <- predict(test_ens,
    new_data = two_class_dat,
    fun = "mean", metric_thresh = c("roc_auc", 0.88)
  )
  # check that the mean is indeed from the two models
  expect_true(all(apply(pred_thresh, 1, mean) == pred_thresh_m))
  # and it is not the same as the mean from all models
  expect_false(identical(mean_pred, pred_thresh))

  # now filter so that we only have one model
  pred_thresh_1 <- predict(test_ens,
    new_data = two_class_dat,
    fun = "none", metric_thresh = c("accuracy", 0.815)
  )
  expect_true(ncol(pred_thresh_1) == (ncol(mean_pred)))
  pred_thresh_1m <- predict(test_ens,
    new_data = two_class_dat,
    fun = "mean", metric_thresh = c("accuracy", 0.815)
  )
  expect_true(ncol(pred_thresh_1m) == (ncol(mean_pred)))
  # and throw and error if we end up without any model!
  expect_error(
    predict(test_ens,
      new_data = two_class_dat, fun = "mean",
      metric_thresh = c("accuracy", 0.83)
    ),
    "the current metric_threshold excludes all models"
  )

  # class predictions
  ## now add some models (the first 3) using default metric
  test_ens <- simple_ensemble() %>% add_member(two_class_res[1:3, ],
    metric = "roc_auc"
  )
  # expect error if we haven't calibrated the model
  expect_error(predict(test_ens,
    new_data = two_class_dat, type = "class", class_thresh = c("tss_max"),
    fun = c("mean", "median"),
    "this model needs to be first calibrated"
  ))
  # fix this by first calibrating the model
  test_ens <- calib_class_thresh(test_ens, class_thresh = "tss_max")
  pred_class <- predict(test_ens,
    new_data = two_class_dat, type = "class", class_thresh = c("tss_max"),
    fun = c("mean", "median")
  )
  expect_true(inherits(pred_class[, 1], "factor"))
  pred_class <- predict(test_ens,
    new_data = two_class_dat, type = "class", class_thresh = 0.4,
    fun = c("mean", "median")
  )

  # expect error if we give invalid function
  expect_error(
    predict(test_ens,
      new_data = two_class_dat, type = "class", fun = "blah",
      class_thresh = 0.4,
    ),
    "fun should be either "
  )
  # expect error if we give invalid function
  expect_error(
    predict(test_ens,
      new_data = two_class_dat, type = "class", fun = c(1, 2, 3),
      class_thresh = 0.4,
    ),
    "fun should be either "
  )
})

test_that("metric_thresh drops models with a missing metric", {
  test_ens <- simple_ensemble() %>% add_member(two_class_res[1:3, ],
    metric = "roc_auc"
  )
  # set the roc_auc of the first model to NaN (as tune gives when a metric is
  # NA in all folds, e.g. boyce_cont with too few windows)
  test_ens$metrics[[1]]$mean[test_ens$metrics[[1]]$.metric == "roc_auc"] <-
    NaN
  # the first model fails the threshold, the other two pass it
  pred_thresh <- predict(test_ens,
    new_data = two_class_dat,
    fun = "none", metric_thresh = c("roc_auc", 0.5)
  )
  expect_identical(ncol(pred_thresh), 2L)
  # weighted mean uses the weights of the two models that pass
  expect_no_error(
    pred_w <- predict(test_ens,
      new_data = two_class_dat,
      fun = "weighted_mean", metric_thresh = c("roc_auc", 0.5)
    )
  )
  expect_false(anyNA(pred_w))
  # repeat_ensembles check whether any model passes the threshold
  expect_true(passes_metric_thresh(test_ens, c("roc_auc", 0.5)))
  # with all models missing, none passes it
  for (i in seq_along(test_ens$metrics)) {
    test_ens$metrics[[i]]$mean[test_ens$metrics[[i]]$.metric == "roc_auc"] <-
      NaN
  }
  expect_false(passes_metric_thresh(test_ens, c("roc_auc", 0.5)))
  expect_error(
    predict(test_ens,
      new_data = two_class_dat,
      fun = "mean", metric_thresh = c("roc_auc", 0.5)
    ),
    "the current metric_threshold excludes all models"
  )
})

test_that("models failing metric_thresh are not used to predict", {
  test_ens <- simple_ensemble() %>% add_member(two_class_res[1:3, ],
    metric = "roc_auc"
  )
  # the third model fails the threshold, and it cannot predict (here, its
  # workflow is broken; in practice, it might need a predictor that is missing
  # from new_data)
  test_ens$metrics[[3]]$mean[test_ens$metrics[[3]]$.metric == "roc_auc"] <-
    NaN
  test_ens$workflow[[3]] <- "not a workflow"
  # without a threshold, prediction fails
  expect_error(predict(test_ens, new_data = two_class_dat, fun = "none"))
  # with a threshold, the third model is not used to predict
  pred_thresh <- predict(test_ens,
    new_data = two_class_dat,
    fun = "none", metric_thresh = c("roc_auc", 0.5)
  )
  expect_identical(ncol(pred_thresh), 2L)
})


test_that("simple_ensemble prediction errors", {
  ## now add some models (the first 3) using default metric
  test_ens <- simple_ensemble() %>% add_member(two_class_res[1:3, ],
    metric = "roc_auc"
  )
  # default mean prediction across the 3 models
  expect_error(
    predict(test_ens, new_data = two_class_dat, type = "blah"),
    "'type' can only take"
  )
  expect_error(
    predict(test_ens, new_data = two_class_dat, type = "class", fun = "none"),
    "classes can be generated only if"
  )
  # expect no error if new_data is null
  expect_no_error(predict(test_ens, new_data = NULL))
  # error if a requested fun is missing from the calibration table
  test_ens_part <- calib_class_thresh(test_ens, class_thresh = "tss_max")
  attr(test_ens_part, "class_thresholds") <- attr(
    test_ens_part,
    "class_thresholds"
  ) %>%
    dplyr::filter(.data$fun != "median")
  expect_error(
    predict(test_ens_part,
      new_data = two_class_dat,
      type = "class",
      fun = c("mean", "median"),
      class_thresh = "tss_max"
    ),
    "not calibrated for the requested function\\(s\\): median"
  )
})

test_that("weighted_median_vec computes the weighted median", {
  # equal weights give the same result as the median
  expect_identical(weighted_median_vec(c(3, 1, 2), rep(1, 3)), 2)
  expect_identical(weighted_median_vec(c(4, 1, 3, 2), rep(0.7, 4)), 2.5)
  expect_identical(weighted_median_vec(c(0.2, 0.6), c(0.8, 0.8)), 0.4)
  # a heavy weight pulls the median towards its value
  expect_identical(weighted_median_vec(c(1, 2, 3), c(1, 1, 5)), 3)
  expect_identical(weighted_median_vec(c(1, 2, 3), c(5, 1, 1)), 1)
  # ties in the cumulative weights give a single value
  expect_identical(weighted_median_vec(c(1, 2, 3), c(1, 2, 1)), 2)
  expect_length(weighted_median_vec(c(1, 2, 3, 4), c(1, 1, 1, 1)), 1)
})

test_that("aggregate_pred_mat agrees with the definitions, row by row", {
  set.seed(123)
  weight_sets <- list(
    positive = c(0.9, 0.6, 0.7, 0.8, 0.75),
    one_nonzero = c(0, 0.6, 0, 0, 0),
    negative = c(0.9, -0.2, 0.7, 0.1, 0.4),
    missing = c(0.9, NA, 0.7, 0.8, 0.75)
  )
  # 3 members (direct median) and 5 members (sorted in blocks)
  for (m in c(3L, 5L)) {
    pred_mat <- matrix(stats::runif(20 * m), ncol = m)
    # unweighted functions, with missing predictions
    pred_na <- pred_mat
    pred_na[c(2, 7), 1] <- NA
    agg <- aggregate_pred_mat(pred_na, "median")
    expect_equal(agg$median, apply(pred_na, 1, stats::median))
    agg <- aggregate_pred_mat(pred_na, c("mean", "median", "weighted_median"),
      weights = rep(1, m)
    )
    expect_equal(agg$mean, apply(pred_na, 1, mean))
    expect_equal(agg$median, apply(pred_na, 1, stats::median))
    # weighted functions: missing weights give missing values
    for (w in weight_sets) {
      w <- w[seq_len(m)]
      agg <- aggregate_pred_mat(pred_mat, c("weighted_mean", "weighted_median"),
        weights = w
      )
      if (anyNA(w)) {
        expect_true(all(is.na(agg$weighted_mean)))
        expect_true(all(is.na(agg$weighted_median)))
      } else {
        expect_equal(
          agg$weighted_mean,
          apply(pred_mat, 1, stats::weighted.mean, w = w)
        )
        expect_equal(
          agg$weighted_median,
          apply(pred_mat, 1, weighted_median_vec, w = w)
        )
      }
    }
  }
})

test_that("predict for simple_ensemble checks its arguments", {
  test_ens <- simple_ensemble() %>%
    add_member(two_class_res[1:3, ], metric = "roc_auc")
  # classes are only given for aggregated predictions
  expect_message(
    predict(test_ens, two_class_dat, type = "class", members = TRUE),
    "classes are only provided for aggregated"
  )
  expect_message(
    predict(test_ens, two_class_dat, type = "class"),
    "a default of 0.5 will be used"
  )
  # calibrated for tss_max, but not with this metric threshold
  test_ens_cal <- calib_class_thresh(test_ens, class_thresh = "tss_max")
  expect_error(
    predict(test_ens_cal, two_class_dat,
      type = "class", class_thresh = "tss_max",
      metric_thresh = c("roc_auc", 0.5)
    ),
    "needs to be first calibrated"
  )
  expect_error(
    predict(test_ens, two_class_dat, metric_thresh = c("blah", 0.5)),
    "'metric_thresh' is not among the metrics"
  )
  # without new_data, members must share their training data
  test_ens$workflow[[2]] <- parsnip::fit(
    test_ens$workflow[[2]],
    data = two_class_dat[1:200, ]
  )
  expect_error(
    predict(test_ens, new_data = NULL),
    "do not share identical training outcomes"
  )
})

test_that("predict with weighted_median returns one value per location", {
  test_ens <- simple_ensemble() %>%
    add_member(two_class_res[1:3, ], metric = "roc_auc")
  # set the metrics so that cumulative weights are tied
  test_ens$metrics <- mapply(function(x, w) {
    x$mean[x$.metric == "roc_auc"] <- w
    x
  }, test_ens$metrics, c(0.25, 0.5, 0.25), SIMPLIFY = FALSE)
  pred <- predict(test_ens, fun = c("median", "weighted_median"))
  expect_identical(names(pred), c("median", "weighted_median"))
  expect_true(all(is.finite(pred$weighted_median)))
  # with equal weights, the weighted median is the median
  test_ens$metrics <- lapply(test_ens$metrics, function(x) {
    x$mean[x$.metric == "roc_auc"] <- 0.8
    x
  })
  pred <- predict(test_ens[1:2, ], fun = c("median", "weighted_median"))
  expect_equal(pred$weighted_median, pred$median)
})

test_that("weighted_mean uses metric_thresh metric for weights when provided", {
  test_ens <- simple_ensemble() %>%
    add_member(two_class_res[1:3, ], metric = "roc_auc")
  pred_mem <- predict(test_ens, new_data = two_class_dat, fun = "none")
  acc_weights <- dplyr::bind_rows(test_ens$metrics) %>%
    dplyr::filter(.data$.metric == "accuracy") %>%
    dplyr::pull("mean")
  pred_wt <- predict(test_ens,
    new_data = two_class_dat,
    fun = "weighted_mean",
    metric_thresh = c("accuracy", 0.5)
  )
  expected <- apply(pred_mem, 1, stats::weighted.mean, w = acc_weights)
  expect_equal(pred_wt$weighted_mean, expected)
})

test_that("ensemble members predict as predict.workflow() does", {
  # data with a factor predictor
  dat <- two_class_dat
  dat$zone <- factor(ifelse(dat$A > 1.5, "high", "low"),
    levels = c("low", "high")
  )
  # a workflow with a recipe, and one with a formula
  wf_rec <- workflows::workflow(
    recipes::recipe(Class ~ ., data = dat),
    parsnip::logistic_reg()
  ) %>% parsnip::fit(dat)
  wf_form <- workflows::workflow(Class ~ A + zone, parsnip::logistic_reg()) %>%
    parsnip::fit(dat)
  wfs <- list(wf_rec, wf_form, wf_rec)
  # new data with the factor given as character
  nd <- dat[1:50, ]
  nd$zone <- as.character(nd$zone)
  expect_no_warning(pred <- predict_workflows_prob_mat(wfs, nd)$mat)
  pred_wf <- sapply(wfs, function(wf) {
    predict(wf, new_data = nd, type = "prob")[[1]]
  })
  expect_identical(pred, pred_wf)
})

test_that("ensembles with a maxent member predict NA for incomplete rows", {
  skip_if_not_installed("ranger")
  skip_if_not_installed("xgboost")
  # lacerta_ensemble has a glm, a random forest, a boosted tree and a maxent
  new_data <- as.data.frame(
    workflows::extract_mold(lacerta_ensemble$workflow[[1]])$predictors
  )[1:20, ]
  new_data$bio05[c(3, 7)] <- NA
  pred <- predict(lacerta_ensemble, new_data = new_data)
  # one prediction per row, NA where a predictor is missing
  expect_identical(nrow(pred), 20L)
  expect_identical(which(is.na(pred$mean)), c(3L, 7L))
  # the maxent member of the example ensemble gives NA classes too (members
  # fitted before tidysdm 1.0.4.9010 stored a class post-processing that
  # turned them into "background")
  maxent_wflow <- lacerta_ensemble$workflow[[
    which(lacerta_ensemble$wflow_id == "default_maxent")
  ]]
  pred_class <- predict(maxent_wflow, new_data = new_data, type = "class")
  expect_identical(which(is.na(pred_class$.pred_class)), c(3L, 7L))
})
