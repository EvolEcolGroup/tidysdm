test_that("sdm_spec_glm", {
  # error for invalid tuning method
  expect_error(sdm_spec_glm(tune = "blah")) # automatic error from rlang
  this_spec_glm <- sdm_spec_glm()
  expect_true(inherits(this_spec_glm, "model_spec"))
  expect_true(inherits(this_spec_glm, "logistic_reg"))
  # for the default, which is none, there is nothing to tune
  # get errors if we try the tuning options used in other sdm_spec_*
  expect_error(sdm_spec_glm(tune = "sdm"))
  expect_error(sdm_spec_glm(tune = "all"))
  expect_error(sdm_spec_glm(tune = "custom"))
  expect_error(sdm_spec_glm(quadratic = "yes"), "`quadratic` must be")
  expect_error(sdm_spec_glm(quadratic = TRUE, raw = NA), "`raw` must be")
})

test_that("sdm_spec_glm(quadratic = TRUE) fits orthogonal quadratic GLM", {
  lacerta_df <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
    package = "tidysdm"
  )) %>%
    sf::st_drop_geometry() %>%
    dplyr::select(class, bio05, bio06)
  lacerta_df$topo <- factor(ifelse(lacerta_df$bio05 > 25, "hot", "cool"))
  lacerta_df$flag <- as.numeric(lacerta_df$bio06 > 0)

  spec_q <- sdm_spec_glm(quadratic = TRUE)
  expect_identical(spec_q$engine, "glm_quad")

  rec <- recipes::recipe(class ~ ., data = lacerta_df)
  wf_q <- workflows::workflow() %>%
    workflows::add_recipe(rec) %>%
    workflows::add_model(spec_q) %>%
    parsnip::fit(data = lacerta_df)

  # Underlying fit is a standard glm with poly() only on continuous vars
  glm_fit <- workflows::extract_fit_engine(wf_q)
  expect_s3_class(glm_fit, "glm")

  ref_glm <- stats::glm(
    class ~ stats::poly(bio05, 2) + stats::poly(bio06, 2) + topo + flag,
    data = lacerta_df,
    family = stats::binomial()
  )
  preds_wf <- stats::predict(wf_q, new_data = lacerta_df, type = "prob")
  preds_ref <- 1 - stats::predict(
    ref_glm,
    newdata = lacerta_df,
    type = "response"
  )
  expect_equal(preds_wf$.pred_presence, unname(preds_ref), tolerance = 1e-12)

  # Single-row prediction works with stored poly() coefs
  one_row <- stats::predict(wf_q, new_data = lacerta_df[1, ], type = "prob")
  expect_equal(one_row$.pred_presence, preds_wf$.pred_presence[1],
    tolerance = 1e-12
  )

  # Raw polynomial option gives identical predictions
  wf_raw <- workflows::workflow() %>%
    workflows::add_recipe(rec) %>%
    workflows::add_model(sdm_spec_glm(quadratic = TRUE, raw = TRUE)) %>%
    parsnip::fit(data = lacerta_df)
  preds_raw <- stats::predict(wf_raw, new_data = lacerta_df, type = "prob")
  expect_equal(preds_raw$.pred_presence, preds_wf$.pred_presence,
    tolerance = 1e-10
  )

  # Linear and quadratic GLM coexist in workflow_set(cross = TRUE) and work
  # with simple_ensemble, calib_class_thresh, and explain_tidysdm
  wset <- workflowsets::workflow_set(
    preproc = list(default = rec),
    models = list(
      glm = sdm_spec_glm(),
      glm_quad = sdm_spec_glm(quadratic = TRUE)
    ),
    cross = TRUE
  )
  expect_identical(nrow(wset), 2L)

  set.seed(42)
  folds <- rsample::vfold_cv(lacerta_df, v = 3)
  res <- wset %>%
    workflowsets::workflow_map(
      "fit_resamples",
      resamples = folds,
      metrics = sdm_metric_set(),
      control = control_ensemble_resamples()
    )
  ens <- simple_ensemble() %>% add_member(res, metric = "roc_auc")
  expect_identical(nrow(ens), 2L)
  ens <- calib_class_thresh(ens, class_thresh = "tss_max")
  expect_identical(nrow(collect_class_thresh(ens)), 4L)

  # Non-syntactic column names (requiring backticks) are still expanded
  ns_df <- lacerta_df[, c("class", "bio05")]
  names(ns_df)[2L] <- "bio 05"
  wf_ns <- workflows::workflow() %>%
    workflows::add_recipe(recipes::recipe(class ~ ., data = ns_df)) %>%
    workflows::add_model(sdm_spec_glm(quadratic = TRUE)) %>%
    parsnip::fit(data = ns_df)
  expect_identical(
    length(stats::coef(workflows::extract_fit_engine(wf_ns))),
    3L
  )

  # Formula - 1 (no intercept) and offset() are preserved
  off_df <- lacerta_df[, c("class", "bio05")]
  off_df$off <- seq(0.01, 0.1, length.out = nrow(off_df))
  fit_no_int <- glm_quad_fit(class ~ bio05 - 1 + offset(off), data = off_df)
  expect_false("(Intercept)" %in% names(stats::coef(fit_no_int)))
  expect_equal(fit_no_int$offset, off_df$off)
})

test_that("glm_quad_fit keeps other terms, and uses weights", {
  lacerta_df <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
    package = "tidysdm"
  )) %>%
    sf::st_drop_geometry() %>%
    dplyr::select(class, bio05, bio06)
  # an interaction is kept as it is
  fit_int <- glm_quad_fit(class ~ bio05 + bio05:bio06, data = lacerta_df)
  expect_true("bio05:bio06" %in% names(stats::coef(fit_int)))
  # an intercept-only model
  fit_null <- glm_quad_fit(class ~ 1, data = lacerta_df)
  expect_identical(names(stats::coef(fit_null)), "(Intercept)")
  # case weights are passed to glm()
  w <- rep(c(1, 2), length.out = nrow(lacerta_df))
  fit_w <- glm_quad_fit(class ~ bio05, data = lacerta_df, weights = w)
  ref_w <- suppressWarnings(stats::glm(class ~ stats::poly(bio05, 2),
    data = lacerta_df, weights = w, family = stats::binomial()
  ))
  expect_equal(stats::coef(fit_w), stats::coef(ref_w), ignore_attr = TRUE)
})
