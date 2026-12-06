test_that("maxnet_fit is equivalent to maxnet", {
  data("bradypus", package = "maxnet")
  brad_p <- bradypus$presence
  brad_data <- bradypus[, -1]
  mod <- maxnet::maxnet(
    brad_p, brad_data,
    maxnet::maxnet.formula(brad_p,
      brad_data,
      classes = "lq"
    )
  )
  bradypus_tb <- tibble::as_tibble(bradypus) %>%
    dplyr::mutate(presence = relevel(
      factor(
        dplyr::recode_values(presence, 1 ~ "presence", 0 ~ "absence")
      ),
      ref = "presence"
    ))

  mod2 <- maxnet_fit(presence ~ ., data = bradypus_tb, classes = "lq")
  expect_true(identical(mod, mod2))
})

test_that("maxnet_fit works with a plain data.frame", {
  data("bradypus", package = "maxnet")
  bradypus_df <- bradypus %>%
    dplyr::mutate(presence = relevel(
      factor(
        dplyr::recode_values(presence, 1 ~ "presence", 0 ~ "absence")
      ),
      ref = "presence"
    ))
  expect_true(inherits(bradypus_df, "data.frame"))
  expect_false(inherits(bradypus_df, "tbl_df"))
  mod_df <- maxnet_fit(presence ~ ., data = bradypus_df, classes = "lq")
  mod_tb <- maxnet_fit(presence ~ .,
    data = tibble::as_tibble(bradypus_df),
    classes = "lq"
  )
  expect_identical(mod_df, mod_tb)
  # and when fitting the parsnip model
  maxent_fit <- maxent(feature_classes = "lq") %>%
    fit(presence ~ ., data = bradypus_df)
  expect_true(inherits(maxent_fit$fit, "maxnet"))
})

test_that("maxent captures quosures, sets tunable pkg, and predicts 1 class", {
  spec <- maxent(feature_classes = "lq", regularization_multiplier = 2)
  expect_true(rlang::is_quosure(spec$args$regularization_multiplier))
  tun <- tunable(spec)
  expect_identical(
    vapply(tun$call_info, `[[`, character(1), "pkg"),
    c("tidysdm", "tidysdm")
  )

  # Single-class prediction (all < 0.5) must not crash in post-processing
  data("bradypus", package = "maxnet")
  brad_df <- bradypus %>%
    dplyr::mutate(presence = relevel(
      factor(
        dplyr::recode_values(presence, 1 ~ "presence", 0 ~ "absence")
      ),
      ref = "presence"
    ))
  fitted <- maxent(feature_classes = "lq") %>%
    fit(presence ~ ., data = brad_df)
  probs <- predict(fitted, new_data = brad_df[, -1], type = "prob")
  abs_rows <- which(probs$.pred_presence < 0.5)[1:5]
  cls <- predict(fitted, new_data = brad_df[abs_rows, -1], type = "class")
  expect_identical(levels(cls$.pred_class), c("presence", "absence"))
  expect_true(all(cls$.pred_class == "absence"))
})

test_that("maxent predicts NA for rows with missing predictors", {
  data("bradypus", package = "maxnet")
  brad_df <- bradypus %>%
    dplyr::mutate(presence = relevel(
      factor(
        dplyr::recode_values(presence, 1 ~ "presence", 0 ~ "absence")
      ),
      ref = "presence"
    ))
  fitted <- maxent(feature_classes = "lq") %>%
    fit(presence ~ ., data = brad_df)
  new_data <- brad_df[1:10, -1]
  # missing values in a numeric and in a factor predictor
  new_data_na <- new_data
  new_data_na$cld6190_ann[2] <- NA
  new_data_na$ecoreg[5] <- NA
  na_action <- getOption("na.action")
  probs <- predict(fitted, new_data = new_data_na, type = "prob")
  cls <- predict(fitted, new_data = new_data_na, type = "class")
  # one prediction per row, NA for the incomplete rows
  expect_identical(nrow(probs), 10L)
  expect_identical(which(is.na(probs$.pred_presence)), c(2L, 5L))
  expect_identical(which(is.na(cls$.pred_class)), c(2L, 5L))
  # the other rows are predicted as without missing values
  expect_equal(
    probs[-c(2, 5), ],
    predict(fitted, new_data = new_data, type = "prob")[-c(2, 5), ]
  )
  expect_identical(
    cls[-c(2, 5), ],
    predict(fitted, new_data = new_data, type = "class")[-c(2, 5), ]
  )
  # the na.action option is restored
  expect_identical(getOption("na.action"), na_action)
})
