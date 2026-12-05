library(sf)
test_that("spatial_initial_split", {
  lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
    package = "tidysdm"
  ))
  set.seed(1005)
  lacerta_initial <- spatial_initial_split(lacerta_thin,
    prop_test = 1 / 5, spatial_block_cv
  )
  expect_true(inherits(lacerta_initial, "spatial_initial_split"))
  # expect the proportion of training to full dataset to be ~4/5 (within 5% of
  # it due to the grouping into spatial blocks)
  expect_true(
    (length(lacerta_initial$in_id) / nrow(lacerta_thin) - 4 / 5) < 0.05
  )

  # nolint start
  # lacerta_initial_autoplot <- autoplot(lacerta_initial)
  # vdiffr::expect_doppelganger("Autoplot of initial spatial split", lacerta_initial_autoplot)
  # nolint end

  # positional prop_test and strategy
  set.seed(1005)
  lacerta_initial_pos <- spatial_initial_split(
    lacerta_thin, 1 / 5, spatial_block_cv
  )
  expect_identical(lacerta_initial_pos$in_id, lacerta_initial$in_id)

  # the strategy can also be given by name, with its namespace, or stored in a
  # variable, and it gives the same split as the bare function (#113)
  set.seed(1005)
  initial_by_name <- spatial_initial_split(lacerta_thin,
    prop_test = 1 / 5, strategy = "spatial_block_cv"
  )
  expect_identical(initial_by_name$in_id, lacerta_initial$in_id)
  set.seed(1005)
  initial_by_ns <- spatial_initial_split(lacerta_thin,
    prop_test = 1 / 5, strategy = spatialsample::spatial_block_cv
  )
  expect_identical(initial_by_ns$in_id, lacerta_initial$in_id)
  my_strategy <- spatial_block_cv
  set.seed(1005)
  initial_by_var <- spatial_initial_split(lacerta_thin,
    prop_test = 1 / 5, strategy = my_strategy
  )
  expect_identical(initial_by_var$in_id, lacerta_initial$in_id)

  # check errors if we give an incorrect strategy
  expect_error(
    spatial_initial_split(lacerta_thin,
      prop_test = 1 / 5, spatial_block_cv2
    ),
    "spatial_block_cv2"
  )
  expect_error(
    spatial_initial_split(lacerta_thin,
      prop_test = 1 / 5, strategy = "spatial_block_cv2"
    ),
    "must be one of"
  )
  expect_error(
    spatial_initial_split(lacerta_thin,
      prop_test = 1 / 5, strategy = rsample::vfold_cv
    ),
    "must be a spatialsample strategy"
  )
  # check error for proportion out of bounds
  expect_error(
    spatial_initial_split(lacerta_thin,
      prop_test = 6 / 5, spatial_block_cv
    ),
    "`prop_test` must be a number between 0 and 1"
  )

  # create a smaller dataset, and set up a remove one crossvalidation
  lacerta_small <- lacerta_thin[1:20, ]
  set.seed(1005)
  lacerta_initial_loocv <- spatial_initial_split(lacerta_small,
    prop_test = NULL, spatial_block_cv
  )
  expect_true(inherits(lacerta_initial_loocv, "spatial_initial_split"))
  # expect that only one row is in the assessment set
  expect_equal(length(lacerta_initial_loocv$in_id), 19)
})

test_that("spatial_initial_split deprecates prop in favour of prop_test", {
  lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
    package = "tidysdm"
  ))
  set.seed(1005)
  ref_split <- spatial_initial_split(lacerta_thin,
    prop_test = 1 / 5, spatial_block_cv
  )
  # legacy call with named prop and positional strategy
  set.seed(1005)
  lifecycle::expect_deprecated(
    old_pos <- spatial_initial_split(lacerta_thin,
      prop = 1 / 5, spatial_block_cv
    )
  )
  expect_identical(old_pos$in_id, ref_split$in_id)
  # legacy call with named prop and named strategy
  set.seed(1005)
  lifecycle::expect_deprecated(
    old_named <- spatial_initial_split(lacerta_thin,
      prop = 1 / 5, strategy = spatial_block_cv
    )
  )
  expect_identical(old_named$in_id, ref_split$in_id)
  # legacy LOOCV call with prop = NULL and positional strategy
  lacerta_small <- lacerta_thin[1:20, ]
  set.seed(1005)
  lifecycle::expect_deprecated(
    old_loocv <- spatial_initial_split(lacerta_small,
      prop = NULL, spatial_block_cv
    )
  )
  expect_equal(length(old_loocv$in_id), 19)
  # error if both prop_test and prop are supplied
  expect_error(
    suppressWarnings(
      spatial_initial_split(lacerta_thin,
        prop_test = 1 / 5, spatial_block_cv, prop = 1 / 4
      )
    ),
    "specify only one of `prop_test` or `prop`"
  )
})
