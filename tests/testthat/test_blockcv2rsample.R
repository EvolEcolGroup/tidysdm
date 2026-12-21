# slow: skipped on CRAN to keep the check time under 10 minutes
skip_on_cran()

skip_if_not_installed("blockCV")

suppressPackageStartupMessages(library(blockCV))
test_that("blockcv2rsample conversion", {
  # we use examples from the blockcv library for spatial blocks
  points <- read.csv(system.file("extdata/", "species.csv",
    package = "blockCV"
  ))
  pa_data <- sf::st_as_sf(points, coords = c("x", "y"), crs = 7845)
  pa_data$occ <- as.factor(pa_data$occ)
  # load raster data
  path <- system.file("extdata/au/", package = "blockCV")
  files <- list.files(path, full.names = TRUE)
  covars <- terra::rast(files)

  pa_data <- pa_data %>%
    select(geometry, occ) %>%
    bind_cols(terra::extract(covars, pa_data, ID = FALSE))

  sb1 <- cv_spatial(
    x = pa_data,
    column = "occ", # the response column (binary or multi-class)
    k = 5, # number of folds
    size = 350000, # size of the blocks in metres
    selection = "random", # random blocks-to-fold
    iteration = 10,
    report = FALSE,
    progress = FALSE
  ) # find evenly dispersed folds
  sb1_rsample <- blockcv2rsample(sb1, pa_data)
  expect_true(inherits(sb1_rsample, "spatial_rset"))


  # spatial clustering
  set.seed(6)
  sc <- cv_cluster(
    x = pa_data,
    column = "occ", # optional; name of the column with response
    k = 5,
    report = FALSE
  )
  sc_rsample <- blockcv2rsample(sc, pa_data)
  expect_true(inherits(sc_rsample, "spatial_rset"))
  #'
  # environmental clustering
  set.seed(6)
  ec <- cv_cluster(
    r = covars, # if provided will be used for environmental clustering
    x = pa_data,
    column = "occ", # optional; name of the column with response
    k = 5,
    scale = TRUE,
    report = FALSE
  )
  ec_rsample <- blockcv2rsample(ec, pa_data)
  expect_true(inherits(ec_rsample, "spatial_rset"))

  # create an object for cv_nndm
  nndm <- cv_nndm(
    x = pa_data,
    column = "occ", # optional
    r = covars,
    size = 350000, # size in metres no matter the CRS
    num_sample = 10,
    sampling = "regular",
    min_train = 0.1,
    plot = FALSE,
    report = FALSE
  )
  nndm_rsample <- blockcv2rsample(nndm, pa_data)
  expect_true(inherits(nndm_rsample, "spatial_rset"))

  # and now for a cv_buffer object
  buffer_pa <- cv_buffer(
    x = pa_data,
    column = "occ",
    size = 350000, # size in metres no matter the CRS
    presence_bg = FALSE
  )
  buffer_pa_rsample <- blockcv2rsample(buffer_pa, pa_data)
  expect_true(inherits(buffer_pa_rsample, "spatial_rset"))

  # get error if x is not a blockcv object
  expect_error(
    blockcv2rsample(pa_data, pa_data),
    "this function does not support this object type"
  )
  expect_error(
    blockcv2rsample(pa_data, pa_data),
    paste0(
      "cv_spatial, cv_cluster, cv_nndm, cv_buffer, ",
      "cv_knndm or cv_group are supported"
    )
  )


  # give error for deprecated object
  pa_data_spd <- sf::as_Spatial(pa_data)
  expect_error(
    blockcv2rsample(sb1, pa_data_spd),
    "data is a `SpatialPointsDataFrame`; this object type is deprecated"
  )

  # check blockcv2rsample object works with workflow_map

  # create example recipe
  example_rec <- recipe(pa_data, formula = occ ~ .)

  # create test model workflow
  example_models <-
    # create the workflow_set
    workflow_set(
      preproc = list(default = example_rec),
      models = list(
        # rf specs with tuning
        rf = sdm_spec_rf(),
        # boosted tree model (gbm) specs with tuning
        gbm = sdm_spec_boost_tree(),
        # maxent specs with tuning
        maxent = sdm_spec_maxent()
      ),
      # make all combinations of preproc and models,
      cross = TRUE
    ) %>%
    # tweak controls to store information needed later to create the ensemble
    option_add(control = control_ensemble_grid())

  # workflow_map with the blockcv2rsample object - cv_spatial
  example_workflow_spatial <- example_models %>%
    workflow_map("tune_grid",
      resamples = sb1_rsample, grid = 1,
      metrics = sdm_metric_set(), verbose = TRUE
    )

  # class of results should include "tune_results"
  expect_true("tune_results" %in% class(example_workflow_spatial$result[[1]]))

  # workflow_map with the blockcv2rsample object - cv_cluster
  example_workflow_cluster <- example_models %>%
    workflow_map("tune_grid",
      resamples = sc_rsample, grid = 1,
      metrics = sdm_metric_set(), verbose = TRUE
    )

  # class of results should include "tune_results"
  expect_true("tune_results" %in% class(example_workflow_cluster$result[[1]]))
})

test_that("blockcv2rsample supports cv_knndm and cv_group", {
  skip_if_not_installed("blockCV", minimum_version = "4.0.0")

  points <- read.csv(system.file("extdata/", "species.csv",
    package = "blockCV"
  ))
  pa_data <- sf::st_as_sf(points, coords = c("x", "y"), crs = 7845)
  pa_data$occ <- as.factor(pa_data$occ)
  path <- system.file("extdata/au/", package = "blockCV")
  covars <- terra::rast(list.files(path, full.names = TRUE))

  # k-fold nearest neighbour distance matching
  set.seed(6)
  knndm <- cv_knndm(
    x = pa_data,
    column = "occ",
    r = covars,
    k = 5,
    num_sample = 100,
    plot = FALSE,
    report = FALSE
  )
  knndm_rsample <- blockcv2rsample(knndm, pa_data)
  expect_s3_class(
    knndm_rsample,
    c("blockcv2rsample", "cv_knndm", "spatial_rset", "rset")
  )
  expect_equal(nrow(knndm_rsample), length(knndm$folds_list))
  expect_equal(
    nrow(rsample::analysis(knndm_rsample$splits[[1]])),
    length(knndm$folds_list[[1]][[1]])
  )
  expect_equal(
    nrow(rsample::assessment(knndm_rsample$splits[[1]])),
    length(knndm$folds_list[[1]][[2]])
  )
  expect_no_warning(
    knndm_printed <- capture.output(print(knndm_rsample))
  )
  expect_true(any(grepl("Fold1", knndm_printed, fixed = TRUE)))
  expect_s3_class(autoplot(knndm_rsample), "ggplot")

  # grouped cross-validation
  pa_data$grp <- rep(1:5, length.out = nrow(pa_data))
  set.seed(6)
  grp <- cv_group(
    x = pa_data,
    group_col = "grp",
    column = "occ",
    k = 5,
    report = FALSE,
    progress = FALSE
  )
  grp_rsample <- blockcv2rsample(grp, pa_data)
  expect_s3_class(
    grp_rsample,
    c("blockcv2rsample", "cv_group", "spatial_rset", "rset")
  )
  expect_equal(nrow(grp_rsample), length(grp$folds_list))
  expect_equal(
    nrow(rsample::analysis(grp_rsample$splits[[1]])),
    length(grp$folds_list[[1]][[1]])
  )
  expect_equal(
    nrow(rsample::assessment(grp_rsample$splits[[1]])),
    length(grp$folds_list[[1]][[2]])
  )
  expect_no_warning(
    grp_printed <- capture.output(print(grp_rsample))
  )
  expect_true(any(grepl("Fold1", grp_printed, fixed = TRUE)))
  expect_s3_class(autoplot(grp_rsample), "ggplot")
})
