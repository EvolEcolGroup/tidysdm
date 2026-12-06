skip_if_not_installed("ranger")
climate_future <- terra::readRDS(
  system.file("extdata/lacerta_climate_future_10m.rds",
    package = "tidysdm"
  )
)
test_that("predict_raster works correctly in chunks", {
  prediction_future <- predict_raster(lacerta_ensemble, climate_future)
  prediction_future_chunk <- predict_raster(lacerta_ensemble, climate_future,
    n = 10^5
  )
  # check that the values are all correct
  expect_true(
    all.equal(as.matrix(prediction_future),
      as.matrix(prediction_future_chunk),
      na.rm = TRUE,
      tolerance = 1e-5
    )
  )
  # check that the names are the same
  expect_equal(names(prediction_future), names(prediction_future_chunk))
  # check that varnames are the same
  expect_equal(
    terra::varnames(prediction_future),
    terra::varnames(prediction_future_chunk)
  )
  # check that time is the same
  expect_equal(
    terra::time(prediction_future),
    terra::time(prediction_future_chunk)
  )
  # check that timeinfo is the same
  expect_equal(
    terra::timeInfo(prediction_future),
    terra::timeInfo(prediction_future_chunk)
  )

  ################################
  # now check when using members
  prediction_future_m <- predict_raster(lacerta_ensemble,
    climate_future,
    members = TRUE
  )
  prediction_future_m_chunk <- predict_raster(lacerta_ensemble, climate_future,
    members = TRUE,
    n = 10^5
  )
  # check that the values are all correct
  expect_true(all.equal(as.matrix(prediction_future_m),
    as.matrix(prediction_future_m_chunk),
    na.rm = TRUE,
    tolerance = 1e-5
  ))
  # check that the names are the same
  expect_equal(names(prediction_future_m), names(prediction_future_m_chunk))
  # check that varnames are the same
  expect_equal(
    terra::varnames(prediction_future_m),
    terra::varnames(prediction_future_m_chunk)
  )
  # check that time is the same
  expect_equal(
    terra::time(prediction_future_m),
    terra::time(prediction_future_m_chunk)
  )
  # check that timeinfo is the same
  expect_equal(
    terra::timeInfo(prediction_future_m),
    terra::timeInfo(prediction_future_m_chunk)
  )

  ######################################
  # binary predictions

  # calibrate the ensemble
  lacerta_ensemble_cal <- calib_class_thresh(lacerta_ensemble,
    class_thresh = "tss_max",
    metric_thresh = c("boyce_cont", 0.5)
  )

  # test binary models
  prediction_future_b <- predict_raster(lacerta_ensemble_cal,
    climate_future,
    type = "class",
    class_thresh = c("tss_max"),
    metric_thresh = c("boyce_cont", 0.5)
  )
  prediction_future_b_chunk <- predict_raster(lacerta_ensemble_cal,
    climate_future,
    type = "class",
    class_thresh = c("tss_max"),
    metric_thresh = c("boyce_cont", 0.5),
    n = 10^5
  )
  # check that the values are all correct
  expect_true(
    all.equal(as.matrix(prediction_future_b),
      as.matrix(prediction_future_b_chunk),
      na.rm = TRUE,
      tolerance = 1e-5
    )
  )
  # check that the names are the same
  expect_equal(names(prediction_future_b), names(prediction_future_b_chunk))
  # check that varnames are the same
  expect_equal(
    terra::varnames(prediction_future_b),
    terra::varnames(prediction_future_b_chunk)
  )
  # check that time is the same
  expect_equal(
    terra::time(prediction_future_b),
    terra::time(prediction_future_b_chunk)
  )
  # check that timeinfo is the same
  expect_equal(
    terra::timeInfo(prediction_future_b),
    terra::timeInfo(prediction_future_b_chunk)
  )
})

test_that("predict_raster works for repeat_ensemble in chunks", {
  pred_rep <- predict_raster(lacerta_rep_ens, climate_future,
    fun = c("mean", "median")
  )
  pred_rep_chunk <- predict_raster(lacerta_rep_ens, climate_future,
    fun = c("mean", "median"),
    n = 10^5
  )
  expect_identical(names(pred_rep), c("mean", "median"))
  expect_equal(as.matrix(pred_rep), as.matrix(pred_rep_chunk), tolerance = 1e-6)

  # repeat_ensemble binary prediction
  rep_cal <- calib_class_thresh(lacerta_rep_ens, class_thresh = "tss_max")
  pred_rep_b <- predict_raster(rep_cal, climate_future,
    type = "class", class_thresh = "tss_max"
  )
  expect_identical(names(pred_rep_b), "binary_mean.majority")
  expect_true(terra::is.factor(pred_rep_b))
})

test_that("predict_raster writes several categorical layers", {
  clim_small <- terra::crop(climate_future, terra::ext(-10, -7, 40, 43))
  clim_df <- as.data.frame(clim_small, na.rm = TRUE)
  # one class layer per aggregating function, as predict() gives
  ens_cal <- calib_class_thresh(lacerta_ensemble, class_thresh = "tss_max")
  pred_r <- predict_raster(ens_cal, clim_small,
    type = "class", class_thresh = "tss_max", fun = c("mean", "median")
  )
  pred_df <- predict(ens_cal, clim_df,
    type = "class", class_thresh = "tss_max", fun = c("mean", "median")
  )
  expect_identical(names(pred_r), c("binary_mean", "binary_median"))
  expect_true(all(terra::is.factor(pred_r)))
  expect_identical(
    lapply(as.data.frame(pred_r, na.rm = TRUE), as.character),
    lapply(pred_df, as.character),
    ignore_attr = TRUE
  )
})

test_that("predict_raster handles categorical rasters and character output", {
  # a raster with a categorical layer, and NA cells
  r <- terra::rast(nrows = 6, ncols = 6, nlyrs = 2, names = c("zone", "num"))
  terra::values(r) <- cbind(rep(c(1, 2, 3), 12), seq_len(36))
  r[["num"]][c(1, 8)] <- NA
  levels(r[["zone"]]) <- data.frame(id = 1:3, zone = c("north", "mid", "south"))
  # a model predicting characters, factors whose levels follow the order of
  # the data (so they differ between chunks), and numbers
  registerS3method("predict", "zone_model", function(object, new_data, ...) {
    zone <- as.character(new_data$zone)
    data.frame(
      zone_chr = zone,
      zone_fct = factor(zone, levels = rev(unique(zone))),
      num2 = new_data$num * 2
    )
  })
  model <- structure(list(), class = "zone_model")
  set.seed(123)
  pred <- predict_raster(model, r, n = 10^5)
  expected <- as.data.frame(r, na.rm = TRUE)
  pred_df <- as.data.frame(pred, na.rm = TRUE)
  expect_identical(nrow(pred_df), 34L)
  expect_identical(as.character(pred_df[[1]]), as.character(expected$zone))
  expect_identical(as.character(pred_df[[2]]), as.character(expected$zone))
  expect_equal(pred_df[[3]], expected$num * 2)
})

test_that("predict_raster saves names, categories and time in filename", {
  clim_small <- terra::crop(climate_future, terra::ext(-10, -7, 40, 43))
  ens_cal <- calib_class_thresh(lacerta_ensemble, class_thresh = "tss_max")
  # probabilities, and classes in two categorical layers
  for (args in list(
    list(),
    list(type = "class", class_thresh = "tss_max", fun = c("mean", "median"))
  )) {
    pred_file <- tempfile(fileext = ".tif")
    pred_r <- do.call(predict_raster, c(
      list(ens_cal, clim_small, filename = pred_file),
      args
    ))
    # the file reads back as the returned raster
    pred_read <- terra::rast(pred_file)
    expect_identical(names(pred_read), names(pred_r))
    expect_identical(terra::is.factor(pred_read), terra::is.factor(pred_r))
    expect_identical(
      lapply(as.data.frame(pred_read, na.rm = TRUE), as.character),
      lapply(as.data.frame(pred_r, na.rm = TRUE), as.character)
    )
    expect_identical(terra::time(pred_read), terra::time(pred_r))
    unlink(pred_file)
  }
  # a class missing from the cells sampled at the start reaches the returned
  # raster, but not the file, with a warning
  r <- terra::rast(nrows = 6, ncols = 6, names = "num")
  terra::values(r) <- seq_len(36)
  registerS3method("predict", "rare_model", function(object, new_data, ...) {
    data.frame(cls = ifelse(new_data$num == 36, "rare", "common"))
  })
  model <- structure(list(), class = "rare_model")
  pred_file <- tempfile(fileext = ".tif")
  set.seed(2)
  expect_warning(
    pred <- predict_raster(model, r, filename = pred_file),
    "lack the classes"
  )
  expect_identical(names(pred), "binary_cls")
  expect_identical(terra::levels(pred)[[1]]$class, c("common", "rare"))
  unlink(pred_file)
  # the same if the sampled cells have no class at all (only NA, as
  # characters): just the warning above, none from terra about empty
  # categories
  registerS3method("predict", "rare_model", function(object, new_data, ...) {
    data.frame(cls = ifelse(new_data$num == 36, "rare", NA_character_))
  })
  set.seed(2)
  warns <- testthat::capture_warnings(
    pred <- predict_raster(model, r, filename = pred_file)
  )
  expect_length(warns, 1L)
  expect_match(warns, "lack the classes")
  expect_identical(terra::levels(pred)[[1]]$class, "rare")
  unlink(pred_file)
})

test_that("predict_raster gives the same as predict() for repeats and stars", {
  # a small window, with sea (NA) cells
  clim_small <- terra::crop(climate_future, terra::ext(-10, -7, 40, 43))
  clim_df <- as.data.frame(clim_small, na.rm = TRUE)
  # predictions of each repeat, and of each member of each repeat
  for (args in list(list(by_repeat = TRUE), list(fun = "none"))) {
    pred_r <- do.call(predict_raster, c(
      list(lacerta_rep_ens, clim_small),
      args
    ))
    pred_df <- do.call(predict, c(list(lacerta_rep_ens, clim_df), args))
    expect_identical(names(pred_r), names(pred_df))
    expect_equal(
      as.data.frame(pred_r, na.rm = TRUE),
      as.data.frame(pred_df),
      ignore_attr = TRUE, tolerance = 1e-8
    )
  }
  # proportion of repeats predicting presence (a numeric layer)
  rep_cal <- calib_class_thresh(lacerta_rep_ens, class_thresh = "tss_max")
  pred_prop <- predict_raster(rep_cal, clim_small,
    type = "class", class_thresh = "tss_max", class_fun = "prop"
  )
  expect_identical(names(pred_prop), "mean.prop")
  expect_false(terra::is.factor(pred_prop))
  # stars in, stars out, with the same values
  clim_stars <- stars::st_as_stars(clim_small, as_attributes = TRUE)
  for (ens in list(lacerta_ensemble, lacerta_rep_ens)) {
    pred_terra <- predict_raster(ens, clim_small)
    pred_stars <- predict_raster(ens, clim_stars)
    expect_true(inherits(pred_stars, "stars"))
    expect_equal(
      terra::values(as(pred_stars, "SpatRaster")),
      terra::values(pred_terra),
      ignore_attr = TRUE
    )
  }
})

test_that("predict_raster works with a workflow, and fails without data", {
  clim_small <- terra::crop(climate_future, terra::ext(-10, -7, 40, 43))
  clim_df <- as.data.frame(clim_small, na.rm = TRUE)
  wf <- lacerta_ensemble$workflow[[1]]
  # class predictions become a categorical layer
  pred_class <- predict_raster(wf, clim_small)
  expect_true(terra::is.factor(pred_class))
  expect_identical(
    as.character(as.data.frame(pred_class, na.rm = TRUE)[[1]]),
    as.character(predict(wf, clim_df)$.pred_class)
  )
  # probabilities, passed through ... to predict()
  pred_prob <- predict_raster(wf, clim_small, type = "prob")
  expect_identical(names(pred_prob), c(".pred_presence", ".pred_background"))
  # a raster without any value (terra also warns that it sampled no cells)
  clim_na <- clim_small
  terra::values(clim_na) <- NA
  suppressWarnings(expect_error(
    predict_raster(wf, clim_na),
    "could not find any non-NA value"
  ))
  expect_error(
    predict_raster(lacerta_ensemble, clim_na),
    "could not find any non-NA value"
  )
})
