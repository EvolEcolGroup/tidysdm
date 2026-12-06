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
