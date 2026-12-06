skip_if_not_installed("ranger")
test_that("niche_overlap quantifies difference between rasters", {
  climate_present <- terra::readRDS(
    system.file("extdata/lacerta_climate_present_10m.rds",
      package = "tidysdm"
    )
  )

  climate_future <- terra::readRDS(
    system.file("extdata/lacerta_climate_future_10m.rds",
      package = "tidysdm"
    )
  )
  lacerta_present <- predict_raster(lacerta_ensemble, climate_present)
  lacerta_future <- predict_raster(lacerta_ensemble, climate_future)
  overlap_list <- niche_overlap(lacerta_present, lacerta_future)
  expect_true(all(unlist(overlap_list) > 0.75))

  expect_error(
    niche_overlap(climate_present, lacerta_future),
    "x and y are expected to each contain one layer"
  )
})

test_that("niche_overlap is the same in memory, on disk and for stars", {
  x <- terra::rast(nrows = 4, ncols = 5, xmin = 0, xmax = 5, ymin = 0, ymax = 4)
  y <- x
  terra::values(x) <- c(NA, seq_len(19))
  terra::values(y) <- c(NA, rev(seq_len(19))^2)
  # reference values from the definitions (Warren et al. 2008, with H
  # scaled by sqrt(2))
  px <- seq_len(19) / sum(seq_len(19))
  py <- rev(seq_len(19))^2 / sum(rev(seq_len(19))^2)
  expected <- list(
    D = 1 - 0.5 * sum(abs(px - py)),
    I = 1 - sqrt(sum((sqrt(px) - sqrt(py))^2)) / sqrt(2)
  )
  expect_equal(niche_overlap(x, y), expected)
  # a single metric, or none
  expect_equal(niche_overlap(x, y, method = "Schoener"), expected["D"])
  expect_equal(niche_overlap(x, y, method = "Hellinger"), expected["I"])
  expect_identical(niche_overlap(x, y, method = character(0)), list())
  # rasters on disk are read in blocks
  x_file <- tempfile(fileext = ".tif")
  y_file <- tempfile(fileext = ".tif")
  terra::writeRaster(x, x_file)
  terra::writeRaster(y, y_file)
  x_disk <- terra::rast(x_file)
  y_disk <- terra::rast(y_file)
  expect_false(terra::inMemory(x_disk))
  expect_equal(niche_overlap(x_disk, y_disk), expected)
  expect_equal(
    niche_overlap(x_disk, y_disk, method = "Hellinger"),
    expected["I"]
  )
  # stars objects are converted
  expect_equal(
    niche_overlap(stars::st_as_stars(x), stars::st_as_stars(y)),
    expected
  )
  unlink(c(x_file, y_file))
})
