test_that("pairs works for stars objects", {
  r <- terra::rast(system.file("ex/elev.tif", package = "terra"))
  s <- c(r, 1 / r, sqrt(r))
  names(s) <- c("elevation", "inverse", "sqrt")
  s_stars <- stars::st_as_stars(s, as_attributes = TRUE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  # all cells, or a sample of them, with and without the extra panels
  expect_no_error(pairs(s_stars))
  expect_no_error(pairs(s_stars, maxcells = 1000, hist = FALSE, cor = FALSE))
  expect_error(pairs(s_stars[1]), "x must have at least two layers")
})
