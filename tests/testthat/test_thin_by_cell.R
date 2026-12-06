test_that("thin_by_cell respects projections", {
  # get the lacerta data and set crs to latlong
  lacerta <- sf::st_as_sf(lacerta, coords = c("longitude", "latitude"))
  sf::st_crs(lacerta) <- "+proj=longlat"
  # get the raster (with crs latlong)
  land_mask <- terra::readRDS(system.file("extdata/lacerta_land_mask.rds",
    package = "tidysdm"
  ))
  # and npw project it
  iberia_proj4 <- "+proj=aea +lon_0=-4.0 +lat_1=36.8 +lat_2=42.6 +lat_0=39.7 +datum=WGS84 +units=m +no_defs" # nolint
  land_mask <- terra::project(land_mask, y = iberia_proj4)
  # thin the data with a mismatch in projections
  set.seed(123)
  lacerta_thin <- thin_by_cell(lacerta, land_mask)
  # now project the points
  lacerta_proj <- sf::st_transform(lacerta, iberia_proj4)
  # and thin the data with matching projections
  set.seed(123)
  lacerta_thin_proj <- thin_by_cell(lacerta_proj, land_mask)
  # check that the thinning is the same
  expect_equal(lacerta_thin, lacerta_thin_proj)
  # confirm that if we had used a data.frame with the wrong projection we would
  # get a nonsense result
  lacerta_df <- as.data.frame(lacerta) %>%
    dplyr::bind_cols(sf::st_coordinates(lacerta))
  set.seed(123)
  lacerta_thin_df <- thin_by_cell(lacerta_df, land_mask)
  expect_false(nrow(lacerta_thin_df) == nrow(lacerta_thin))
})


test_that("thin_by_cell works correctly with coords and sf", {
  library(terra)
  # Minimal raster grid
  r <- terra::rast(
    ncols = 2, nrows = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2,
    crs = "EPSG:4326"
  )
  values(r) <- 1

  # sf points that ALSO keep longitude/latitude columns
  occ <- tibble::tibble(
    id = 1:3,
    longitude = c(0.25, 0.75, 1.25),
    latitude = c(0.25, 0.75, 1.25)
  ) |>
    sf::st_as_sf(
      coords = c("longitude", "latitude"), crs = 4326,
      remove = FALSE
    )

  # this should work
  set.seed(123)
  new_obs <- thin_by_cell(occ, r)
  # if we give coords, it should be ignored and we should get a warning
  set.seed(123)
  expect_warning(
    new_obs_coords <- thin_by_cell(occ, r, coords = c(
      "longitude",
      "latitude"
    )),
    "The 'coords' argument is ignored when 'data' is an sf object, as"
  )
  expect_equal(new_obs, new_obs_coords)
  # no warning with X and Y as coords
  set.seed(123)
  new_obs_xy <- thin_by_cell(occ, r, coords = c("X", "Y"))
  expect_equal(new_obs, new_obs_xy)
  names(occ) <- c("id", "X", "Y", "geometry")
  # again we expect no error and no warning, and the same result as before
  set.seed(123)
  new_obs_xy_rep <- thin_by_cell(occ, r, coords = c("X", "Y"))
  expect_equal(new_obs$id, new_obs_xy_rep$id)

  # geometry-only raster (no stored values) keeps in-bounds points
  r_empty <- terra::rast(r)
  expect_false(terra::hasValues(r_empty))
  thinned_empty <- thin_by_cell(occ, r_empty, drop_na = TRUE)
  expect_identical(nrow(thinned_empty), 2L)
})

test_that("thin_by_cell with agg_fact gives the same points for a seed", {
  r <- terra::rast(
    ncols = 4, nrows = 4, xmin = 0, xmax = 4, ymin = 0, ymax = 4,
    crs = "EPSG:4326"
  )
  terra::values(r) <- 1
  # four points in one aggregated (2 x 2) cell, and two in another
  occ <- data.frame(
    id = 1:6,
    x = c(0.5, 1.5, 0.5, 1.5, 2.5, 3.5),
    y = c(0.5, 0.5, 1.5, 1.5, 2.5, 3.5)
  )
  set.seed(123)
  thinned <- thin_by_cell(occ, r, coords = c("x", "y"), agg_fact = 2)
  # one point per aggregated cell, the same as in earlier versions
  expect_identical(thinned$id, c(5L, 4L))
})

test_that("thin_by_cell keeps categorical codes missing from the table", {
  r <- terra::rast(
    nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2,
    crs = "EPSG:4326"
  )
  terra::values(r) <- c(1, 2, 3, NA)
  # code 3 has no category, but its cell has a value
  levels(r) <- data.frame(id = 1:2, cat = c("a", "b"))
  occ <- data.frame(x = c(0.5, 1.5, 0.5, 1.5), y = c(1.5, 1.5, 0.5, 0.5))
  thinned <- thin_by_cell(occ, r, coords = c("x", "y"))
  expect_identical(nrow(thinned), 3L)
})

test_that("thin_by_cell stops if X cannot be moved to X_original", {
  r <- terra::rast(
    nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2,
    crs = "EPSG:4326"
  )
  terra::values(r) <- 1
  occ <- sf::st_as_sf(
    data.frame(x = c(0.5, 1.5), y = 0.5, X = 1:2, X_original = c("a", "b")),
    coords = c("x", "y"), crs = 4326
  )
  expect_error(thin_by_cell(occ, r), "already has 'X_original'")
})
