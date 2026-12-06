skip_if_not_installed("pastclim")
# set up a small world
# small grid
library(terra)
grid_raster <- terra::rast(matrix(1:16, ncol = 4, byrow = TRUE),
  extent = terra::ext(c(-2, 2, -2, 2)),
  crs = "epsg:4326"
)

terra::add(grid_raster) <- grid_raster

# locations (first is off to the side, then two pairs to each other
locations <- data.frame(
  lon = c(-1.5, -0.3, -0.6, 1.9, 1.4),
  lat = c(-1.8, 0.2, 0.8, -1.8, -1.5),
  time_bp = c(0, 0, 0, -10, -10),
  id = 1:5
)

test_that("thin_by_cell_time removes the correct points", {
  # with a data.frame that does not really involve time
  expect_error(
    thin_by_cell_time(locations,
      raster = grid_raster,
      time_col = "time_bp",
      lubridate_fun = pastclim::ybp2date
    ),
    "`raster` does not have a time dimension"
  )
  pastclim::time_bp(grid_raster) <- c(0, -10)
  set.seed(123)
  thin_100k <- thin_by_cell_time(locations,
    raster = grid_raster,
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date
  )
  expect_true(inherits(thin_100k, "data.frame"))
  expect_false(inherits(thin_100k, "sf"))
  # we lose one point in each pair
  expect_true(setequal(thin_100k$id, c(1, 2, 4)))

  # now set the times to prevent points 2 and 3 to overlap
  locations$time_bp <- c(0, 0, -10, -10, -10)
  set.seed(123)
  thin_100k_t <- thin_by_cell_time(locations,
    raster = grid_raster,
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date
  )
  # we should now have the first pair, but lose one of the last two
  expect_true(setequal(thin_100k_t$id, c(1, 2, 3, 5)))

  # repeat using unusal column names for coordinates
  locations2 <- locations %>%
    dplyr::rename(longitude2 = lon, latitude2 = lat)
  set.seed(123)
  thin_100k_t2 <- thin_by_cell_time(locations2,
    raster = grid_raster,
    coords = c("longitude2", "latitude2"),
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date
  )
  expect_true(setequal(thin_100k_t2$id, c(1, 2, 3, 5)))

  # repeat with an sf object
  set.seed(123)
  locations_sf <- sf::st_as_sf(locations, coords = c("lon", "lat")) %>%
    sf::st_set_crs(4326)
  thin_100k_t_sf <- thin_by_cell_time(locations_sf,
    raster = grid_raster,
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date
  )
  expect_true(inherits(thin_100k_t_sf, "sf"))
  expect_true(inherits(thin_100k_t_sf, "data.frame")) # it is also a df!
  expect_true(all(thin_100k_t$id == thin_100k_t_sf$id))

  # check that the function can handle a sf object with X, Y columns
  locations_xy <- locations_sf %>% dplyr::bind_cols(sf::st_coordinates(.))
  expect_no_error(thin_by_cell_time(locations_xy,
    raster = grid_raster,
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date
  ))
  locations_xy$X <- rep(NA)
  expect_warning(
    thin_by_cell(locations_xy,
      raster = grid_raster
    ),
    "sf object contained 'X' and 'Y' coordinates that did not match the sf point geometry" # nolint
  )

  # check that we provide an informative error if some times are na
  locations_sf_na <- locations_sf
  locations_sf_na$time_bp[1] <- NA
  expect_error(
    thin_by_cell_time(locations_sf_na,
      raster = grid_raster,
      time_col = "time_bp",
      lubridate_fun = pastclim::ybp2date
    ),
    "^some values in time_col"
  )

  # now use a SpatRasterDataset
  raster_list <- list(bio01 = grid_raster, bio10 = grid_raster)
  grid_sds <- terra::sds(raster_list)
  set.seed(123)
  thin_100k_sd <- thin_by_cell_time(locations_sf,
    raster = grid_sds,
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date
  )
  expect_true(inherits(thin_100k_sd, "sf"))
  expect_true(all(thin_100k_t$id == thin_100k_sd$id))
})

test_that("thin_by_cell_time works with stars", {
  pastclim::time_bp(grid_raster) <- c(0, -10)
  grid_stars <- stars::st_as_stars(grid_raster, as_attributes = FALSE)
  d <- stars::st_dimensions(grid_stars)
  d$time$refsys <- terra::timeInfo(grid_raster)$step[1]
  stars::st_dimensions(grid_stars) <- d
  set.seed(123)
  expect_no_error(thin_by_cell_time(locations,
    raster = grid_stars,
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date
  ))
})

# nolint start
# sample code to plot the small world to inspect what is going on
# plot(grid_raster,colNA="darkgray")
# polys(terra::as.polygons(grid_raster))
# points(vect(locations), col="red", cex=2)
# nolint end

test_that("thin_by_cell_time works with stars with POSIXct times", {
  this_raster <- terra::deepcopy(grid_raster)
  pastclim::time_bp(this_raster) <- c(0, -10)
  terra::time(this_raster) <- lubridate::date_decimal(terra::time(this_raster))
  grid_stars <- stars::st_as_stars(this_raster, as_attributes = FALSE)
  set.seed(123)
  thin_stars <- thin_by_cell_time(locations,
    raster = grid_stars,
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date
  )
  expect_true(setequal(thin_stars$id, c(1, 2, 4)))
})

test_that("thin_by_cell_time works with Date times", {
  this_raster <- terra::deepcopy(grid_raster)
  pastclim::time_bp(this_raster) <- c(0, -10)
  terra::time(this_raster) <- as.Date(
    lubridate::date_decimal(terra::time(this_raster))
  )
  expect_true(inherits(terra::time(this_raster), "Date"))
  set.seed(123)
  thin_date <- thin_by_cell_time(locations,
    raster = this_raster,
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date
  )
  expect_true(setequal(thin_date$id, c(1, 2, 4)))
  # and with a stars object with Date times
  grid_stars <- stars::st_as_stars(this_raster, as_attributes = FALSE)
  set.seed(123)
  thin_stars_date <- thin_by_cell_time(locations,
    raster = grid_stars,
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date
  )
  expect_identical(thin_stars_date, thin_date)
})

test_that("cell_layer_values takes each value from its own layer", {
  r <- terra::rast(ncols = 3, nrows = 2, nlyrs = 4)
  terra::values(r) <- seq_len(24)
  r[[3]][2] <- NA
  cells <- c(1, 2, 6, 2, 5)
  layers <- c(1, 3, 4, 4, 3)
  expected <- c(1, NA, 24, 20, 17)
  expect_identical(cell_layer_values(r, cells, layers), expected)
  # the same in blocks of one cell
  expect_identical(
    cell_layer_values(r, cells, layers, max_values = 1),
    expected
  )
})

test_that("match_nearest_time picks the same step as which.min()", {
  # unsorted and repeated steps; 2 and 4 are equally near two steps
  steps <- c(3, 1, 1, 5)
  times <- c(0, 1, 2, 3, 4, 6)
  expected <- sapply(times, function(a) which.min(abs(a - steps)))
  expect_identical(expected, c(2L, 2L, 1L, 1L, 1L, 4L))
  expect_identical(match_nearest_time(times, steps), expected)
  # a fractional time on the rounded midpoint, but nearer to the second step
  steps <- c(0.5, 0.1 * 7)
  expect_identical(which.min(abs(0.6000000000000001 - steps)), 2L)
  expect_identical(match_nearest_time(0.6000000000000001, steps), 2L)
})

test_that("time_cell_key gives distinct keys for distinct cells", {
  # a grid too large for numeric keys, so keys are strings
  keys <- time_cell_key(c(2L, 2L, 1L), c(1e15, 1e15 + 1, 1e15), ncells = 1e16)
  expect_type(keys, "character")
  expect_false(anyDuplicated(keys) > 0)
})

test_that("thin_by_cell_time with agg_fact gives the same points for a seed", {
  pastclim::time_bp(grid_raster) <- c(0, -10)
  # time 0: four points in the bottom-left aggregated (2 x 2) cell, and two in
  # the top-right one; time -10: three points in the bottom-left one
  locations_agg <- data.frame(
    lon = c(-1.5, -0.5, -1.5, -0.5, 0.5, 1.5, -1.5, -0.5, -0.6),
    lat = c(-1.5, -1.5, -0.5, -0.5, 1.5, 0.5, -1.5, -0.5, -0.6),
    time_bp = c(0, 0, 0, 0, 0, 0, -10, -10, -10),
    id = 1:9
  )
  set.seed(123)
  thinned <- thin_by_cell_time(locations_agg,
    raster = grid_raster,
    time_col = "time_bp",
    lubridate_fun = pastclim::ybp2date,
    agg_fact = 2
  )
  # one point per aggregated cell and time step, the same as in earlier
  # versions
  expect_identical(thinned$id, c(6L, 1L, 7L))
})
