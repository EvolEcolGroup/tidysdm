#' Thin points dataset based on geographic and temporal distance
#'
#' This function thins a dataset so that only observations that have a distance
#' from each other greater than "dist_min" in space and "interval_min" in time
#' are retained.
#'
#' Geographic distances are measured in the appropriate units for the projection
#' used. In case of raw latitude and longitude (e.g. as provided in a
#' data.frame), the crs is set to WGS84, and units are set to meters. Time
#' interval are estimated in days. Note that for very long time period, the
#' simple conversion x years = 365 * x days might lead to slightly shorter
#' intervals than expected, as it ignores leap years. The function [y2d()]
#' provides a closer approximation.
#'
#' This function an algorithm analogous to `spThin`, with the exception that
#' neighbours are defined in terms of both space and time.
#'
#' @param data An [`sf::sf`] data frame, or a data frame with coordinate
#'   variables. These can be defined in `coords`, unless they have standard
#'   names (see details below).
#' @param coords A vector of length two giving the names of the "x" and "y"
#'   coordinates, as found in `data`. If left to NULL, the function will try to
#'   guess the columns based on standard names `c("x", "y")`, `c("X","Y")`,
#'   `c("longitude", "latitude")`, or `c("lon", "lat")`
#' @param time_col The name of the column with time; if time is not a lubridate
#'   object, use `lubridate_fun` to provide a function that can be used to
#'   convert appropriately
#' @param lubridate_fun function to convert the time column into a lubridate
#'   object
#' @param dist_min Minimum distance between points (in units appropriate for the
#'   projection, or meters for lonlat data).
#' @param interval_min Minimum time interval between points, in days.
#' @param dist_method method to compute distance, either "euclidean" or
#'   "great_circle". Defaults to "great_circle", which is more accurate but
#'   takes slightly longer.
#' @returns An object of class [`sf::sf`] or [`data.frame`], the same as "data".
#' @examples
#' # a small raster with three time steps
#' grid_raster <- terra::rast(matrix(1:64, ncol = 8, byrow = TRUE),
#'   extent = terra::ext(c(-2, 2, -2, 2)), crs = "lonlat"
#' )
#' grid_raster <- c(grid_raster, grid_raster, grid_raster)
#' terra::time(grid_raster) <- as.Date(
#'   c("2000-01-01", "2010-01-01", "2020-01-01")
#' )
#' # presences with their dates
#' locations <- data.frame(
#'   lon = c(0.8, 1.9, 0.7, 0.4, 0.45),
#'   lat = c(1.3, -1.8, -0.9, 1.2, 1.25),
#'   time = lubridate::ymd(c(
#'     "2000-03-01", "2010-06-01", "2010-07-01", "2020-01-01", "2020-02-01"
#'   ), tz = "UTC")
#' )
#' # remove presences closer than 20 km and one year
#' set.seed(123)
#' thin_by_dist_time(locations,
#'   dist_min = km2m(20), interval_min = 365,
#'   coords = c("lon", "lat")
#' )
#' @export
#' @importFrom rlang :=

# This code is an adaptation of spThin to work on sf objects

thin_by_dist_time <- function(data, dist_min, interval_min, coords = NULL,
                              time_col = "time", lubridate_fun = c,
                              dist_method = c("great_circle", "euclidean")) {
  return_dataframe <- FALSE
  orig_data <- data
  if (!inherits(data, "sf")) {
    coords <- check_coords_names(data = data, coords = coords)
    data <- sf::st_as_sf(data, coords = coords, crs = 4326)
    return_dataframe <- TRUE
  }

  dist_method <- match.arg(dist_method)
  needs_transform <- dist_method == "great_circle" &&
    sf::st_crs(data) != sf::st_crs(4326)
  if (needs_transform) {
    original_crs <- sf::st_crs(data)
    data <- sf::st_transform(data, 4326)
  }

  # Create a vector of times formatted as proper dates
  time_lub <- lubridate_fun(data[[time_col]])
  if (!inherits(time_lub, "POSIXct")) {
    stop("time is not a date (or cannot be coerced to one)")
  }
  # Set the units explicitly, as automatic difftime units depend on values
  time_in_days <- as.numeric(
    difftime(time_lub, lubridate::origin, units = "days")
  )

  # Build sparse space-time neighbour list without allocating N x N matrices
  nb <- sparse_dist_neighbors(
    data,
    dist_min = dist_min,
    time_in_days = time_in_days,
    interval_min = interval_min
  )
  points_to_keep <- thin_sparse_graph(nb)

  if (return_dataframe) {
    return(as.data.frame(orig_data[points_to_keep, , drop = FALSE]))
  }

  thinned_points <- data[points_to_keep, ]
  if (needs_transform) {
    thinned_points <- sf::st_transform(thinned_points, original_crs)
  }
  thinned_points
}
