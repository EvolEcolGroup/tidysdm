#' Sample pseudo-absence points for SDM analysis for points with a time point.
#'
#' This function samples pseudo-absence points from a raster given a set of
#' presences. The locations returned as the center points of the sampled cells,
#' which can not overlap with the presences (in contrast to background points,
#' see [sample_background_time]). The following methods are implemented:
#' * 'random': pseudo-absences randomly sampled from the region covered by the
#' raster (i.e. not NAs).
#' * 'dist_min': pseudo-absences randomly sampled from the region excluding
#'  a buffer
#' of 'dist_min' from presences (distances in 'm' for lonlat rasters, and in map
#' units for projected rasters).
#' * 'dist_max': pseudo-absences randomly sampled from the unioned buffers
#' of 'dist_max' from presences (distances in 'm' for lonlat rasters, and in map
#' units for projected rasters). Using the union of buffers means that areas
#' that are in multiple buffers are not oversampled. This is also referred to as
#' "thickening".
#' * 'dist_disc': pseudo-absences randomly sampled from the unioned discs
#'    around presences
#' with the two values of 'dist_disc' defining the minimum and maximum distance
#' from presences.
#'
#' @details Note that the time axis of the raster should be in `POSIXct` or
#' `Date` format, or use `tstep="years"`. See [terra::time()] for details on how
#' to set the time axis.
#' @param data An [`sf::sf`] data frame, or a data frame with coordinate
#'   variables. These can be defined in `coords`, unless they have standard
#'   names (see details below).
#' @param raster the [terra::SpatRaster], `stars` or [terra::SpatRasterDataset]
#'   from which cells will be sampled. If a [terra::SpatRasterDataset], the
#'   first dataset will be used to define which cells are valid, and which are
#'   NAs.
#' @param n_per_presence number of pseudoabsence points to sample for each
#'   presence
#' @param coords a vector of length two giving the names of the "x" and "y"
#'   coordinates, as found in `data`. If left to NULL, the function will try to
#'   guess the columns based on standard names `c("x", "y")`, `c("X","Y")`,
#'   `c("longitude", "latitude")`, or `c("lon", "lat")`
#' @param time_col The name of the column with time; if time is not a lubridate
#'   object, use `lubridate_fun` to provide a function that can be used to
#'   convert appropriately
#' @param lubridate_fun function to convert the time column into a lubridate
#'   object
#' @param method sampling method. One of 'random', 'dist_min', 'dist_max', or
#'   'dist_disc'.
#' @param class_label the label given to the sampled points. Defaults to
#'   `pseudoabs`
#' @param return_pres return presences together with pseudoabsences in a single
#'   tibble
#' @param time_buffer the buffer on the time axis around presences that defines
#'   their effect when sampling pseudoabsences. If set to zero, presences have
#'   an effect only on the time step to which they are assigned in `raster`; if
#'   a positive value, it defines the number of days before and after the date
#'   provided in the `time` column for which the presence should be considered
#'   (e.g. 20 days means that a presence is considered in all time steps
#'   equivalent to plus and minus twenty days from its date).
#' @returns An object of class [tibble::tibble]. If presences are returned, the
#'   presence level is set as the reference (to match the expectations in the
#'   `yardstick` package that considers the first level to be the event)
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
#' set.seed(123)
#' sample_pseudoabs_time(locations,
#'   raster = grid_raster, n_per_presence = 2,
#'   coords = c("lon", "lat")
#' )
#' @export


sample_pseudoabs_time <- function(data, raster, n_per_presence,
                                  coords = NULL, time_col = "time",
                                  lubridate_fun = c,
                                  method = "random", class_label = "pseudoabs",
                                  return_pres = TRUE, time_buffer = 0) {
  dist_bounds <- parse_pseudoabs_method(method)

  time_lub <- lubridate_fun(data[[time_col]])
  if (!inherits(time_lub, "POSIXct")) {
    stop("time is not a date (or cannot be coerced to one)")
  }

  if (inherits(raster, "stars")) {
    raster <- stars_to_spatraster_time(raster)
  }
  if (inherits(raster, "SpatRasterDataset")) {
    raster <- raster[[1L]]
  }

  time_steps <- terra::time(raster)
  if (terra::timeInfo(raster)[1L, 2L] == "years") {
    time_steps <- lubridate::date_decimal(time_steps)
  }
  if (inherits(time_steps, "Date")) {
    time_steps <- as.POSIXct(time_steps)
  }
  if (!inherits(time_steps, "POSIXct")) {
    stop(
      "the units of the time axis of the raster are not defined;\n",
      "when using terra::time() use either POSIXct or Dates, or set ",
      "tstep to 'years'"
    )
  }

  out_of_range_warning(time_lub, time_steps)

  # Match timestamps in O(N log T); compute only once when time_buffer == 0
  time_indices <- match_nearest_time(time_lub, time_steps)
  if (time_buffer == 0) {
    idx_by_time <- split(seq_len(nrow(data)), time_indices)
  } else {
    time_indices_min <- match_nearest_time(
      time_lub - lubridate::days(time_buffer),
      time_steps
    )
    time_indices_max <- match_nearest_time(
      time_lub + lubridate::days(time_buffer),
      time_steps
    )
  }

  # Extract coordinates once outside the loop and count presences via tabulate()
  coord_info <- extract_sampling_coords(data, coords)
  xy_all <- coord_info$xy
  coords_out <- coord_info$coords
  return_sf <- coord_info$return_sf

  pres_counts <- tabulate(time_indices, nbins = terra::nlyr(raster))
  unique_times <- unique(time_indices)
  pa_list <- vector("list", length(unique_times))

  for (k in seq_along(unique_times)) {
    i_index <- unique_times[k]
    n_pres_this_time <- pres_counts[i_index]
    rows_i <- if (time_buffer == 0) {
      idx_by_time[[as.character(i_index)]]
    } else {
      which(i_index >= time_indices_min & i_index <= time_indices_max)
    }
    xy_sub <- xy_all[rows_i, , drop = FALSE]
    raster_sub <- terra::subset(raster, i_index)

    pa_sub <- sample_pseudoabs_xy(
      xy_pres = xy_sub,
      raster = raster_sub,
      n = n_per_presence * n_pres_this_time,
      coords = coords_out,
      dist_min = dist_bounds$dist_min,
      dist_max = dist_bounds$dist_max,
      class_label = class_label
    )
    pa_sub$time_step <- rep(time_steps[i_index], nrow(pa_sub))
    pa_list[[k]] <- pa_sub
  }

  pseudoabsences <- dplyr::bind_rows(pa_list)

  if (return_sf) {
    pseudoabsences <- sf::st_as_sf(
      pseudoabsences,
      coords = coords_out,
      crs = coord_info$crs
    )
  }

  if (return_pres) {
    if (return_sf) {
      presences <- sf::st_sf(geometry = sf::st_geometry(data))
    } else {
      presences <- data[, coords_out, drop = FALSE]
    }
    presences$class <- "presence"
    presences$time_step <- time_lub
    pseudoabsences <- dplyr::bind_rows(pseudoabsences, presences)
    pseudoabsences$class <- stats::relevel(
      factor(pseudoabsences$class),
      ref = "presence"
    )
  }
  pseudoabsences
}
