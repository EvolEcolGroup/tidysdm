#' Sample background points for SDM analysis for points with a time point.
#'
#' This function samples background points from a raster given a set of
#' presences. The locations returned as the center points of the sampled cells,
#' which can overlap with the presences (in contrast to pseudo-absences, see
#' [sample_pseudoabs_time]). The following methods are implemented:
#' * 'random': background points randomly sampled from the region covered by the
#' raster (i.e. not NAs).
#' * 'dist_max': background points randomly sampled from the unioned buffers
#' of 'dist_max' from presences (distances in 'm' for lonlat rasters, and in map
#' units for projected rasters). Using the union of buffers means that areas
#' that are in multiple buffers are not oversampled. This is also referred to as
#' "thickening".
#' * 'bias': background points are sampled according to a surface representing
#' the biased sampling effort. Note that the surface for each time step is
#' normalised to sum to 1; use `n_per_time_step` to affect sampling effort
#' within each time step.
#'
#' @details Note that the time axis of the raster should be in `POSIXct` or
#'   `Date` format, or use `tstep="years"`. See [terra::time()] for details on
#'   how to set the time axis.
#' @param data An [`sf::sf`] data frame, or a data frame with coordinate
#'   variables. These can be defined in `coords`, unless they have standard
#'   names (see details below).
#' @param raster the [terra::SpatRaster], `stars` or [terra::SpatRasterDataset]
#'   from which cells will be sampled. If a [terra::SpatRasterDataset], the
#'   first dataset will be used to define which cells are valid, and which are
#'   NAs.
#' @param n_per_time_step number of background points to sample for each time
#'   step (i.e. a vector of length equal to the number of time steps in raster)
#' @param coords a vector of length two giving the names of the "x" and "y"
#'   coordinates, as found in `data`. If left to NULL, the function will try to
#'   guess the columns based on standard names `c("x", "y")`, `c("X","Y")`,
#'   `c("longitude", "latitude")`, or `c("lon", "lat")`
#' @param time_col The name of the column with time; if time is not a lubridate
#'   object, use `lubridate_fun` to provide a function that can be used to
#'   convert appropriately
#' @param lubridate_fun function to convert the time column into a lubridate
#'   object
#' @param method sampling method. One of 'random', 'dist_max', or 'bias'.
#' @param class_label the label given to the sampled points. Defaults to
#'   `background`
#' @param return_pres return presences together with background in a single
#'   tibble
#' @param time_buffer the buffer on the time axis around presences that defines
#'   their effect when sampling background with method 'dist_max'. If set to
#'   zero, presences have an effect only on the time step to which they are
#'   assigned in `raster`; if a positive value, it defines the number of days
#'   before and after the date provided in the `time` column for which the
#'   presence should be considered (e.g. 20 days means that a presence is
#'   considered in all time steps equivalent to plus and minus twenty days from
#'   its date).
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
#' sample_background_time(locations,
#'   raster = grid_raster, n_per_time_step = c(3, 3, 3),
#'   coords = c("lon", "lat")
#' )
#' @export


sample_background_time <- function(data, raster,
                                   n_per_time_step,
                                   coords = NULL,
                                   time_col = "time",
                                   lubridate_fun = c,
                                   method = "random",
                                   class_label = "background",
                                   return_pres = TRUE, time_buffer = 0) {
  if (time_buffer != 0 && method[1] != "dist_max") {
    stop("'time_buffer' should only be set with method 'dist_max'")
  }

  # Validate method once
  dist_max <- NULL
  if (method[1] == "dist_max") {
    if (length(method) != 2) {
      stop("method 'dist_max' should have one threshold, e.g. c('dist_max',50)")
    }
    dist_max <- as.numeric(method[2])
  } else if (!method[1] %in% c("random", "bias")) {
    stop("method has to be one of 'random', 'dist_max', or 'bias'")
  }

  # Extract times directly without copying/dropping geometry
  time_lub <- lubridate_fun(data[[time_col]])
  if (!inherits(time_lub, "POSIXct")) {
    stop("time is not a date (or cannot be coerced to one)")
  }

  if (inherits(raster, "SpatRasterDataset")) {
    raster <- raster[[1L]]
  }
  if (inherits(raster, "stars")) {
    raster <- stars_to_spatraster_time(raster)
  }

  n_lyr <- terra::nlyr(raster)
  if (length(n_per_time_step) != n_lyr) {
    stop(
      "length of 'n_per_time_step' should be the same as the number ",
      "of layers in 'raster'"
    )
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
      "when using terra::time() use either POSIXct or Dates, ",
      "or set tstep to 'years'"
    )
  }
  out_of_range_warning(time_lub, time_steps)

  # Extract coordinates once outside the time loop
  coord_info <- extract_sampling_coords(data, coords)
  xy_all <- coord_info$xy
  coords_out <- coord_info$coords
  return_sf <- coord_info$return_sf

  # Match each presence to its nearest time step, to count the presences of
  # each step (reported when a step has too few cells) and, for dist_max, to
  # find the presences around which to sample
  ti <- match_nearest_time(time_lub, time_steps)
  n_pres_by_time <- tabulate(ti, nbins = n_lyr)
  idx_by_time <- NULL
  time_indices_min <- NULL
  time_indices_max <- NULL
  if (method[1] == "dist_max") {
    if (time_buffer == 0) {
      idx_by_time <- split(seq_len(nrow(xy_all)), ti)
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
  }

  bg_list <- vector("list", n_lyr)
  for (i_index in seq_len(n_lyr)) {
    n_req <- n_per_time_step[i_index]
    if (n_req == 0) {
      next
    }
    if (method[1] == "dist_max") {
      rows_i <- if (time_buffer == 0) {
        idx_by_time[[as.character(i_index)]]
      } else {
        which(i_index >= time_indices_min & i_index <= time_indices_max)
      }
      if (length(rows_i) == 0L) {
        stop(
          "for time ", time_steps[i_index], " there no presences when ",
          n_req,
          " background points were requested; it is not possible to sample ",
          "from a 'dist_max' buffer without presences!"
        )
      }
      xy_sub <- xy_all[rows_i, , drop = FALSE]
      n_pres <- length(rows_i)
    } else {
      # random and bias sampling do not depend on the presences
      xy_sub <- xy_all[seq_len(min(2L, nrow(xy_all))), , drop = FALSE]
      n_pres <- n_pres_by_time[i_index]
    }

    raster_sub <- terra::subset(raster, i_index)
    bg_sub <- sample_background_xy(
      xy_pres = xy_sub,
      raster = raster_sub,
      n = n_req,
      coords = coords_out,
      method_name = method[1],
      dist_max = dist_max,
      class_label = class_label,
      n_pres = n_pres
    )
    bg_sub$time_step <- rep(time_steps[i_index], nrow(bg_sub))
    bg_list[[i_index]] <- bg_sub
  }

  background <- dplyr::bind_rows(bg_list)

  if (return_sf) {
    background <- sf::st_as_sf(
      background,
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
    background <- dplyr::bind_rows(background, presences)
    background$class <- stats::relevel(
      factor(background$class),
      ref = "presence"
    )
  }
  background
}
