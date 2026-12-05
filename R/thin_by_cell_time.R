#' Thin point dataset to have 1 observation per raster cell per time slice
#'
#' This function thins a dataset so that only one observation per cell per time
#' slice is retained. We use a raster with layers as time slices to define the
#' data cube on which thinning is enforced (see details below on how time should
#' be formatted).
#'
#' Further spatial thinning can be achieved by aggregating cells in the raster
#' before thinning, as achieved by setting `agg_fact` > 1 (aggregation works in
#' a manner equivalent to [terra::aggregate()]). Note that if `data` is an `sf`
#' object, the function will transform the coordinates to the same projection as
#' the `raster` (recommended); if `data` is a data.frame, it is up to the user
#' to ensure that the coordinates are in the correct units.
#'
#' @param data An [`sf::sf`] data frame, or a data frame with coordinate
#'   variables. These can be defined in `coords`, unless they have standard
#'   names (see details below).
#' @param raster A [`terra::SpatRaster`] or `stars` object that defined the grid
#'   with layers corresponding to the time slices (times should be set as either
#'   `POSIXct`, `Date` or `"years"`, see [terra::time()] for details), or a
#'   [`terra::SpatRasterDataset`] where the first dataset will be used (again,
#'   times for that dataset should be set as either `POSIXct`, `Date` or
#'   `"years"`).
#' @param coords a vector of length two giving the names of the "x" and "y"
#'   coordinates, as found in `data`. If left to NULL, the function will try to
#'   guess the columns based on standard names `c("x", "y")`, `c("X","Y")`,
#'   `c("longitude", "latitude")`, or `c("lon", "lat")`
#' @param time_col The name of the column with time; if time is not a lubridate
#'   object, use `lubridate_fun` to provide a function that can be used to
#'   convert appropriately
#' @param lubridate_fun function to convert the time column into a lubridate
#'   object
#' @param drop_na boolean on whether locations that are NA in the raster should
#'   be dropped.
#' @param agg_fact positive integer. Aggregation factor expressed as number of
#'   cells in each direction (horizontally and vertically). Or two integers
#'   (horizontal and vertical aggregation factor) or three integers (when also
#'   aggregating over layers). Defaults to NULL, which implies no aggregation
#'   (i.e. thinning is done on the grid of `raster`)
#' @returns An object of class [`sf::sf`] or [`data.frame`], the same as "data".
#' @export

thin_by_cell_time <- function(data, raster, coords = NULL, time_col = "time",
                              lubridate_fun = c, drop_na = TRUE,
                              agg_fact = NULL) {
  # Extract and validate times
  time_lub <- lubridate_fun(data[[time_col]])
  if (anyNA(time_lub)) {
    stop("some values in time_col are not a data (or cannot be coerced to one)")
  }
  if (!inherits(time_lub, "POSIXct")) {
    stop("time is not a date (or cannot be coerced to one)")
  }

  # If we have a SpatRasterDataset, get the first dataset
  if (inherits(raster, "SpatRasterDataset")) {
    raster <- raster[[1L]]
  }
  if (inherits(raster, "stars")) {
    raster <- stars_to_spatraster_time(raster)
  }

  time_steps <- terra::time(raster)
  if (anyNA(time_steps)) {
    stop(
      "`raster` does not have a time dimension; use `terra::time()` ",
      "to set it"
    )
  }
  if (terra::timeInfo(raster)[1L, 2L] == "years") {
    time_steps <- lubridate::date_decimal(time_steps)
  }
  if (inherits(time_steps, "Date")) {
    time_steps <- as.POSIXct(time_steps)
  }
  out_of_range_warning(time_lub, time_steps)

  # Match every point to its nearest time slice in O(N log T) C code
  time_indices <- match_nearest_time(time_lub, time_steps)

  # Transform/extract coordinates once across all time slices
  prep <- prep_thin_coords(data, raster[[1L]], coords = coords)
  data <- prep$data
  xy <- prep$xy

  # Randomise row indices once, compute cell IDs once on the shared spatial grid
  ord <- sample.int(nrow(data))
  ti_ord <- time_indices[ord]
  cell_ids <- terra::cellFromXY(raster[[1L]], xy[ord, , drop = FALSE])

  # Deduplicate (time_index, cell_id) pairs in one vectorized pass
  ncells <- terra::ncell(raster[[1L]])
  if (as.numeric(ncells) * length(time_steps) < 2^52) {
    pair_key <- cell_ids + (ti_ord - 1) * ncells
    keep <- !duplicated(pair_key)
  } else {
    keep <- !duplicated(paste(ti_ord, cell_ids, sep = "_"))
  }

  if (drop_na) {
    valid_pos <- which(keep & !is.na(cell_ids))
    keep[] <- FALSE
    if (length(valid_pos) > 0L) {
      by_t <- split(valid_pos, ti_ord[valid_pos])
      for (t_chr in names(by_t)) {
        pos_t <- by_t[[t_chr]]
        r_t <- raster[[as.integer(t_chr)]]
        if (!terra::hasValues(r_t)) {
          keep[pos_t] <- TRUE
        } else {
          vals <- terra::extract(r_t, cell_ids[pos_t])
          ok <- !is.na(vals[[1L]])
          keep[pos_t[ok]] <- TRUE
        }
      }
    }
  }

  ord_keep <- ord[keep]
  ti_keep <- ti_ord[keep]

  if (!is.null(agg_fact) && length(ord_keep) > 0L) {
    raster_agg <- terra::aggregate(terra::rast(raster[[1L]]), fact = agg_fact)
    cell_ids_agg <- terra::cellFromXY(
      raster_agg,
      xy[ord_keep, , drop = FALSE]
    )
    ncells_agg <- terra::ncell(raster_agg)
    if (as.numeric(ncells_agg) * length(time_steps) < 2^52) {
      keep_agg <- !duplicated(cell_ids_agg + (ti_keep - 1) * ncells_agg)
    } else {
      keep_agg <- !duplicated(paste(ti_keep, cell_ids_agg, sep = "_"))
    }
    ord_keep <- ord_keep[keep_agg]
  }

  data_thin <- data[ord_keep, , drop = FALSE]
  if (prep$return_sf) {
    data_thin <- data_thin[, setdiff(names(data_thin), c("X", "Y")),
      drop = FALSE
    ]
  }
  data_thin
}

# Match each timestamp in `times` to the nearest element of `time_steps` in
# O(N log T) using C-level findInterval() on midpoints (reused across *_time())
match_nearest_time <- function(times, time_steps) {
  n_steps <- length(time_steps)
  if (n_steps == 1L) {
    return(rep.int(1L, length(times)))
  }
  ts_num <- as.numeric(time_steps)
  ord <- order(ts_num)
  ts_sorted <- ts_num[ord]
  mids <- 0.5 * (ts_sorted[-n_steps] + ts_sorted[-1L])
  ord[findInterval(as.numeric(times), mids, left.open = TRUE) + 1L]
}
