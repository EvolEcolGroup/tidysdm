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
#' # keep one presence per cell and time step
#' thin_by_cell_time(locations, raster = grid_raster, coords = c("lon", "lat"))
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

  # The points are thinned as if each time slice were thinned in turn with
  # thin_by_cell() (the slices in order of first appearance in the shuffled
  # data), drawing the same random numbers, so that results for a given seed
  # are the same as in earlier versions; the work on the points themselves is
  # vectorised across slices

  # Randomise the row order, and find the cell of each point once on the
  # spatial grid shared by all time slices
  ord <- sample.int(nrow(data))
  ti_ord <- time_indices[ord]
  cell_ids <- terra::cellFromXY(raster[[1L]], xy[ord, , drop = FALSE])

  # One key per (time slice, cell) pair; points outside the raster (NA cell)
  # share one key per time slice
  pair_key <- time_cell_key(ti_ord, cell_ids, terra::ncell(raster[[1L]]))

  # Whether a (time slice, cell) pair can be kept does not depend on the order
  # of the points: check each occupied pair once, extracting values only for
  # the occupied cells (keep in-bounds cells when the raster defines geometry
  # without values)
  first <- which(!duplicated(pair_key))
  pair_ok <- !is.na(cell_ids[first]) | !drop_na
  if (drop_na && any(pair_ok) && terra::hasValues(raster)) {
    idx <- which(pair_ok)
    vals <- cell_layer_values(raster,
      cells = cell_ids[first[idx]],
      layers = ti_ord[first[idx]]
    )
    pair_ok[idx] <- !is.na(vals)
  }
  point_ok <- pair_ok[match(pair_key, pair_key[first])]

  # Shuffle the points within each time slice, then (with agg_fact) the points
  # kept in that slice, drawing in the same order as thinning slice by slice;
  # the number of points kept in each slice (its valid pairs) is known already
  slices <- unique(ti_ord)
  pos_by_t <- split(seq_along(ord), factor(ti_ord, levels = slices))
  n_kept <- tabulate(match(ti_ord[first[pair_ok]], slices),
    nbins = length(slices)
  )
  agg_perm <- vector("list", length(slices))
  for (k in seq_along(slices)) {
    pos_t <- pos_by_t[[k]]
    pos_by_t[[k]] <- pos_t[sample.int(length(pos_t))]
    if (!is.null(agg_fact)) {
      agg_perm[[k]] <- sample.int(n_kept[k])
    }
  }

  # Keep the first point of each valid (time slice, cell) pair; since keys
  # differ between slices, one pass over all slices thins each slice
  pos <- unlist(pos_by_t, use.names = FALSE)
  pos_keep <- pos[!duplicated(pair_key[pos]) & point_ok[pos]]

  if (!is.null(agg_fact) && length(pos_keep) > 0L) {
    # apply the shuffles of the kept points within each slice
    offsets <- cumsum(c(0L, n_kept[-length(n_kept)]))
    pos_keep <- pos_keep[unlist(agg_perm) + rep.int(offsets, n_kept)]
    # and keep the first point of each (time slice, aggregated cell) pair
    raster_agg <- terra::aggregate(terra::rast(raster[[1L]]), fact = agg_fact)
    cell_ids_agg <- terra::cellFromXY(
      raster_agg,
      xy[ord[pos_keep], , drop = FALSE]
    )
    agg_key <- time_cell_key(
      ti_ord[pos_keep], cell_ids_agg,
      terra::ncell(raster_agg)
    )
    pos_keep <- pos_keep[!duplicated(agg_key)]
  }

  data_thin <- data[ord[pos_keep], , drop = FALSE]
  if (prep$return_sf) {
    data_thin <- data_thin[, setdiff(names(data_thin), c("X", "Y")),
      drop = FALSE
    ]
  }
  data_thin
}

# Values of `raster` at the given cells, each taken from its own layer. The
# layers needed are extracted together for blocks of cells, one call per block
# rather than one per layer, holding at most about max_values values at once
cell_layer_values <- function(raster, cells, layers, max_values = 1e7) {
  # keep only the layers needed
  used <- sort(unique(layers))
  if (length(used) < terra::nlyr(raster)) {
    raster <- terra::subset(raster, used)
  }
  layer_pos <- match(layers, used)
  # extract each cell once, in blocks of cells
  u_cells <- unique(cells)
  cell_pos <- match(cells, u_cells)
  block <- max(1L, floor(max_values / length(used)))
  vals <- rep(NA_real_, length(cells))
  for (s in seq(1L, length(u_cells), by = block)) {
    e <- min(s + block - 1L, length(u_cells))
    # a matrix of cells (rows) by layers (columns)
    m <- terra::extract(raster, u_cells[s:e], raw = TRUE)
    in_block <- which(cell_pos >= s & cell_pos <= e)
    vals[in_block] <- m[cbind(
      cell_pos[in_block] - s + 1L,
      layer_pos[in_block]
    )]
  }
  vals
}

# A key identifying each (time index, cell) pair; NA cells (points outside the
# raster) get one key per time index. Numeric keys are exact below 2^52,
# otherwise fall back on strings, with every digit of the cell numbers
# (paste() would write 1e+15 for both 1e15 and 1e15 + 1)
time_cell_key <- function(time_index, cell_ids, ncells) {
  cell_ids[is.na(cell_ids)] <- 0
  n_times <- max(c(time_index, 1L))
  if ((as.numeric(ncells) + 1) * n_times < 2^52) {
    (time_index - 1) * (as.numeric(ncells) + 1) + cell_ids
  } else {
    sprintf("%d_%.0f", as.integer(time_index), cell_ids)
  }
}

# Match each timestamp in `times` to the nearest element of `time_steps` in
# O(N log T) using C-level findInterval() on midpoints (reused across *_time()).
# The result is the same as which.min(abs(time - time_steps)) for each time:
# among equally near steps (repeated steps, or a time exactly half way between
# two), the first in the order of `time_steps`
match_nearest_time <- function(times, time_steps) {
  t_num <- as.numeric(times)
  ts_num <- as.numeric(time_steps)
  # distinct steps in increasing order; order() is stable, so each repeated
  # step keeps its first position in time_steps
  ord <- order(ts_num)
  ord <- ord[!duplicated(ts_num[ord])]
  ts_sorted <- ts_num[ord]
  n_steps <- length(ts_sorted)
  if (n_steps == 1L) {
    return(rep.int(ord, length(t_num)))
  }
  # nearest step from the midpoints between consecutive steps
  mids <- 0.5 * (ts_sorted[-n_steps] + ts_sorted[-1L])
  k <- findInterval(t_num, mids) + 1L
  # compare with the steps on either side, by distance and then by position
  # in time_steps, to settle ties (and rounding of the midpoints) as
  # which.min() does
  for (side in c(-1L, 1L)) {
    k_side <- pmin(pmax(k + side, 1L), n_steps)
    d_k <- abs(t_num - ts_sorted[k])
    d_side <- abs(t_num - ts_sorted[k_side])
    better <- which(d_side < d_k | (d_side == d_k & ord[k_side] < ord[k]))
    k[better] <- k_side[better]
  }
  ord[k]
}
