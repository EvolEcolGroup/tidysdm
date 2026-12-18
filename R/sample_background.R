#' Sample background points for SDM analysis
#'
#' This function samples background points from a raster given a set of
#' presences. The locations returned as the center points of the sampled cells,
#' which can overlap with the presences (in contrast to pseudo-absences, see
#' [sample_pseudoabs]). The following methods are implemented:
#' * 'random': background randomly sampled from the region covered by the
#' raster (i.e. not NAs).
#' * 'dist_max': background randomly sampled from the unioned buffers
#' of 'dist_max' from presences (distances in 'm' for lonlat rasters, and in map
#' units for projected rasters). Using the union of buffers means that areas
#' that are in multiple buffers are not oversampled. This is also referred to as
#' "thickening".
#' * 'bias': background points are sampled according to a surface representing
#' the biased sampling effort.
#'
#' Note that the units of distance depend on the projection of the raster.
#' @param data An [`sf::sf`] data frame, or a data frame with coordinate
#'   variables. These can be defined in `coords`, unless they have standard
#'   names (see details below).
#' @param raster the [terra::SpatRaster] or `stars` from which cells will be
#'   sampled (the first layer will be used to determine which cells are NAs, and
#'   thus can not be sampled). If sampling is "bias", then the sampling
#'   probability will be proportional to the values on the first layer (i.e.
#'   band) of the raster.
#' @param n number of background points to sample.
#' @param coords a vector of length two giving the names of the "x" and "y"
#'   coordinates, as found in `data`. If left to NULL, the function will try to
#'   guess the columns based on standard names `c("x", "y")`, `c("X","Y")`,
#'   `c("longitude", "latitude")`, or `c("lon", "lat")`.
#' @param method sampling method. One of 'random', 'dist_max', and 'bias'. For
#'   dist_max, the maximum distance is set as an additional element of a vector,
#'   e.g c('dist_max',70000).
#' @param class_label the label given to the sampled points. Defaults to
#'   `background`
#' @param return_pres return presences together with background in a single
#'   tibble.
#' @returns An object of class [tibble::tibble]. If presences are returned, the
#'   presence level is set as the reference (to match the expectations in the
#'   `yardstick` package that considers the first level to be the event).
#' @examples
#' data(lacerta)
#' lacerta <- sf::st_as_sf(lacerta, coords = c("longitude", "latitude"))
#' sf::st_crs(lacerta) <- 4326
#' land_mask <- terra::readRDS(system.file("extdata/lacerta_land_mask.rds",
#'   package = "tidysdm"
#' ))
#' set.seed(123)
#' lacerta_bg <- sample_background(lacerta,
#'   raster = land_mask, n = 500, method = "random"
#' )
#' table(lacerta_bg$class)
#' @export


sample_background <- function(data, raster, n, coords = NULL,
                              method = "random", class_label = "background",
                              return_pres = TRUE) {
  if (inherits(raster, "stars")) raster <- as(raster, "SpatRaster")
  coord_info <- extract_sampling_coords(data, coords)
  xy_pres <- coord_info$xy
  coords <- coord_info$coords
  return_sf <- coord_info$return_sf
  crs_from_sf <- coord_info$crs

  dist_max <- NULL
  if (method[1] == "dist_max") {
    if (length(method) != 2) {
      stop("method 'dist_max' should have one threshold, e.g. c('dist_max',50)")
    }
    dist_max <- as.numeric(method[2])
  } else if (!method[1] %in% c("random", "bias")) {
    stop("method has to be one of 'random', 'dist_max', or 'bias'")
  }

  background <- sample_background_xy(
    xy_pres = xy_pres,
    raster = raster,
    n = n,
    coords = coords,
    method_name = method[1],
    dist_max = dist_max,
    class_label = class_label
  )

  if (return_pres) {
    presences <- tibble::as_tibble(as.data.frame(xy_pres))
    names(presences) <- coords
    presences$class <- "presence"
    background <- dplyr::bind_rows(presences, background)
    background$class <- stats::relevel(
      factor(background$class),
      ref = "presence"
    )
  }
  if (return_sf) {
    background <- sf::st_as_sf(background, coords = coords, crs = crs_from_sf)
  }
  background
}

# Shared coordinate extraction/validation for sample_background* and
# sample_pseudoabs* without mutating `data` via bind_cols()
extract_sampling_coords <- function(data, coords = NULL) {
  if (inherits(data, "sf")) {
    xy <- sf::st_coordinates(data)[, 1:2, drop = FALSE]
    if (all(c("X", "Y") %in% names(data))) {
      if (anyNA(data$X) || anyNA(data$Y)) {
        stop("sf object contains NA values in the X and Y coordinates")
      }
      if (!all(data$X == xy[, 1L]) || !all(data$Y == xy[, 2L])) {
        stop(
          "sf object contains X and Y coordinates that do not match ",
          "the sf point geometry"
        )
      }
    }
    if (!is.null(coords) && !all(coords %in% c(names(data), "X", "Y"))) {
      check_coords_names(data, coords)
    }
    # If the user explicitly selected existing non-X/Y columns, honour them
    if (
      !is.null(coords) &&
        !identical(coords, c("X", "Y")) &&
        all(coords %in% names(data))
    ) {
      xy <- cbind(data[[coords[1L]]], data[[coords[2L]]])
      colnames(xy) <- coords
    }
    list(
      xy = xy,
      coords = if (is.null(coords)) c("X", "Y") else coords,
      return_sf = TRUE,
      crs = sf::st_crs(data)
    )
  } else {
    coords <- check_coords_names(data, coords)
    xy <- cbind(data[[coords[1L]]], data[[coords[2L]]])
    colnames(xy) <- coords
    list(xy = xy, coords = coords, return_sf = FALSE, crs = NULL)
  }
}

# Core single-slice background sampler working directly on an N x 2 matrix;
# n_pres is the number of presences reported when there are too few cells
sample_background_xy <- function(xy_pres, raster, n, coords,
                                 method_name, dist_max = NULL,
                                 class_label = "background",
                                 n_pres = nrow(xy_pres)) {
  sampling_raster <- raster[[1L]]
  names(sampling_raster) <- "class"

  no_overlap <- FALSE
  if (!is.null(dist_max)) {
    xy_u <- unique(xy_pres)
    max_buffer <- terra::buffer(
      terra::vect(xy_u, crs = terra::crs(sampling_raster)),
      dist_max
    )
    buf_ext <- terra::ext(max_buffer)
    if (terra::relate(terra::ext(sampling_raster), buf_ext, "intersects")) {
      sampling_raster <- terra::crop(sampling_raster, buf_ext)
      sampling_raster <- terra::mask(
        sampling_raster, max_buffer,
        touches = FALSE
      )
    } else {
      no_overlap <- TRUE
    }
  }

  if (no_overlap) {
    cell_id <- integer(0)
  } else if (method_name == "bias") {
    # Read only layer 1 (not all layers of `raster`) in a single pass
    vals <- terra::values(sampling_raster, mat = FALSE)
    cell_id <- which(!is.na(vals))
    bias <- vals[cell_id]
    if (n == 0L) {
      cell_id <- integer(0)
    } else if (length(cell_id) > n) {
      if (any(bias < 0)) {
        stop("bias values must be non-negative")
      }
      pos <- bias > 0
      n_pos <- sum(pos)
      if (n_pos < n) {
        stop("too few positive probabilities")
      }
      # Exact O(M) Efraimidis-Spirakis exponential-key weighted sampling
      # without replacement: the cells with the n smallest keys, in
      # increasing order of key, have the same joint distribution (which
      # cells, and in which order) as base::sample()
      cell_pos <- cell_id[pos]
      keys <- stats::rexp(n_pos) / bias[pos]
      thresh <- sort(keys, partial = n)[n]
      idx <- which(keys <= thresh)
      idx <- idx[order(keys[idx])][seq_len(n)]
      cell_id <- cell_pos[idx]
    }
  } else {
    cell_id <- terra::cells(sampling_raster)
    if (length(cell_id) > n) {
      cell_id <- sample(x = cell_id, size = n, replace = FALSE)
    }
  }

  if (length(cell_id) < n) {
    warning(
      "There are fewer available cells for raster '",
      terra::time(sampling_raster), "' (", n_pres,
      " presences) than the requested ", n,
      " background points. Only ", length(cell_id),
      " will be returned.\n"
    )
  }

  background <- as.data.frame(terra::xyFromCell(sampling_raster, cell_id))
  names(background) <- coords
  background$class <- rep(class_label, nrow(background))
  background
}
