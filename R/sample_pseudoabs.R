#' Sample pseudo-absence points for SDM analysis
#'
#' This function samples pseudo-absence points from a raster given a set of
#' presences. The locations returned as the center points of the sampled cells,
#' which can not overlap with the presences (in contrast to background points,
#' see [sample_background]). The following methods are implemented:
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
#'  around presences
#' with the two values of 'dist_disc' defining the minimum and maximum distance
#' from presences.
#' @param data An [`sf::sf`] data frame, or a data frame with coordinate
#'   variables. These can be defined in `coords`, unless they have standard
#'   names (see details below).
#' @param raster the [terra::SpatRaster] or `stars` from which cells will be
#'   sampled
#' @param n number of pseudoabsence points to sample
#' @param coords a vector of length two giving the names of the "x" and "y"
#'   coordinates, as found in `data`. If left to NULL, the function will try to
#'   guess the columns based on standard names `c("x", "y")`, `c("X","Y")`,
#'   `c("longitude", "latitude")`, or `c("lon", "lat")`
#' @param method sampling method. One of 'random', 'dist_min', 'dist_max', or
#'   'dist_disc'. Threshold distances are set as additional elements of a
#'   vector, e.g c('dist_min',70000) or c('dist_disc',50000,200000).
#' @param class_label the label given to the sampled points. Defaults to
#'   `pseudoabs`
#' @param return_pres return presences together with pseudoabsences in a single
#'   tibble
#' @returns An object of class [tibble::tibble]. If presences are returned, the
#'   presence level is set as the reference (to match the expectations in the
#'   `yardstick` package that considers the first level to be the event)
#' @examples
#' data(lacerta)
#' lacerta <- sf::st_as_sf(lacerta, coords = c("longitude", "latitude"))
#' sf::st_crs(lacerta) <- 4326
#' land_mask <- terra::readRDS(system.file("extdata/lacerta_land_mask.rds",
#'   package = "tidysdm"
#' ))
#' set.seed(123)
#' # pseudo-absences at least 50 km from any presence
#' lacerta_pa <- sample_pseudoabs(lacerta,
#'   raster = land_mask, n = 500,
#'   method = c("dist_min", km2m(50))
#' )
#' table(lacerta_pa$class)
#' @export


sample_pseudoabs <- function(data, raster, n, coords = NULL,
                             method = "random", class_label = "pseudoabs",
                             return_pres = TRUE) {
  if (inherits(raster, "stars")) raster <- as(raster, "SpatRaster")
  coord_info <- extract_sampling_coords(data, coords)
  xy_pres <- coord_info$xy
  coords <- coord_info$coords
  return_sf <- coord_info$return_sf
  crs_from_sf <- coord_info$crs

  dist_bounds <- parse_pseudoabs_method(method)
  pseudoabsences <- sample_pseudoabs_xy(
    xy_pres = xy_pres,
    raster = raster,
    n = n,
    coords = coords,
    dist_min = dist_bounds$dist_min,
    dist_max = dist_bounds$dist_max,
    class_label = class_label
  )

  if (return_pres) {
    presences <- tibble::as_tibble(as.data.frame(xy_pres))
    names(presences) <- coords
    presences$class <- "presence"
    pseudoabsences <- dplyr::bind_rows(presences, pseudoabsences)
    pseudoabsences$class <- stats::relevel(
      factor(pseudoabsences$class),
      ref = "presence"
    )
  }
  if (return_sf) {
    pseudoabsences <- sf::st_as_sf(
      pseudoabsences,
      coords = coords,
      crs = crs_from_sf
    )
  }
  pseudoabsences
}

parse_pseudoabs_method <- function(method) {
  dist_min <- dist_max <- NULL
  if (method[1] == "dist_disc") {
    if (length(method) != 3) {
      stop(
        "method 'dist_disc' should have two thresholds, ",
        "e.g. c('dist_disc',10,20)"
      )
    }
    dist_min <- as.numeric(method[2])
    dist_max <- as.numeric(method[3])
  } else if (method[1] == "dist_min") {
    if (length(method) != 2) {
      stop(
        "method 'dist_min' should have one threshold, ",
        "e.g. c('dist_min',10)"
      )
    }
    dist_min <- as.numeric(method[2])
  } else if (method[1] == "dist_max") {
    if (length(method) != 2) {
      stop(
        "method 'dist_max' should have one threshold, ",
        "e.g. c('dist_max',50)"
      )
    }
    dist_max <- as.numeric(method[2])
  } else if (!method[1] %in% "random") {
    stop(
      "method has to be one of 'random', 'dist_min', ",
      "'dist_max', or 'dist_disc'"
    )
  }
  list(dist_min = dist_min, dist_max = dist_max)
}

# Core single-slice pseudo-absence sampler: deduplicates presences, crops to
# max_buffer before masking, applies dist_min on the cropped raster, and masks
# presence cells after cropping
sample_pseudoabs_xy <- function(xy_pres, raster, n, coords,
                                dist_min = NULL, dist_max = NULL,
                                class_label = "pseudoabs") {
  sampling_raster <- raster[[1L]]
  names(sampling_raster) <- "class"

  xy_u <- unique(xy_pres)
  pts_vect <- if (!is.null(dist_min) || !is.null(dist_max)) {
    terra::vect(xy_u, crs = terra::crs(sampling_raster))
  } else {
    NULL
  }

  no_overlap <- FALSE
  # Apply dist_max first so cropping shrinks the raster before dist_min / NA
  if (!is.null(dist_max)) {
    max_buffer <- terra::buffer(pts_vect, dist_max)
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

  if (!no_overlap && !is.null(dist_min)) {
    min_buffer <- terra::buffer(pts_vect, dist_min)
    sampling_raster <- terra::mask(
      sampling_raster,
      min_buffer,
      inverse = TRUE,
      touches = FALSE
    )
  }

  if (no_overlap) {
    cell_id <- integer(0)
  } else {
    # Exclude presence cells after any crop
    pres_cells <- stats::na.omit(terra::cellFromXY(sampling_raster, xy_u))
    if (length(pres_cells) > 0L) {
      sampling_raster[pres_cells] <- NA
    }
    cell_id <- terra::cells(sampling_raster)
    if (length(cell_id) > n) {
      cell_id <- sample(x = cell_id, size = n)
    }
  }

  if (length(cell_id) < n) {
    warning(
      "There are fewer available cells for raster '",
      terra::time(sampling_raster), "' (", nrow(xy_pres),
      " presences) than the requested ", n,
      " pseudoabsences. Only ", length(cell_id), " will be returned.\n"
    )
  }

  pseudoabsences <- as.data.frame(terra::xyFromCell(sampling_raster, cell_id))
  names(pseudoabsences) <- coords
  pseudoabsences$class <- rep(class_label, nrow(pseudoabsences))
  pseudoabsences
}
