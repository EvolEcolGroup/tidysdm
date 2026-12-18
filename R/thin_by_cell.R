#' Thin point dataset to have 1 observation per raster cell
#'
#' This function thins a dataset so that only one observation per cell is
#' retained.
#'
#' Further thinning can be achieved by aggregating cells in the raster before
#' thinning, as achieved by setting `agg_fact` > 1 (aggregation works in a
#' manner equivalent to [terra::aggregate()]). Note that if `data` is an `sf`
#' object, the function will transform the coordinates to the same projection as
#' the `raster` (recommended); if `data` is a data.frame, it is up to the user
#' to ensure that the coordinates are in the correct units.
#'
#' @param data An [`sf::sf`] data frame, or a data frame with coordinate
#'   variables. These can be defined in `coords`, unless they have standard
#'   names (see details below).
#' @param raster A [`terra::SpatRaster`] or `stars` object that defined the grid
#' @param coords a vector of length two giving the names of the "x" and "y"
#'   coordinates, as found in `data`. If left to NULL, the function will try to
#'   guess the columns based on standard names `c("x", "y")`, `c("X","Y")`,
#'   `c("longitude", "latitude")`, or `c("lon", "lat")`
#' @param drop_na boolean on whether locations that are NA in the raster should
#'   be dropped.
#' @param agg_fact positive integer. Aggregation factor expressed as number of
#'   cells in each direction (horizontally and vertically). Or two integers
#'   (horizontal and vertical aggregation factor) or three integers (when also
#'   aggregating over layers). Defaults to NULL, which implies no aggregation
#'   (i.e. thinning is done on the grid of `raster`)
#' @returns An object of class [`sf::sf`] or [`data.frame`], the same as "data".
#' @examples
#' data(lacerta)
#' lacerta <- sf::st_as_sf(lacerta, coords = c("longitude", "latitude"))
#' sf::st_crs(lacerta) <- 4326
#' land_mask <- terra::readRDS(system.file("extdata/lacerta_land_mask.rds",
#'   package = "tidysdm"
#' ))
#' nrow(lacerta)
#' # keep one presence per cell of the raster
#' lacerta_cell <- thin_by_cell(lacerta, raster = land_mask)
#' nrow(lacerta_cell)
#' @export

thin_by_cell <- function(data, raster, coords = NULL, drop_na = TRUE,
                         agg_fact = NULL) {
  if (inherits(raster, "SpatRasterDataset")) {
    stop(
      "This function works on a SpatRaster for a given time point.\n",
      "For time series, which are represented by a SpatRasterDataset,\n",
      "use `thin_by_cell_time()`"
    )
  }
  if (inherits(raster, "stars")) {
    raster <- as(raster, "SpatRaster")
  }

  prep <- prep_thin_coords(data, raster, coords = coords)
  data <- prep$data
  xy <- prep$xy

  # Shuffle integer row indices instead of copying the full data frame
  ord <- sample.int(nrow(data))
  cell_ids <- terra::cellFromXY(raster, xy[ord, , drop = FALSE])
  cells_to_keep <- !duplicated(cell_ids)

  if (drop_na) {
    # Extract values only for the unique candidate cells instead of scanning
    # every cell of the raster with terra::cells(); keep in-bounds cells when
    # the raster defines geometry without stored values
    valid_idx <- which(cells_to_keep & !is.na(cell_ids))
    cells_to_keep[] <- FALSE
    if (length(valid_idx) > 0L) {
      if (!terra::hasValues(raster)) {
        cells_to_keep[valid_idx] <- TRUE
      } else {
        # raw (stored) values, as terra::cells() used before: a categorical
        # code missing from the category table is not NA
        vals <- terra::extract(raster, cell_ids[valid_idx], raw = TRUE)
        ok <- stats::complete.cases(vals)
        cells_to_keep[valid_idx[ok]] <- TRUE
      }
    }
  }

  ord_keep <- ord[cells_to_keep]
  if (!is.null(agg_fact) && length(ord_keep) > 0L) {
    # shuffle the kept points again before thinning on the aggregated grid,
    # so that results for a given seed are the same as in earlier versions
    ord_keep <- ord_keep[sample.int(length(ord_keep))]
    raster_agg <- terra::aggregate(terra::rast(raster[[1L]]), fact = agg_fact)
    cell_ids_agg <- terra::cellFromXY(
      raster_agg,
      xy[ord_keep, , drop = FALSE]
    )
    ord_keep <- ord_keep[!duplicated(cell_ids_agg)]
  }

  data_thin <- data[ord_keep, , drop = FALSE]
  if (prep$return_sf) {
    data_thin <- data_thin[, setdiff(names(data_thin), c("X", "Y")),
      drop = FALSE
    ]
  }
  data_thin
}

# Validate/transform sf coordinates once and return an N x 2 numeric matrix
prep_thin_coords <- function(data, raster, coords = NULL) {
  if (inherits(data, "sf")) {
    raster_crs <- sf::st_crs(terra::crs(raster))
    if (sf::st_crs(data) != raster_crs) {
      data <- sf::st_transform(data, raster_crs)
    } else {
      sf::st_crs(data) <- raster_crs
    }
    xy <- sf::st_coordinates(data)[, 1:2, drop = FALSE]
    if (all(c("X", "Y") %in% names(data))) {
      xy_mismatch <- anyNA(data$X) || anyNA(data$Y) ||
        !all(data$X == xy[, 1L]) || !all(data$Y == xy[, 2L])
      if (xy_mismatch) {
        check_free_names(data, c("X_original", "Y_original"))
        names(data)[names(data) == "X"] <- "X_original"
        names(data)[names(data) == "Y"] <- "Y_original"
        warning(
          "sf object contained 'X' and 'Y' coordinates that did not match ",
          "the sf point geometry.\n",
          "These have been moved to columns 'X_original' and 'Y_original' ",
          "and new X and Y columns\n",
          "have been added that match the sf point geometry."
        )
      }
    } else {
      # if we only have either X or Y, rename it to avoid conflicts later
      if ("X" %in% names(data)) {
        check_free_names(data, "X_original")
        names(data)[names(data) == "X"] <- "X_original"
      }
      if ("Y" %in% names(data)) {
        check_free_names(data, "Y_original")
        names(data)[names(data) == "Y"] <- "Y_original"
      }
    }
    if (!is.null(coords) && !all(c("X", "Y") %in% coords)) {
      warning(
        "The 'coords' argument is ignored when 'data' is an sf object, ",
        "as the coordinates are taken from the geometry."
      )
    }
    list(data = data, xy = xy, return_sf = TRUE)
  } else {
    coords <- check_coords_names(data, coords)
    xy <- cbind(data[[coords[1L]]], data[[coords[2L]]])
    list(data = data, xy = xy, return_sf = FALSE)
  }
}

# Stop if `data` already has a column with one of `new_names`, which renaming
# the coordinate columns X and Y would duplicate (and then drop)
check_free_names <- function(data, new_names) {
  taken <- intersect(new_names, names(data))
  if (length(taken) > 0L) {
    stop(
      "`data` already has ",
      paste0("'", taken, "'", collapse = " and "),
      ": rename it first, as columns 'X' and 'Y' are moved to ",
      "'X_original' and 'Y_original' to make way for the coordinates ",
      "of the geometry"
    )
  }
  invisible(NULL)
}
