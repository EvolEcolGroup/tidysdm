#' Thin points dataset based on geographic distance
#'
#' This function thins a dataset so that only observations that have a distance
#' from each other greater than "dist_min" are retained.
#'
#' Distances are measured in the appropriate units for the projection used. In
#' case of raw latitude and longitude (e.g. as provided in a data.frame), the
#' crs is set to WGS84, and units are set to meters.
#'
#' This function is a modified version of the algorithm in `spThin`, adapted to
#' work on `sf` objects.
#'
#' @param data An [`sf::sf`] data frame, or a data frame with coordinate
#'   variables. These can be defined in `coords`, unless they have standard
#'   names (see details below).
#' @param coords A vector of length two giving the names of the "x" and "y"
#'   coordinates, as found in `data`. If left to NULL, the function will try to
#'   guess the columns based on standard names `c("x", "y")`, `c("X","Y")`,
#'   `c("longitude", "latitude")`, or `c("lon", "lat")`
#' @param dist_min Minimum distance between points (in units appropriate for the
#'   projection, or meters for lonlat data).
#' @param dist_method method to compute distance, either "euclidean" or
#'   "great_circle". Defaults to "great_circle", which is more accurate but
#'   takes slightly longer.
#' @returns An object of class [`sf::sf`] or [`data.frame`], the same as "data".
#' @examples
#' data(lacerta)
#' lacerta <- sf::st_as_sf(lacerta, coords = c("longitude", "latitude"))
#' sf::st_crs(lacerta) <- 4326
#' land_mask <- terra::readRDS(system.file("extdata/lacerta_land_mask.rds",
#'   package = "tidysdm"
#' ))
#' nrow(lacerta)
#' set.seed(123)
#' # keep presences at least 20 km apart
#' lacerta_dist <- thin_by_dist(lacerta, dist_min = km2m(20))
#' nrow(lacerta_dist)
#' @export
#' @importFrom rlang :=

# This code is an adaptation of spThin to work on sf objects

thin_by_dist <- function(data,
                         dist_min,
                         coords = NULL,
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

  # Build a sparse neighbour list (grid binning for planar points, spatial
  # index otherwise) instead of allocating a dense N x N distance matrix
  nb <- sparse_dist_neighbors(data, dist_min = dist_min)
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

# Build a sparse symmetric adjacency list of point indices strictly closer than
# dist_min (optionally further restricted by a temporal window in days)
sparse_dist_neighbors <- function(data,
                                  dist_min,
                                  time_in_days = NULL,
                                  interval_min = NULL) {
  n <- nrow(data)
  # no pair can be strictly closer than a zero (or negative) distance
  if (n <= 1L || as.numeric(dist_min) <= 0) {
    return(vector("list", n))
  }

  geom <- sf::st_geometry(data)
  # Points with planar coordinates (projected or missing crs) are paired on a
  # grid in O(N + E); other data (lonlat, non-point geometries, or a dist_min
  # with units) go through the sf spatial index
  planar_points <- !isTRUE(sf::st_is_longlat(geom)) &&
    !inherits(dist_min, "units") &&
    all(sf::st_geometry_type(geom) == "POINT") &&
    !any(sf::st_is_empty(geom))
  pairs <- if (planar_points) {
    planar_pairs_within(sf::st_coordinates(geom), dist_min = dist_min)
  } else {
    sf_pairs_within(geom, dist_min = dist_min)
  }
  ei <- pairs$i
  ej <- pairs$j

  # For temporal thinning, keep only pairs closer than interval_min in time
  if (!is.null(time_in_days)) {
    dt <- abs(time_in_days[ei] - time_in_days[ej])
    close_in_time <- !is.na(dt) & dt < interval_min
    ei <- ei[close_in_time]
    ej <- ej[close_in_time]
  }

  # Symmetric adjacency list, one (possibly empty) element per point
  nb <- vector("list", n)
  if (length(ei) > 0L) {
    nb <- unname(split(c(ej, ei), factor(c(ei, ej), levels = seq_len(n))))
  }
  nb
}

# Pairs of points (i < j) strictly closer than dist_min, using the sf spatial
# index; distances follow sf::st_distance() (great circle with s2 for lonlat)
sf_pairs_within <- function(geom, dist_min) {
  # sf::st_distance() ignores the precision of the geometry, but the GEOS
  # predicate below rounds coordinates to it: use full precision, so that the
  # candidates include every pair closer than dist_min
  sf::st_precision(geom) <- 0
  # Spatial index query (returns pairs with dist <= dist_min, both directions)
  nb <- unclass(sf::st_is_within_distance(geom, dist = dist_min))
  ei <- rep.int(seq_along(nb), lengths(nb))
  ej <- unlist(nb, use.names = FALSE)
  # keep each unordered pair once (this also drops self-pairs)
  upper <- ej > ei
  ei <- ei[upper]
  ej <- ej[upper]
  if (length(ei) == 0L) {
    return(list(i = ei, j = ej))
  }

  # Enforce the strict `< dist_min` of the original algorithm. For lonlat
  # points with s2, a haversine distance on the same sphere as s2 agrees with
  # sf::st_distance() to ~1e-14 (relative), so only pairs within 1e-9 of
  # dist_min need the (slower) exact sf::st_distance()
  use_haversine <- isTRUE(sf::st_is_longlat(geom)) && sf::sf_use_s2() &&
    !inherits(dist_min, "units") && dist_min < 5e6 &&
    all(sf::st_geometry_type(geom) == "POINT")
  if (use_haversine) {
    xy <- sf::st_coordinates(geom)
    d_ij <- haversine_dist(
      xy[ei, 1L], xy[ei, 2L], xy[ej, 1L], xy[ej, 2L]
    )
    keep <- d_ij < dist_min
    near <- abs(d_ij - dist_min) <= 1e-9 * dist_min
    if (any(near)) {
      d_near <- sf::st_distance(geom[ei[near]], geom[ej[near]],
        by_element = TRUE
      )
      keep[near] <- !is.na(d_near) & as.numeric(d_near) < dist_min
    }
  } else {
    d_ij <- sf::st_distance(geom[ei], geom[ej], by_element = TRUE)
    d_thresh <- dist_min
    if (inherits(d_ij, "units")) {
      units(d_thresh) <- units(d_ij)
    }
    keep <- !is.na(d_ij) & d_ij < d_thresh
  }
  list(i = ei[keep], j = ej[keep])
}

# Great circle distance (in metres) on the sphere used by s2 and sf
haversine_dist <- function(lon1, lat1, lon2, lat2, radius = 6371010) {
  to_rad <- pi / 180
  h <- sin((lat2 - lat1) * to_rad / 2)^2 +
    cos(lat1 * to_rad) * cos(lat2 * to_rad) * sin((lon2 - lon1) * to_rad / 2)^2
  2 * radius * asin(pmin(1, sqrt(h)))
}

# Pairs of planar points (i < j) strictly closer than dist_min (Euclidean
# distance computed as GEOS does for sf::st_distance()). Points are binned on
# a grid of cells of side dist_min, so that only points in the same or in
# adjacent cells are compared: O(N + candidate pairs) instead of O(N^2)
planar_pairs_within <- function(xy, dist_min) {
  n <- nrow(xy)
  # cells slightly larger than dist_min, so that rounding in the binning can
  # never put two points closer than dist_min more than one cell apart; the
  # margin covers the rounding of the divisions, which grows with the size of
  # the coordinates relative to dist_min
  q_max <- max(abs(xy)) / dist_min
  cell_size <- dist_min * (1 + 1e-9 + 4 * .Machine$double.eps * q_max)
  cx <- compact_bins(floor(xy[, 1L] / cell_size))
  cy <- compact_bins(floor(xy[, 2L] / cell_size))
  # one key per cell; two empty guard rows per grid column ensure that the
  # neighbours of a cell (cy - 1, cy + 1) never wrap onto another column.
  # With compact bins (at most 2 * n per axis) keys stay exact integers
  n_rows <- max(cy) + 3
  key <- cx * n_rows + cy

  # sort points by cell, and find the start and size of each occupied cell
  ord <- order(key)
  key_s <- key[ord]
  cell_start <- which(c(TRUE, key_s[-1L] != key_s[-n]))
  cell_key <- key_s[cell_start]
  cell_n <- diff(c(cell_start, n + 1L))

  # half of the 3 x 3 neighbourhood, so that each pair of cells is visited
  # once: the same cell, then (cx, cy + 1), (cx + 1, cy - 1), (cx + 1, cy) and
  # (cx + 1, cy + 1)
  offsets <- c(0, 1, n_rows - 1, n_rows, n_rows + 1)
  pairs_i <- vector("list", length(offsets))
  pairs_j <- vector("list", length(offsets))
  for (k in seq_along(offsets)) {
    cell_a <- seq_along(cell_key)
    cell_b <- if (offsets[k] == 0) {
      cell_a
    } else {
      match(cell_key + offsets[k], cell_key)
    }
    occupied <- !is.na(cell_b)
    cell_a <- cell_a[occupied]
    cell_b <- cell_b[occupied]
    if (length(cell_a) == 0L) {
      next
    }
    # all combinations of the points of cell_a with those of cell_b
    n_b <- cell_n[cell_b]
    n_comb <- cell_n[cell_a] * n_b
    comb_id <- rep.int(seq_along(cell_a), n_comb)
    pos <- sequence(n_comb) - 1L
    pos_a <- pos %/% n_b[comb_id]
    pos_b <- pos %% n_b[comb_id]
    if (offsets[k] == 0) {
      # within a cell, keep each pair of distinct points once
      once <- pos_a < pos_b
      comb_id <- comb_id[once]
      pos_a <- pos_a[once]
      pos_b <- pos_b[once]
    }
    i <- ord[cell_start[cell_a][comb_id] + pos_a]
    j <- ord[cell_start[cell_b][comb_id] + pos_b]
    dx <- xy[i, 1L] - xy[j, 1L]
    dy <- xy[i, 2L] - xy[j, 2L]
    close <- sqrt(dx * dx + dy * dy) < dist_min
    pairs_i[[k]] <- i[close]
    pairs_j[[k]] <- j[close]
  }
  i <- unlist(pairs_i, use.names = FALSE)
  j <- unlist(pairs_j, use.names = FALSE)
  if (length(i) == 0L) {
    return(list(i = integer(0), j = integer(0)))
  }
  # report each pair as (smaller index, larger index), as sf_pairs_within()
  list(i = pmin(i, j), j = pmax(i, j))
}

# Renumber the occupied bins of one axis from 0, turning gaps of two or more
# bins into gaps of exactly two: neighbouring bins stay neighbours, the others
# stay apart, and the numbers stay small whatever the extent of the points
# relative to the bin size (so that the cell keys above remain exact)
compact_bins <- function(bins) {
  u <- sort(unique(bins))
  u_compact <- cumsum(c(0, pmin(diff(u), 2)))
  u_compact[match(bins, u)]
}

# Greedy spThin-style thinning over a sparse adjacency list (O(E) edge updates)
thin_sparse_graph <- function(nb) {
  n <- length(nb)
  if (n <= 1L) {
    return(rep(TRUE, n))
  }
  deg <- lengths(nb)
  active <- rep(TRUE, n)
  n_keep <- n
  pool <- which(deg > 0L)

  while (n_keep > 1L && length(pool) > 0L) {
    pool <- pool[deg[pool] > 0L]
    if (length(pool) == 0L) {
      break
    }
    max_deg <- max(deg[pool])
    candidates <- pool[deg[pool] == max_deg]
    rm_idx <- if (length(candidates) > 1L) {
      sample(candidates, 1L)
    } else {
      candidates
    }
    nbrs <- nb[[rm_idx]]
    nbrs <- nbrs[active[nbrs]]
    deg[nbrs] <- deg[nbrs] - 1L
    deg[rm_idx] <- 0L
    active[rm_idx] <- FALSE
    n_keep <- n_keep - 1L
  }
  active
}
