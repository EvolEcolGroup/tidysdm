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

  # Build sparse spatial neighbour list via spatial index (O(N log N + E))
  # instead of allocating a dense N x N distance matrix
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
  if (n <= 1L) {
    return(vector("list", n))
  }

  # Spatial index query (returns pairs with dist <= dist_min)
  nb <- unclass(sf::st_is_within_distance(data, dist = dist_min))
  # Remove self-loops and, if temporal thinning, filter by < interval_min first
  if (!is.null(time_in_days)) {
    for (i in seq_len(n)) {
      v <- nb[[i]]
      if (length(v) > 0L) {
        v <- v[v != i]
        if (length(v) > 0L) {
          dt <- abs(time_in_days[v] - time_in_days[i])
          v <- v[!is.na(dt) & dt < interval_min]
        }
        nb[[i]] <- v
      }
    }
  } else {
    for (i in seq_len(n)) {
      v <- nb[[i]]
      if (length(v) > 0L) {
        nb[[i]] <- v[v != i]
      }
    }
  }

  # Enforce strict `< dist_min` on the sparse edge set E << N^2
  edge_i <- rep.int(seq_len(n), lengths(nb))
  edge_j <- unlist(nb, use.names = FALSE)
  upper <- edge_j > edge_i
  if (any(upper)) {
    ei <- edge_i[upper]
    ej <- edge_j[upper]
    d_ij <- sf::st_distance(data[ei, ], data[ej, ], by_element = TRUE)
    d_thresh <- dist_min
    if (inherits(d_ij, "units")) {
      units(d_thresh) <- units(d_ij)
    }
    bad <- is.na(d_ij) | d_ij >= d_thresh
    if (any(bad)) {
      keep_e <- !bad
      ei_k <- ei[keep_e]
      ej_k <- ej[keep_e]
      nb <- vector("list", n)
      if (length(ei_k) > 0L) {
        all_from <- c(ei_k, ej_k)
        all_to <- c(ej_k, ei_k)
        sp <- split(all_to, all_from)
        nb[as.integer(names(sp))] <- unname(sp)
      }
    }
  }
  nb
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
