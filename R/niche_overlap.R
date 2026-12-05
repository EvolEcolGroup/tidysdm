#' Compute overlap metrics of the two niches
#'
#' This function computes overlap metrics between two rasters. It currently
#' implements Schoener's D and the inverse I of Hellinger's distance.
#'
#' Note that Hellinger's distance is normalised by dividing by square root of 2
#' (which is the correct asymptote for Hellinger's D), rather than the incorrect
#' 2 used originally in Warren et al (2008), based on the Erratum for that
#' paper.
#'
#' @param x a [terra::SpatRaster] with a single layer
#' @param y a [terra::SpatRaster] with a single layer
#' @param method a string (or vector of strings) taking values "Schoener" and
#'   "Hellinger"
#' @returns a list of overlap metrics, with slots *D* and *I* (depending on
#'   `method`)
#' @references Warren, D.L., Glor, R.E. & Turelli M. (2008) Environmental niche
#'   equivalency versus conservativism: quantitative approaches to niche
#'   evolution. Evolution 62: 2868-2883
#' @export
#'
niche_overlap <- function(x, y, method = c("Schoener", "Hellinger")) {
  if (inherits(x, "stars")) x <- as(x, "SpatRaster")
  if (inherits(y, "stars")) y <- as(y, "SpatRaster")

  if (any(terra::nlyr(x) != 1L, terra::nlyr(y) != 1L)) {
    stop("x and y are expected to each contain one layer")
  }
  terra::compareGeom(x, y)

  want_d <- "Schoener" %in% method
  want_i <- "Hellinger" %in% method
  res_list <- list()
  if (!want_d && !want_i) {
    return(res_list)
  }

  # Avoid creating 8 full-size intermediate SpatRasters: use a single vector
  # pass in memory, or a 2-pass chunked stream for disk-backed rasters
  if (terra::inMemory(x) && terra::inMemory(y)) {
    vx <- terra::values(x, mat = FALSE)
    vy <- terra::values(y, mat = FALSE)
    px <- vx / sum(vx, na.rm = TRUE)
    py <- vy / sum(vy, na.rm = TRUE)
    d_sum <- if (want_d) sum(abs(px - py), na.rm = TRUE) else 0
    h_sum <- if (want_i) sum((sqrt(px) - sqrt(py))^2, na.rm = TRUE) else 0
  } else {
    sx <- terra::global(x, "sum", na.rm = TRUE)[1L, 1L]
    sy <- terra::global(y, "sum", na.rm = TRUE)[1L, 1L]
    bs <- terra::blocks(x)
    terra::readStart(x)
    terra::readStart(y)
    on.exit(
      {
        terra::readStop(x)
        terra::readStop(y)
      },
      add = TRUE
    )
    d_sum <- 0
    h_sum <- 0
    for (i in seq_len(bs$n)) {
      px <- terra::readValues(x, bs$row[i], bs$nrows[i]) / sx
      py <- terra::readValues(y, bs$row[i], bs$nrows[i]) / sy
      if (want_d) {
        d_sum <- d_sum + sum(abs(px - py), na.rm = TRUE)
      }
      if (want_i) {
        h_sum <- h_sum + sum((sqrt(px) - sqrt(py))^2, na.rm = TRUE)
      }
    }
  }

  if (want_d) {
    res_list$D <- unname(1 - 0.5 * d_sum)
  }
  if (want_i) {
    # scaling in
    # https://onlinelibrary.wiley.com/doi/10.1111/j.1558-5646.2008.00482.x is
    # incorrect, as it uses 2 rather than sqrt(2) as the max value of H scaling
    # to 1 following
    # https://www.sciencedirect.com/science/article/pii/S2287884X18300153
    res_list$I <- unname(1 - sqrt(h_sum) / sqrt(2))
  }
  res_list
}
