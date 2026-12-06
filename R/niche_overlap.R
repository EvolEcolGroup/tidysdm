#' Compute overlap metrics of the two niches
#'
#' This function computes overlap metrics between two rasters: Schoener's D
#' and Warren's I (based on the Hellinger distance).
#'
#' @details
#' The values of each raster are scaled to sum to 1, giving \eqn{p_x} and
#' \eqn{p_y} in each cell; cells with missing values are ignored.
#' - `"Schoener"`: Schoener's D,
#'   \eqn{1 - \frac{1}{2} \sum |p_x - p_y|}{1 - sum(|p_x - p_y|) / 2}
#'   (Schoener 1968; Warren et al. 2008), from 0 (no overlap) to 1 (identical
#'   niches).
#' - `"Hellinger"`: Warren's I, \eqn{1 - H^2 / 2}, with
#'   \eqn{H = \sqrt{\sum (\sqrt{p_x} - \sqrt{p_y})^2}}{H = sqrt(sum((sqrt(p_x)
#'   - sqrt(p_y))^2))} (the Hellinger distance as defined by Warren et al.
#'   2008, from 0 to \eqn{\sqrt{2}}{sqrt(2)}), from 0 (no overlap) to 1
#'   (identical niches). When `x` and `y` have values in the same cells, I
#'   equals \eqn{\sum \sqrt{p_x p_y}}{sum(sqrt(p_x p_y))}.
#'
#' The formula of I published by Warren et al. (2008) was incorrect: it gave
#' \eqn{I = 1 - H / 2}, which ranges from
#' \eqn{1 - 1 / \sqrt{2}}{1 - 1 / sqrt(2)} (about 0.29) to 1. The corrected
#' formula, \eqn{I = 1 - H^2 / 2} (Warren 2010; Rödder and Engler 2011), is
#' the one used here and in ENMTools, `dismo` and `ecospat`. Versions of
#' `tidysdm` up to 1.0.4 computed \eqn{1 - H / \sqrt{2}}{1 - H / sqrt(2)}
#' instead, which also ranges from 0 to 1 but gives different values (0.5
#' where I is 0.75); those values are
#' \eqn{1 - \sqrt{1 - I}}{1 - sqrt(1 - I)}.
#'
#' @param x a [terra::SpatRaster] with a single layer
#' @param y a [terra::SpatRaster] with a single layer
#' @param method a string (or vector of strings) taking values "Schoener" (for
#'   D) and "Hellinger" (for I)
#' @returns a list of overlap metrics, with slots *D* and *I* (depending on
#'   `method`)
#' @references Rödder, D. & Engler, J.O. (2011) Quantitative metrics of
#'   overlaps in Grinnellian niches: advances and possible drawbacks. Global
#'   Ecology and Biogeography 20: 915-927.
#'   \doi{10.1111/j.1466-8238.2011.00659.x}
#'
#'   Schoener, T.W. (1968) The Anolis lizards of Bimini: resource partitioning
#'   in a complex fauna. Ecology 49: 704-726. \doi{10.2307/1935534}
#'
#'   Warren, D.L., Glor, R.E. & Turelli M. (2008) Environmental niche
#'   equivalency versus conservativism: quantitative approaches to niche
#'   evolution. Evolution 62: 2868-2883.
#'   \doi{10.1111/j.1558-5646.2008.00482.x}
#'
#'   Warren, D.L. (2010) Error in I metric (but don't panic!). ENMTools blog, 7
#'   September 2010. \url{https://enmtools.blogspot.com/2010/09/}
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
    # Warren's I as corrected by Warren (2010): 1 - H^2 / 2, where h_sum is
    # H^2; the formula printed in Warren et al. (2008), 1 - H / 2, was wrong
    res_list$I <- unname(1 - 0.5 * h_sum)
  }
  res_list
}
