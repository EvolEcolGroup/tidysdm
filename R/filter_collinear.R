#' Filter to retain only variables that have low collinearity
#'
#' This method finds a subset of variables that have low collinearity. It
#' provides three methods: `cor_caret`, a stepwise approach to remove variables
#' with a pairwise correlation above a given cutoff, choosing the variable with
#' the greatest mean correlation (based on the algorithm in
#' `caret::findCorrelation`); `vif_step`, a stepwise approach to remove
#' variables with an variance inflation factor above a given cutoff (based on
#' the algorithm in `usdm::vifstep`), and `vif_cor`, a stepwise approach that,
#' at each step, find the pair of variables with the highest correlation above
#' the cutoff and removes the one with the largest vif. such that all have a
#' correlation below a certain cutoff. There are methods for
#' [`terra::SpatRaster`], [`data.frame`] and [`matrix`]. For
#' [`terra::SpatRaster`] and `data.frame`, only numeric variables will be
#' considered.
#'
#' @details For `method = "cor_caret"`, note that `tidysdm` fixes a bug in
#'   `caret::findCorrelation()` (`exact = TRUE`): when comparing a correlated
#'   pair of variables `i` and `j`, `caret` compared the mean absolute
#'   correlation of row `i` against all rows except `j` (`x[-j, ]`) rather than
#'   against row `j` (`x[j, ]`). Because `tidysdm` compares row `i` directly
#'   against row `j`, the retained subset can occasionally differ from
#'   `caret::findCorrelation()`.
#'
#' @param x A [`terra::SpatRaster`] or `stars` object, a data.frame (with only
#'   numeric variables)
#' @param cutoff A numeric value used as a threshold to remove variables. For,
#'   "cor_caret" and "vif_cor", it is the pair-wise absolute correlation cutoff,
#'   which defaults to 0.7. For "vif_step", it is the variable inflation factor,
#'   which defaults to 10
#' @param verbose A boolean whether additional information should be provided on
#'   the screen
#' @param names a logical; should the column names be returned `TRUE` or the
#'   column index `FALSE`)?
#' @param to_keep A vector of variable names that we want to force in the set
#'   (note that the function will return an error if the correlation among any
#'   of those variables is higher than the cutoff).
#' @param method character. One of "cor_caret", "vif_cor" or "vif_step".
#' @param cor_type character. For methods that use correlation, which type of
#'   correlation: "pearson", "kendall", or "spearman". Defaults to "pearson"
#' @param max_cells positive integer. The maximum number of cells to be used. If
#'   this is smaller than ncell(x), a regular sample of x is used
#' @param ... additional arguments specific to a given object type
#' @returns A vector of names of columns that are below the correlation
#'   threshold (when \code{names = TRUE}), otherwise a vector of indices. Note
#'   that the indices are only for numeric variables (i.e. if factors are
#'   present, the indices do not take them into account).
#' @author for `cor_caret`: Original R code by Dong Li, modified by Max Kuhn and
#'   Andrea Manica; for `vif_step` and `vif_cor`, original algorithm by Babak
#'   Naimi, rewritten by Andrea Manica for `tidysdm`
#' @references Naimi, B., Hamm, N.A.S., Groen, T.A., Skidmore, A.K., and
#'   Toxopeus, A.G. 2014. Where is positional uncertainty a problem for species
#'   distribution modelling?, Ecography 37 (2): 191-203.
#' @examples
#' climate_present <- terra::readRDS(
#'   system.file("extdata/lacerta_climate_present_10m.rds", package = "tidysdm")
#' )
#' # variables to keep with pairwise correlations below 0.7
#' filter_collinear(climate_present, cutoff = 0.7, method = "cor_caret")
#' # variables to keep with a variance inflation factor below 5
#' filter_collinear(climate_present, cutoff = 5, method = "vif_step")
#' @export

filter_collinear <- function(x,
                             cutoff = NULL,
                             verbose = FALSE,
                             names = TRUE,
                             to_keep = NULL,
                             method = "cor_caret",
                             cor_type = "pearson",
                             max_cells = Inf,
                             ...) {
  UseMethod("filter_collinear", object = x)
}

#' @rdname filter_collinear
#' @export
filter_collinear.default <- function(x,
                                     cutoff = NULL,
                                     verbose = FALSE,
                                     names = TRUE,
                                     to_keep = NULL,
                                     method = "cor_caret",
                                     cor_type = "pearson",
                                     max_cells = Inf,
                                     ...) {
  stop("no method available for this object type")
}

#' @rdname filter_collinear
#' @param exhaustive boolean. Used only for [`terra::SpatRaster`] when
#'   downsampling to `max_cells`, if we require the `exhaustive` approach in
#'   [terra::spatSample()]. This is only needed for rasters that are very sparse
#'   and not too large, see the help page of [terra::spatSample()] for details.
#' @export
filter_collinear.stars <-
  function(x,
           cutoff = NULL,
           verbose = FALSE,
           names = TRUE,
           to_keep = NULL,
           method = "cor_caret",
           cor_type = "pearson",
           max_cells = Inf,
           exhaustive = FALSE,
           ...) {
    n <- prod(dim(x))
    # Avoid random-access full permutation when all cells are used
    if (max_cells >= n) {
      x_matrix <- do.call(cbind, lapply(x, as.vector))
    } else {
      ix <- sort.int(sample.int(n, max_cells))
      x_matrix <- do.call(
        cbind,
        lapply(x, function(arr) arr[ix])
      )
    }
    colnames(x_matrix) <- names(x)
    x_matrix <- x_matrix[stats::complete.cases(x_matrix), , drop = FALSE]

    # now dispatch to the matrix method
    filter_collinear(
      x_matrix,
      cutoff = cutoff,
      verbose = verbose,
      names = names,
      to_keep = to_keep,
      method = method,
      cor_type = cor_type,
      max_cells = max_cells
    )
  }


#' @rdname filter_collinear
#' @param exhaustive boolean. Used only for [`terra::SpatRaster`] when
#'   downsampling to `max_cells`, if we require the `exhaustive` approach in
#'   [terra::spatSample()]. This is only needed for rasters that are very sparse
#'   and not too large, see the help page of [terra::spatSample()] for details.
#' @export
filter_collinear.SpatRaster <-
  function(x,
           cutoff = NULL,
           verbose = FALSE,
           names = TRUE,
           to_keep = NULL,
           method = "cor_caret",
           cor_type = "pearson",
           max_cells = Inf,
           exhaustive = FALSE,
           ...) {
    # Stream exact Pearson correlation in chunks when using all cells so large
    # rasters do not have to be materialised as an N x p matrix in RAM
    if (
      max_cells >= terra::ncell(x) &&
        (method == "vif_step" || cor_type == "pearson")
    ) {
      var_names <- names(x)
      if (length(var_names) < 2L) {
        stop("at least 2 numeric variables are needed")
      }
      if (!is.null(to_keep) && !all(to_keep %in% var_names)) {
        stop("to_keep includes variables that are not present in x")
      }
      r_mat <- stream_raster_cor(x)
      return(filter_collinear_from_cor(
        r_mat = r_mat,
        cutoff = cutoff,
        verbose = verbose,
        names = names,
        to_keep = to_keep,
        method = method,
        cor_type = cor_type
      ))
    }

    # if raster is bigger than max_cells, then sample
    if (max_cells < terra::ncell(x)) {
      x_matrix <- terra::spatSample(x,
        size = max_cells,
        method = "random", na.rm = TRUE, as.df = FALSE,
        exhaustive = exhaustive
      )
    } else {
      x_matrix <- terra::values(x, mat = TRUE, na.rm = TRUE)
    }
    # now dispatch to the matrix method
    filter_collinear(
      x_matrix,
      cutoff = cutoff,
      verbose = verbose,
      names = names,
      to_keep = to_keep,
      method = method,
      cor_type = cor_type,
      max_cells = max_cells
    )
  }


#' @rdname filter_collinear
#' @export
filter_collinear.data.frame <-
  function(x,
           cutoff = NULL,
           verbose = FALSE,
           names = TRUE,
           to_keep = NULL,
           method = "cor_caret",
           cor_type = "pearson",
           max_cells = Inf,
           ...) {
    if (inherits(x, "sf")) {
      x <- sf::st_drop_geometry(x)
    }
    num_cols <- vapply(x, is.numeric, logical(1))
    x <- x[, num_cols, drop = FALSE]
    cc <- which(stats::complete.cases(x))
    # Downsample indices before copying rows into a matrix
    if (max_cells < length(cc)) {
      cc <- sample(cc, max_cells)
    }
    x_mat <- as.matrix(x[cc, , drop = FALSE])
    # now dispatch to the matrix method
    filter_collinear(
      x_mat,
      cutoff = cutoff,
      verbose = verbose,
      names = names,
      to_keep = to_keep,
      method = method,
      cor_type = cor_type,
      max_cells = max_cells
    )
  }


#' @rdname filter_collinear
#' @export
filter_collinear.matrix <- function(x,
                                    cutoff = NULL,
                                    verbose = FALSE,
                                    names = TRUE,
                                    to_keep = NULL,
                                    method = "cor_caret",
                                    cor_type = "pearson",
                                    max_cells = Inf,
                                    ...) {
  if (ncol(x) < 2) {
    stop("at least 2 numeric variables are needed")
  }

  # check that to_keep is valid
  if (!is.null(to_keep)) {
    if (!all(to_keep %in% colnames(x))) {
      stop("to_keep includes variables that are not present in x")
    }
  }

  # sample rows if needed
  if (max_cells < nrow(x)) {
    x <- x[sample.int(nrow(x), max_cells), , drop = FALSE]
  }

  # now dispatch to the correct method
  if (method == "cor_caret") {
    vars_kept <- filter_cor_caret(
      x,
      cutoff = cutoff,
      verbose = verbose,
      to_keep = to_keep,
      cor_type = cor_type
    )
  } else if (method == "vif_step") {
    vars_kept <- filter_vif_step(
      x,
      cutoff = cutoff,
      verbose = verbose,
      to_keep = to_keep
    )
  } else if (method == "vif_cor") {
    vars_kept <- filter_vif_cor(
      x,
      cutoff = cutoff,
      verbose = verbose,
      to_keep = to_keep,
      cor_type = cor_type
    )
  } else {
    stop(
      "the selected method is not valid: only options 'cor_caret', 'vif_step'",
      " and 'vif_cor' are accepted."
    )
  }
  format_collinear_out(vars_kept, colnames(x), names = names)
}

# Format kept/removed variables and attributes consistently
format_collinear_out <- function(vars_kept, var_names, names = TRUE) {
  vars_removed <- var_names[!var_names %in% vars_kept]
  attr(vars_kept, "to_remove") <- vars_removed
  if (!names) {
    vars_kept <- match(vars_kept, var_names)
    attr(vars_kept, "to_remove") <- match(vars_removed, var_names)
  }
  vars_kept
}

# Run collinearity filtering directly from a precomputed Pearson correlation
# matrix (used by streaming SpatRaster path)
filter_collinear_from_cor <- function(r_mat,
                                      cutoff = NULL,
                                      verbose = FALSE,
                                      names = TRUE,
                                      to_keep = NULL,
                                      method = "cor_caret",
                                      cor_type = "pearson") {
  if (method == "cor_caret") {
    vars_kept <- filter_cor_caret(
      cutoff = cutoff,
      verbose = verbose,
      to_keep = to_keep,
      cor_type = cor_type,
      r_mat = r_mat
    )
  } else if (method == "vif_step") {
    vars_kept <- filter_vif_step(
      cutoff = cutoff,
      verbose = verbose,
      to_keep = to_keep,
      r_mat = r_mat
    )
  } else if (method == "vif_cor") {
    vars_kept <- filter_vif_cor(
      cutoff = cutoff,
      verbose = verbose,
      to_keep = to_keep,
      cor_type = cor_type,
      r_mat = r_mat
    )
  } else {
    stop(
      "the selected method is not valid: only options 'cor_caret', 'vif_step'",
      " and 'vif_cor' are accepted."
    )
  }
  format_collinear_out(vars_kept, colnames(r_mat), names = names)
}

# Compute exact listwise-complete Pearson correlation matrix of a SpatRaster
# in chunks (O(chunk * p) RAM instead of materialising an N x p matrix)
stream_raster_cor <- function(x) {
  p <- terra::nlyr(x)
  bs <- terra::blocks(x)
  terra::readStart(x)
  on.exit(terra::readStop(x), add = TRUE)

  n_obs <- 0
  mu0 <- NULL
  sum_d <- numeric(p)
  cp <- matrix(0, nrow = p, ncol = p)

  for (i in seq_len(bs$n)) {
    vals <- terra::readValues(x, bs$row[i], bs$nrows[i], mat = TRUE)
    cc <- stats::complete.cases(vals)
    if (!any(cc)) {
      next
    }
    if (!all(cc)) {
      vals <- vals[cc, , drop = FALSE]
    }
    # Shift by the first non-empty block's column means to avoid catastrophic
    # cancellation on variables with large means and small variances
    if (is.null(mu0)) {
      mu0 <- colMeans(vals)
    }
    shifted <- sweep(vals, 2L, mu0, "-")
    n_obs <- n_obs + nrow(shifted)
    sum_d <- sum_d + colSums(shifted)
    cp <- cp + crossprod(shifted)
  }

  cov_mat <- (cp - tcrossprod(sum_d) / n_obs) / (n_obs - 1)
  sds <- sqrt(pmax(diag(cov_mat), 0))
  r_mat <- cov_mat / tcrossprod(sds)
  diag(r_mat) <- ifelse(sds > 0, 1, NA_real_)
  dimnames(r_mat) <- list(names(x), names(x))
  r_mat
}
