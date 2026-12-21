#' Convert an object created with `blockCV` to an `rsample` object
#'
#' This function converts objects created with `blockCV` to `rsample` objects
#' that can be used by `tidysdm`. BlockCV provides more sophisticated sampling
#' options than the `spatialsample` library. For example, it is possible to
#' stratify the sampling to ensure that presences and absences are evenly
#' distributed among the folds (see the example below).
#'
#' Note that objects of type `cv_spatial`, `cv_cluster`, `cv_nndm`,
#' `cv_buffer`, `cv_knndm` and `cv_group` are supported. `cv_nndm` and
#' `cv_buffer` are leave-one-out cross-validation methods, so the resulting
#' `rsample` object will have `n` splits, where `n` is the number of folds in
#' the original `blockCV` object (which can be very large!).
#'
#' @param x a object created with a `blockCV` function
#' @param data the `sf` object used to create `x`
#' @returns an `rsample` object
#' @export
#' @examplesIf rlang::is_installed("blockCV")
#' library(blockCV)
#' points <- read.csv(system.file("extdata/", "species.csv",
#'   package = "blockCV"
#' ))
#' pa_data <- sf::st_as_sf(points, coords = c("x", "y"), crs = 7845)
#' sb1 <- cv_spatial(
#'   x = pa_data,
#'   column = "occ", # the response column to balance the folds
#'   k = 5, # number of folds
#'   size = 350000, # size of the blocks in metres
#'   selection = "random", # random blocks-to-fold
#'   iteration = 10
#' )
#'
#' sb1_rsample <- blockcv2rsample(sb1, pa_data)
#' class(sb1_rsample)
#' autoplot(sb1_rsample)
blockcv2rsample <- function(x, data) {
  validate_blockcv_args(x, data)
  # Pass integer row indices to make_splits.list() so all splits share one
  # reference to `data` (O(n) memory instead of O(K * n) / O(n^2) for LOO)
  splits <- lapply(
    x$folds_list,
    function(this_fold) {
      rsample::make_splits(
        list(
          analysis = as.integer(this_fold[[1L]]),
          assessment = as.integer(this_fold[[2L]])
        ),
        data = data,
        class = "spatial_rsplit"
      )
    }
  )

  # Determine subclass based on the supported blockCV class
  supported_classes <- blockcv_supported_classes()
  subclass_type <- supported_classes[
    vapply(supported_classes, inherits, logical(1L), x = x)
  ][1L]

  # Put "blockcv2rsample" first: rsample::.get_split_args() looks up a function
  # named class(x)[1], and print.blockcv2rsample() prevents blockCV >= 4.0's
  # print.cv_* methods from intercepting converted rsets
  rsample::new_rset(splits,
    ids = paste0("Fold", seq_along(splits)),
    attrib = NULL,
    subclass = c("blockcv2rsample", subclass_type, "spatial_rset", "rset")
  )
}

#' @export
print.blockcv2rsample <- function(x, ...) {
  # Strip blockCV classes on a local copy so printing delegates to the rset/tbl
  # printer instead of blockCV's print.cv_* methods (blockCV >= 4.0)
  x_print <- x
  class(x_print) <- setdiff(
    class(x_print),
    c("blockcv2rsample", blockcv_supported_classes())
  )
  print(x_print, ...)
  invisible(x)
}

# Supported blockCV S3 classes
blockcv_supported_classes <- function() {
  c(
    "cv_spatial", "cv_cluster", "cv_nndm", "cv_buffer",
    "cv_knndm", "cv_group"
  )
}

# Shared validation for blockcv2rsample() and blockcv2initial_split()
validate_blockcv_args <- function(x, data) {
  if (!requireNamespace("blockCV", quietly = TRUE)) {
    stop(
      "to use this function, first install package 'blockCV' with\n",
      "install.packages('blockCV')"
    )
  }
  if (!inherits(x, blockcv_supported_classes())) {
    stop(
      "this function does not support this object type\n",
      "only objects of class cv_spatial, cv_cluster, cv_nndm, cv_buffer, ",
      "cv_knndm or cv_group are supported."
    )
  }
  if (inherits(data, "SpatialPointsDataFrame")) {
    stop(
      "data is a `SpatialPointsDataFrame`; this object type is deprecated\n",
      "convert your data to `sf` and rebuild your `blockCV` object with it"
    )
  }
}
