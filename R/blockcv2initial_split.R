#' Create an initial train/test split from a blockCV object
#'
#' Converts a `blockCV` object to an `rsample` object and randomly selects one
#' fold as the assessment (test) set, with the remaining folds used as the
#' analysis (training) set.
#'
#' @param x A blockCV object (classes `cv_spatial`, `cv_cluster`, `cv_nndm`,
#'   `cv_buffer`, `cv_knndm` and `cv_group` are supported).
#' @param data The sf object used to create `x`.
#'
#' @return An `rsplit` object that can be used with [rsample::training()] and
#'   [rsample::testing()].
#'
#' @export
#' @examplesIf rlang::is_installed("blockCV")
#' library(blockCV)
#' # import presence-absence species data
#' points <- read.csv(system.file("extdata/", "species.csv",
#'   package = "blockCV"
#' ))
#' # make an sf object from data.frame
#' pa_data <- sf::st_as_sf(points, coords = c("x", "y"), crs = 7845)
#' sb1 <- blockCV::cv_spatial(
#'   x = pa_data, column = "occ",
#'   k = 5, size = 350000
#' )
#'
#' split <- blockcv2initial_split(sb1, pa_data)
#' training(split)
#' testing(split)
blockcv2initial_split <- function(x, data) {
  validate_blockcv_args(x, data)

  # Randomly select one fold before building the rsplit (avoids constructing
  # all K or n folds only to discard K - 1)
  fold_idx <- sample.int(length(x$folds_list), 1L)
  this_fold <- x$folds_list[[fold_idx]]
  rsplit_initial <- rsample::make_splits(
    list(
      analysis = as.integer(this_fold[[1L]]),
      assessment = as.integer(this_fold[[2L]])
    ),
    data = data,
    class = "spatial_rsplit"
  )

  # Assign classes so rsample methods recognize it as an initial split
  class(rsplit_initial) <- c(
    "blockcv_initial_split",
    "spatial_initial_split",
    "initial_split",
    class(rsplit_initial)
  )

  rsplit_initial
}
