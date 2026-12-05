#' Simple Training/Test Set Splitting for spatial data
#'
#' `spatial_initial_split` creates a single binary split of the data into a
#' training set and testing set. All strategies from the package `spatialsample`
#' are available; a random split from that strategy will be used to generate the
#' initial split.
#' @param data A dataset (data.frame or tibble)
#' @param prop_test The (approximate) proportion of data to be used for testing
#'   (note that this differs from [rsample::initial_split()], where `prop` is
#'   the proportion of data used for training). This parameter is used to
#'   define the appropriate number of partitions for the selected `strategy`.
#'   For example, if `prop_test = 0.2`, then 5 partitions will be created and
#'   one of these will be used as the testing set (leaving 80% of the data for
#'   training). Set to `NULL` for leave-one-out crossvalidation.
#' @param strategy A sampling strategy from `spatialsample`
#' @param ... parameters to be passed to the `strategy` function (with the
#'   exception of `v` which is calculated internally based on `prop_test`)
#' @param prop Deprecated; use `prop_test` instead.
#' @returns An `rsplit` object that can be used with the [rsample::training] and
#'   [rsample::testing] functions to extract the data in each split.
#' @examples
#' set.seed(123)
#' block_initial <- spatial_initial_split(boston_canopy,
#'   prop_test = 1 / 5, spatial_block_cv
#' )
#' testing(block_initial)
#' training(block_initial)
#' @export


spatial_initial_split <- function(data,
                                  prop_test,
                                  strategy,
                                  ...,
                                  prop = lifecycle::deprecated()) {
  if (lifecycle::is_present(prop)) {
    lifecycle::deprecate_warn(
      "1.1.0",
      "spatial_initial_split(prop)",
      "spatial_initial_split(prop_test)"
    )
    raw_call_names <- names(sys.call())
    if (
      "prop_test" %in% raw_call_names ||
        (!missing(prop_test) && !missing(strategy))
    ) {
      rlang::abort("Please specify only one of `prop_test` or `prop`")
    }
    # handle legacy calls like spatial_initial_split(data, prop = 0.2, strategy)
    # where a positional `strategy` matched `prop_test`
    if (missing(strategy) && !missing(prop_test)) {
      strategy_name <- deparse(substitute(prop_test))
      strategy_fun <- tryCatch(prop_test, error = function(e) NULL)
    } else {
      strategy_name <- deparse(substitute(strategy))
      strategy_fun <- tryCatch(strategy, error = function(e) NULL)
    }
    prop_test <- prop
  } else {
    strategy_name <- deparse(substitute(strategy))
    strategy_fun <- tryCatch(strategy, error = function(e) NULL)
  }

  # check that strategy is a spatialsample function (we check the
  # environment of the function, so that it can also be given as
  # spatialsample::spatial_block_cv)
  is_spatialsample_fun <- is.function(strategy_fun) &&
    identical(environment(strategy_fun), asNamespace("spatialsample"))
  if (!is_spatialsample_fun) {
    stop(strategy_name, " is not a function in spatialsample")
  }

  if (is.null(prop_test)) {
    v <- NULL
  } else if (!is.numeric(prop_test) || prop_test >= 1 || prop_test <= 0) {
    rlang::abort("`prop_test` must be a number between 0 and 1")
  } else {
    v <- round(1 / prop_test, digits = 0)
  }

  # use the requested strategy to create a spatial rset
  initial_rset <- strategy_fun(data, v = v, ...)
  ## create an initial split from the one of the splits in the spatial set
  rsplit_initial <- rsample::get_rsplit(
    initial_rset,
    sample(nrow(initial_rset), 1)
  )
  ## assign it the correct classes
  class(rsplit_initial) <- c(
    "spatial_initial_split",
    "initial_split", class(rsplit_initial)
  )
  return(rsplit_initial)
}
