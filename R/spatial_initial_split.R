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
#' @param strategy A sampling strategy from `spatialsample`, given either as a
#'   function (e.g. `spatial_block_cv` or `spatialsample::spatial_block_cv`) or
#'   as the name of that function (e.g. `"spatial_block_cv"`). A name is
#'   convenient when the strategy is chosen programmatically, for example from
#'   a configuration file.
#' @param ... parameters to be passed to the `strategy` function (with the
#'   exception of `v` which is calculated internally based on `prop_test`)
#' @param prop Deprecated; use `prop_test` instead.
#' @returns An `rsplit` object that can be used with the [rsample::training] and
#'   [rsample::testing] functions to extract the data in each split.
#' @examples
#' set.seed(123)
#' block_initial <- spatial_initial_split(boston_canopy,
#'   prop_test = 1 / 5, strategy = spatial_block_cv
#' )
#' testing(block_initial)
#' training(block_initial)
#'
#' # the strategy can also be given by name, e.g. from a configuration file
#' cfg <- list(prop_test = 1 / 5, strategy = "spatial_block_cv")
#' block_initial <- spatial_initial_split(boston_canopy,
#'   prop_test = cfg$prop_test, strategy = cfg$strategy
#' )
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
      strategy <- prop_test
    }
    prop_test <- prop
  }

  # the strategies are the functions exported by spatialsample that create a
  # spatial resampling set (their names start with "spatial_")
  strategy_names <- sort(grep("^spatial_",
    getNamespaceExports("spatialsample"),
    value = TRUE
  ))
  strategy_funs <- Filter(
    is.function,
    mget(strategy_names, envir = asNamespace("spatialsample"))
  )
  if (is.character(strategy)) {
    # a strategy given by name: match it and get the function
    strategy <- rlang::arg_match(strategy, names(strategy_funs))
    strategy_fun <- strategy_funs[[strategy]]
  } else if (!any(vapply(strategy_funs, identical, logical(1), y = strategy))) {
    # a function must be one of the strategies itself, however it was given
    # (bare name, with its namespace, or stored in a variable)
    rlang::abort(paste0(
      "`strategy` must be a spatialsample strategy (a function or its ",
      "name), one of: ", paste(names(strategy_funs), collapse = ", ")
    ))
  } else {
    strategy_fun <- strategy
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
