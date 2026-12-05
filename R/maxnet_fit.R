#' Wrapper to fit maxnet models with formulae
#'
#' This function is a wrapper around [maxnet::maxnet], which takes a formula
#' with data as well exposing parameters for normalisation in a manner
#' compatible with `parsnip`. Users are unlikely to use this function directly.
#' For the `parsnip` model specification for MaxEnt, see [maxent()].
#'
#' The response needs to be a factor with the class representing presences as
#' the reference level of the factor (as expected by other classification
#' models). A good guide to how options of a Maxent model work can be found in
#' https://onlinelibrary.wiley.com/doi/full/10.1111/j.1600-0587.2013.07872.x
#'
#' @param formula a formula defining the outcome and the predictors
#' @param data a data.frame with the outcomes and predictors
#' @param regmult numeric, a constant to adjust regularization
#' @param regfun function, computes regularization constant for each feature
#' @param addsamplestobackground logical, if TRUE then add to the background any
#'   presence sample that is not already there
#' @param classes character, continuous feature classes desired, either
#'   "default" or any subset of "lqpht" (for example, "lh")
#' @param ... additional arguments passed to [maxnet::maxnet()].
#' @returns Maxnet returns an object of class \code{maxnet}, which is a list
#'   consisting of a glmnet model with the following elements added:
#' \describe{
#'  \item{betas}{ nonzero coefficients of the fitted model }
#'  \item{alpha}{ constant offset making the exponential model sum to one
#'   over the background data }
#'  \item{entropy}{ entropy of the exponential model }
#'  \item{penalty.factor}{ the regularization constants used for each feature }
#'  \item{featuremins}{ minimum of each feature, to be used for clamping }
#'  \item{featuremaxs}{ maximum of each feature, to be used for clamping }
#'  \item{varmin}{ minimum of each predictor, to be used for clamping }
#'  \item{varmax}{ maximum of each predictor, to be used for clamping }
#'  \item{samplemeans}{ mean of each predictor over samples (majority for
#'  factors) }
#'  \item{levels}{ levels of each predictor that is a factor }
#' }
#' @examples
#' # we repeat the example in the `maxnet` package
#' data("bradypus", package = "maxnet")
#' bradypus_tb <- tibble::as_tibble(bradypus) %>%
#'   dplyr::mutate(presence = relevel(
#'     factor(
#'       dplyr::recode_values(presence, 1 ~ "presence", 0 ~ "absence")
#'     ),
#'     ref = "presence"
#'   ))
#' mod <- maxnet_fit(presence ~ ., data = bradypus_tb, classes = "lq")
#' plot(mod, "tmp6190_ann")
#' @keywords internal
#' @export

maxnet_fit <- function(formula, data, regmult = 1.0, classes = "default",
                       regfun = maxnet::maxnet.default.regularization,
                       addsamplestobackground = TRUE, ...) {
  # Parse terms once and extract response and predictors
  tt <- stats::terms(formula, data = data)
  response <- data[[form_resp(tt)]]
  response <- as.integer(as.integer(response) == 1L)
  predictors <- data[, rsample::form_pred(tt), drop = FALSE]
  # if predictors is an sf object, convert to data.frame by dropping geometry
  if (inherits(predictors, "sf")) {
    predictors <- sf::st_drop_geometry(predictors)
  }

  # Build maxnet formula on the original presence/background data (matching
  # maxnet::maxnet's evaluation order when f is passed explicitly)
  f <- maxnet::maxnet.formula(
    p = response,
    data = predictors,
    classes = classes
  )

  # Fast O(n) replacement for maxnet::maxnet()'s O(n_pres * n_bg) nested apply
  # loop when addsamplestobackground = TRUE
  if (isTRUE(addsamplestobackground) && !anyNA(predictors)) {
    is_pres <- response == 1L
    if (any(is_pres) && any(!is_pres)) {
      # Format each column into an exact string key (hex for doubles) so row
      # membership against background matches identical() in O(n)
      col_keys <- lapply(predictors, function(col) {
        if (is.double(col)) {
          sprintf("%a", col)
        } else {
          as.character(col)
        }
      })
      row_keys <- if (length(col_keys) == 1L) {
        col_keys[[1L]]
      } else {
        do.call(paste, c(col_keys, list(sep = "\r")))
      }
      to_add <- !(row_keys[is_pres] %in% row_keys[!is_pres])
      if (any(to_add)) {
        pres_rows <- which(is_pres)[to_add]
        predictors <- rbind(predictors, predictors[pres_rows, , drop = FALSE])
        response <- c(response, rep.int(0L, length(pres_rows)))
      }
    }
    addsamplestobackground <- FALSE
  }

  maxnet::maxnet(
    p = response,
    data = predictors,
    f = f,
    regmult = regmult,
    regfun = regfun,
    addsamplestobackground = addsamplestobackground,
    ...
  )
}


#' Wrapper to predict maxnet models
#'
#' This function is a wrapper around the `predict` method for [maxnet::maxnet],
#' making the function compatible with
#' `parsnip`. Users are unlikely to use this function directly.  For the
#'  `parsnip` model specification for MaxEnt, see [maxent()].
#'
#' @param object the [maxnet::maxnet] object
#' @param newdata the dataframe of new data
#' @param type either "prob" or "class"
#' @param maxnet_type the transformation used for the prediction
#' @param clamp logical, defining whether clamping to observed ranges should
#'  be used
#' @returns a tibble of predictions
#' @export
#' @keywords internal
maxnet_predict <- function(object, newdata, type = c("class", "prob"),
                           maxnet_type = c(
                             "cloglog", "link", "exponential",
                             "logistic"
                           ),
                           clamp = TRUE) {
  type <- match.arg(type)
  maxnet_type <- match.arg(maxnet_type)

  prob_vect <- stats::predict(object,
    newdata = as.data.frame(newdata),
    type = maxnet_type, clamp = clamp
  )
  if (type == "class") {
    class_vect <- rep(0, length(prob_vect))
    class_vect[prob_vect >= 0.5] <- 1
    return(class_vect)
  } else {
    return(prob_vect)
  }
}
