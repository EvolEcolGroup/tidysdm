#' Clamp the predictors to match values in training set
#'
#' This function clamps the environmental variables in a [`terra::SpatRaster`]
#' or [`terra::SpatRasterDataset`] so that their minimum and maximum values do
#' not exceed the range in the training dataset.
#'
#' @param x a [`terra::SpatRaster`], `stars` or [`terra::SpatRasterDataset`] to
#'   clamp.
#' @param training the training dataset (a [`data.frame`] or a [`sf::sf`]
#'   object.
#' @param .col the column containing the presences (optional). If specified, it
#'   is excluded from the clamping.
#' @param use_na a boolean determining whether values outside the range of the
#'   training dataset are removed (set to NA). If FALSE (the default), values
#'   outside the training range are replaced with the extremes of the training
#'   range.
#' @param ... additional arguments specific to a given object type
#' @returns a [`terra::SpatRaster`] or [`terra::SpatRasterDataset`] clamped to
#'   the ranges in `training`
#' @examples
#' lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
#'   package = "tidysdm"
#' ))
#' climate_future <- terra::readRDS(
#'   system.file("extdata/lacerta_climate_future_10m.rds", package = "tidysdm")
#' )
#' # keep only the predictors in the raster
#' lacerta_train <- lacerta_thin %>%
#'   dplyr::select(dplyr::all_of(c("class", names(climate_future))))
#' climate_clamped <- clamp_predictors(climate_future,
#'   training = lacerta_train, .col = class
#' )
#' climate_clamped
#' @export
#' @keywords extrapolation

clamp_predictors <- function(x, training, .col, use_na) {
  UseMethod("clamp_predictors", object = x)
}

#' @rdname clamp_predictors
#' @export
clamp_predictors.default <- function(x, training, .col, use_na) {
  stop("no method available for this object type")
}

#' @rdname clamp_predictors
#' @export
clamp_predictors.stars <- function(x, ...) {
  x <- as(x, "SpatRaster")
  clamp_predictors(x, ...) %>%
    stars::st_as_stars(as_attributes = TRUE)
}

#' @rdname clamp_predictors
#' @export
clamp_predictors.SpatRaster <- function(x, training, .col, use_na = FALSE) {
  # remove the class column if it is present
  .col <- rlang::enquo(.col) %>%
    rlang::quo_get_expr() %>%
    rlang::as_string()
  if (.col != "") {
    training <- training %>% dplyr::select(-dplyr::one_of(.col))
  }

  # remove locations in training if they are present
  training <- training %>% sf::st_drop_geometry()
  # check that all variables are present in the raster
  if (!all(names(training) %in% names(x))) {
    stop(
      "`x` is missing the following variables (which are ",
      "present in `training`): ",
      paste(names(training)[!names(training) %in% names(x)], collapse = ", ")
    )
  }
  training <- stats::na.omit(training)
  # subset to the variables in training without coercing to a full matrix
  extremes <- vapply(training, range, numeric(2), na.rm = TRUE)
  # terra::clamp applies the limits by layer order, so we match them to the
  # layers of x by name (layers that are not in training are not clamped)
  lower <- rep(-Inf, terra::nlyr(x))
  upper <- rep(Inf, terra::nlyr(x))
  layer_index <- match(colnames(extremes), names(x))
  lower[layer_index] <- extremes[1, ]
  upper[layer_index] <- extremes[2, ]
  x <- terra::clamp(x,
    lower = lower,
    upper = upper,
    values = !use_na
  )
  return(x)
}

#' @rdname clamp_predictors
#' @export
clamp_predictors.SpatRasterDataset <- function(x,
                                               training,
                                               .col,
                                               use_na = FALSE) {
  # remove the class column if it is present
  .col <- rlang::enquo(.col) %>%
    rlang::quo_get_expr() %>%
    rlang::as_string()
  if (.col != "") {
    training <- training %>% dplyr::select(-dplyr::one_of(.col))
  }

  # remove locations in training if they are present
  training <- training %>% sf::st_drop_geometry()

  # check that all variables are present in the raster
  if (!all(names(training) %in% names(x))) {
    stop(
      "`x` is missing the following variables (which are ",
      "present in `training`): ",
      paste(names(training)[!names(training) %in% names(x)], collapse = ", ")
    )
  }
  training <- stats::na.omit(training)
  # subset to the variables in training without coercing to a full matrix
  extremes <- vapply(training, range, numeric(2), na.rm = TRUE)
  # hack to be able to change the datasets
  # without converting to a list, it doesn't seem possible
  dataset_names <- terra::varnames(x)
  x <- as.list(x)
  names(x) <- dataset_names
  # end of hack
  # only clamp the datasets that are present in training
  for (i_name in intersect(names(x), colnames(extremes))) {
    x[[i_name]] <- terra::clamp(x[[i_name]],
      lower = extremes[1, i_name],
      upper = extremes[2, i_name],
      values = !use_na
    )
  }
  x <- terra::sds(x)
  return(x)
}
