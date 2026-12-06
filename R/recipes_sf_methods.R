# Convert sf / sfc geometry columns into X/Y numeric columns (or NA_real_ when
# predicting on plain data.frames such as raster chunks) using fast base R
strip_sf_to_xy <- function(data) {
  if (inherits(data, "sf")) {
    geom_col <- attr(data, "sf_column")
    coords <- sf::st_coordinates(data[[geom_col]])
    data <- sf::st_drop_geometry(data)
    for (nm in colnames(coords)) {
      data[[nm]] <- coords[, nm]
    }
  } else {
    is_sfc <- vapply(data, inherits, logical(1), "sfc")
    if (any(is_sfc)) {
      geom_col <- which(is_sfc)[1L]
      coords <- sf::st_coordinates(data[[geom_col]])
      data[[geom_col]] <- NULL
      for (nm in colnames(coords)) {
        data[[nm]] <- coords[, nm]
      }
    }
  }
  # Add dummy X and Y if they are not already present
  if (!all(c("X", "Y") %in% names(data))) {
    data$X <- NA_real_
    data$Y <- NA_real_
  }
  data
}

#' @export
prep.spatial_recipe <- function(x, training = NULL,
                                fresh = FALSE,
                                verbose = FALSE,
                                retain = TRUE,
                                log_changes = FALSE,
                                strings_as_factors = TRUE,
                                ...) {
  if (!is.null(training)) {
    training <- strip_sf_to_xy(training)
  }
  # NextMethod() passes on the arguments as they were given by the user, with
  # the updated value of training. Passing arguments explicitly would add them
  # to the call rather than replacing those given by position (which would
  # then end up in the wrong argument), and would always pass
  # strings_as_factors, which is deprecated in prep.recipe()
  NextMethod()
}

#' @export
bake.spatial_recipe <- function(object, new_data, ..., composition = "tibble") {
  if (!is.null(new_data)) {
    new_data <- strip_sf_to_xy(new_data)
  }
  # NextMethod() passes on the arguments as they were given by the user, with
  # the updated value of new_data (see prep.spatial_recipe() for why we do not
  # pass arguments explicitly)
  NextMethod()
}
