#' Make predictions for a whole raster
#'
#' This function allows to use a raster as data to make predictions from a
#' variety of `tidymodels` objects, such as [`simple_ensemble`] or
#' `stacks::stacks`
#' @param object the `tidymodels` object of interest
#' @param raster the [`terra::SpatRaster`] or `stars` with the input data. It
#'   has to include levels with the same names as the variables used in `object`
#' @param filename the name of the output file raster file; this is only needed
#'   to save large rasters, and can be left blank for rasters that can be kept
#'   in memory. The file has the layer names, categories and time of the
#'   returned raster.
#' @param n positive integer indicating how many copies the data may be in
#'   memory at any point in time (it defaults to 4). This is used to determine
#'   whether rasters can be processed in one go, or in chunks. If you get an out
#'   of memory error, increase `n`. See [terra::writeStart()] for more details.
#' @param type,fun,class_fun,metric_thresh,class_thresh,members,by_repeat
#'   arguments passed to [predict.simple_ensemble()] or
#'   [predict.repeat_ensemble()].
#' @param ... parameters to be passed to the standard `predict()` function for
#'   the appropriate object type (e.g. `metric_thresh`, `class_thresh` or
#'   `fun`). See the documentation of the relevant `predict()` method for
#'   possible parameters (e.g. [predict.simple_ensemble()]).
#' @returns a [`terra::SpatRaster`] (or `stars` if that is the input) with the
#'   predictions
#' @examplesIf rlang::is_installed("ranger")
#' climate_future <- terra::readRDS(
#'   system.file("extdata/lacerta_climate_future_10m.rds", package = "tidysdm")
#' )
#' pred_future <- predict_raster(lacerta_ensemble, climate_future)
#' pred_future
#' # binary predictions, with a threshold chosen to maximise TSS
#' lacerta_ensemble <- calib_class_thresh(lacerta_ensemble,
#'   class_thresh = "tss_max", metric_thresh = c("boyce_cont", 0.7)
#' )
#' predict_raster(lacerta_ensemble, climate_future,
#'   type = "class", class_thresh = "tss_max",
#'   metric_thresh = c("boyce_cont", 0.7)
#' )
#' @export
#' @keywords predict
#'
predict_raster <- function(object, raster, ...) {
  UseMethod("predict_raster", object)
}


#' @rdname predict_raster
#' @export
predict_raster.default <- function(object, raster, filename = "", n = 4,
                                   ...) {
  if (inherits(raster, "stars")) {
    is_stars <- TRUE
    raster <- as(raster, "SpatRaster")
  } else {
    is_stars <- FALSE
  }

  # Figure out output layer names and factor levels from 5 random non-NA cells
  rast_sub_values <- terra::spatSample(raster,
    size = 5,
    na.rm = TRUE,
    replace = FALSE,
    method = "random"
  )

  if (nrow(rast_sub_values) == 0L) {
    stop("We could not find any non-NA value in the raster")
  }

  pred <- stats::predict(object, rast_sub_values, ...)
  layer_names <- names(pred)
  factor_levels <- lapply(pred, function(col) {
    if (is.factor(col)) {
      levels(col)
    } else if (is.character(col)) {
      levels(factor(col))
    } else {
      NULL
    }
  })
  rm(pred)

  pred_raster_core(
    raster = raster,
    is_stars = is_stars,
    filename = filename,
    n = n,
    pred_fun = function(df) stats::predict(object, df, ...),
    layer_names = layer_names,
    factor_levels = factor_levels
  )
}

#' @rdname predict_raster
#' @export
predict_raster.simple_ensemble <- function(object, raster, filename = "", n = 4,
                                           type = "prob",
                                           fun = "mean",
                                           metric_thresh = NULL,
                                           class_thresh = NULL,
                                           members = FALSE,
                                           ...) {
  if (inherits(raster, "stars")) {
    is_stars <- TRUE
    raster <- as(raster, "SpatRaster")
  } else {
    is_stars <- FALSE
  }

  # Hoist validation, metric pruning, weights, and calibration lookup once
  plan <- prep_simple_pred(
    object = object,
    type = type,
    fun = fun,
    metric_thresh = metric_thresh,
    class_thresh = class_thresh,
    members = members
  )

  layer_names <- character(0)
  factor_levels <- list()
  if (plan$have_fun) {
    layer_names <- c(layer_names, plan$fun)
    lvl <- if (plan$type == "class") plan$class_levels else NULL
    factor_levels <- c(factor_levels, rep(list(lvl), length(plan$fun)))
  }
  if (plan$members) {
    lvl1 <- levels(
      workflows::extract_mold(plan$active_wfs[[1L]])$outcomes[[1L]]
    )[1L]
    mem_names <- make.names(
      paste(plan$wflow_ids, paste0(".pred_", lvl1), sep = "."),
      unique = TRUE
    )
    layer_names <- c(layer_names, mem_names)
    factor_levels <- c(factor_levels, rep(list(NULL), length(mem_names)))
  }

  pred_raster_core(
    raster = raster,
    is_stars = is_stars,
    filename = filename,
    n = n,
    pred_fun = function(df) run_simple_pred(plan, new_data = df),
    layer_names = layer_names,
    factor_levels = factor_levels
  )
}

#' @rdname predict_raster
#' @export
predict_raster.repeat_ensemble <- function(object, raster, filename = "", n = 4,
                                           type = "prob",
                                           fun = "mean",
                                           class_fun = c("majority", "prop"),
                                           metric_thresh = NULL,
                                           class_thresh = NULL,
                                           by_repeat = FALSE,
                                           ...) {
  if (inherits(raster, "stars")) {
    is_stars <- TRUE
    raster <- as(raster, "SpatRaster")
  } else {
    is_stars <- FALSE
  }

  # Hoist repeat splitting, metric pruning, calibration lookup, and warnings
  plan <- prep_repeat_pred(
    object = object,
    type = type,
    fun = fun,
    class_fun = class_fun,
    metric_thresh = metric_thresh,
    class_thresh = class_thresh,
    by_repeat = by_repeat
  )

  if (plan$by_repeat || ("none" %in% plan$fun)) {
    layer_names <- character(0)
    factor_levels <- list()
    lvl1 <- levels(
      workflows::extract_mold(
        plan$rep_plans[[1L]]$active_wfs[[1L]]
      )$outcomes[[1L]]
    )[1L]
    for (k in seq_along(plan$rep_plans)) {
      rp <- plan$rep_plans[[k]]
      prefix <- plan$valid_ids[k]
      if (rp$have_fun) {
        layer_names <- c(layer_names, paste(prefix, rp$fun, sep = "."))
        lvl <- if (rp$type == "class") rp$class_levels else NULL
        factor_levels <- c(factor_levels, rep(list(lvl), length(rp$fun)))
      }
      if (rp$members) {
        mem_names <- make.names(
          paste(rp$wflow_ids, paste0(".pred_", lvl1), sep = "."),
          unique = TRUE
        )
        layer_names <- c(layer_names, paste(prefix, mem_names, sep = "."))
        factor_levels <- c(factor_levels, rep(list(NULL), length(mem_names)))
      }
    }
  } else if (plan$type == "prob") {
    layer_names <- plan$fun
    factor_levels <- rep(list(NULL), length(plan$fun))
  } else {
    layer_names <- paste(plan$fun, plan$class_fun, sep = ".")
    lvl <- if (plan$class_fun == "majority") plan$class_levels else NULL
    factor_levels <- rep(list(lvl), length(plan$fun))
  }

  pred_raster_core(
    raster = raster,
    is_stars = is_stars,
    filename = filename,
    n = n,
    pred_fun = function(df) run_repeat_pred(plan, new_data = df),
    layer_names = layer_names,
    factor_levels = factor_levels
  )
}

# Shared chunked raster prediction loop avoiding dplyr mutate/filter overhead,
# extraneous `row` columns, and redundant matrix <-> data.frame copies
pred_raster_core <- function(raster, is_stars, filename, n, pred_fun,
                             layer_names, factor_levels) {
  n_layers_out <- length(layer_names)
  has_factors <- any(terra::is.factor(raster))

  terra::readStart(raster)
  on.exit(terra::readStop(raster), add = TRUE)

  pred_raster <- terra::rast(raster, nlyr = n_layers_out)
  # set the categories of the given layers in place: `levels(pred_raster[[i]])
  # <-` builds a new raster from the layers, which is no longer open for
  # writing when there is more than one layer
  set_pred_cats <- function(layers) {
    for (i in layers) {
      lvls <- factor_levels[[i]]
      # no levels yet (e.g. only NA in the sampled cells): terra cannot write
      # an empty category table
      if (length(lvls) > 0L) {
        terra::set.cats(pred_raster,
          layer = i,
          value = data.frame(id = seq_along(lvls), class = lvls)
        )
      }
    }
  }
  # the names of the output layers (`binary_` for classes)
  out_names <- layer_names
  if (!is.null(factor_levels[[1L]])) {
    out_names <- paste0("binary_", out_names)
  }
  # set categories, names and time before writeStart(), which creates the
  # file: set later, they reach the returned raster but not the file
  set_pred_cats(seq_len(n_layers_out))
  names(pred_raster) <- out_names
  terra::time(pred_raster, tstep = terra::timeInfo(raster)$step) <-
    rep(terra::time(raster)[1], n_layers_out)
  factor_levels_start <- factor_levels
  pred_raster_out <- terra::writeStart(pred_raster, filename = filename, n = n)
  any_valid <- FALSE

  for (i in seq_len(pred_raster_out$n)) {
    row_i <- pred_raster_out$row[i]
    nrows_i <- pred_raster_out$nrows[i]

    if (!has_factors) {
      vals_mat <- terra::readValues(raster, row_i, nrows_i, mat = TRUE)
      tot_df_rows <- nrow(vals_mat)
      cc <- which(stats::complete.cases(vals_mat))
      if (length(cc) > 0L) {
        rast_sub_values <- as.data.frame(
          if (length(cc) == tot_df_rows) {
            vals_mat
          } else {
            vals_mat[cc, , drop = FALSE]
          },
          check.names = FALSE
        )
      }
      rm(vals_mat)
    } else {
      rast_sub_values <- terra::readValues(
        raster, row_i, nrows_i,
        dataframe = TRUE
      )
      tot_df_rows <- nrow(rast_sub_values)
      cc <- which(stats::complete.cases(rast_sub_values))
      if (length(cc) > 0L && length(cc) < tot_df_rows) {
        rast_sub_values <- rast_sub_values[cc, , drop = FALSE]
      }
    }

    pred_all <- matrix(NA_real_, nrow = tot_df_rows, ncol = n_layers_out)

    if (length(cc) > 0L) {
      any_valid <- TRUE
      pred <- pred_fun(rast_sub_values)
      for (j in seq_len(n_layers_out)) {
        col_j <- pred[[j]]
        if (is.factor(col_j)) {
          if (identical(levels(col_j), factor_levels[[j]])) {
            pred_all[cc, j] <- as.integer(col_j)
          } else {
            labs <- as.character(col_j)
            new_lvls <- setdiff(levels(col_j), factor_levels[[j]])
            if (length(new_lvls) > 0L) {
              factor_levels[[j]] <- c(factor_levels[[j]], new_lvls)
            }
            pred_all[cc, j] <- match(labs, factor_levels[[j]])
          }
        } else if (is.character(col_j)) {
          new_lvls <- setdiff(unique(col_j[!is.na(col_j)]), factor_levels[[j]])
          if (length(new_lvls) > 0L) {
            factor_levels[[j]] <- c(factor_levels[[j]], new_lvls)
          }
          pred_all[cc, j] <- match(col_j, factor_levels[[j]])
        } else {
          pred_all[cc, j] <- col_j
        }
      }
      rm(pred)
    }

    terra::writeValues(pred_raster, pred_all, row_i, nrows_i)
  }

  if (!any_valid) {
    terra::writeStop(pred_raster)
    stop("We could not find any non-NA value in the raster")
  }

  # classes first found while predicting (possible only with the default
  # method, for models predicting characters) reach the returned raster, but
  # not the file, whose categories were written by writeStart()
  grown <- which(!mapply(identical, factor_levels, factor_levels_start))
  if (length(grown) > 0L) {
    set_pred_cats(grown)
    # set.cats() renames the layers it changes
    names(pred_raster) <- out_names
    if (nzchar(filename)) {
      warning(
        "the categories saved in `filename` lack the classes found after ",
        "the first rows; save the returned raster with ",
        "`terra::writeRaster()` to keep them"
      )
    }
  }

  terra::writeStop(pred_raster)

  if (is_stars) {
    pred_raster <- stars::st_as_stars(pred_raster, as_attributes = TRUE)
  }
  pred_raster
}
