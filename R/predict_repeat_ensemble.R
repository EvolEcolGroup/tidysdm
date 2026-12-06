#' Predict for a repeat ensemble set
#'
#' Predict for a new dataset by using a repeat ensemble. Predictions from
#' individual models are combined according to `fun`: if a weighted function is
#' used (`weighted_mean` or `weighted_median`), weights are based on the metric
#' in `metric_thresh` when it is provided, or on the metric used to tune models
#' in the ensemble (see [`repeat_ensemble`]) otherwise.
#' @param object an repeat_ensemble object
#' @param new_data a data frame in which to look for variables with which to
#'   predict.
#' @param type the type of prediction, "prob" or "class".
#' @param fun string defining the aggregating function. It can take values
#'   `mean`, `median`, `weighted_mean`, `weighted_median` and `none`. It is
#'   possible to combine multiple functions, except for "none". If it is set to
#'   "none", only the individual member predictions are returned.
#' @param class_fun the function to use to combine class predictions across
#'   repeats. It can be "majority" (the class with the highest proportion across
#'   repeats is predicted) or "prop" (the proportion of the presence class,
#'   i.e. the first level of the response, across repeats is returned). This
#'   argument is only used if `type` is "class".
#' @param metric_thresh a vector of length 2 giving a metric and its threshold,
#'   which will be used to prune which models in the ensemble will be used for
#'   the prediction. The 'metrics' need to have been computed when the workflow
#'   was tuned. When a weighted function (`weighted_mean` or `weighted_median`)
#'   is used, this metric is also used to compute the weights. Examples are
#'   `c("accuracy", 0.8)` or `c("boyce_cont", 0.7)`.
#' @param class_thresh probability threshold used to convert probabilities into
#'   classes. It can be a number (between 0 and 1), or a character metric
#'   (currently "tss_max" or "sensitivity"). For sensitivity, an additional
#'   target value is passed along as a second element of a vector, e.g.
#'   c("sensitivity",0.8). A numeric threshold does not require calibration;
#'   a metric requires the ensemble to have been calibrated with
#'   [calib_class_thresh()] for the same `class_thresh` and `metric_thresh`.
#'   Repeats with no models passing `metric_thresh` are skipped (with a
#'   warning).
#' @param by_repeat boolean defining whether individual predictions for each
#'   repeat should be returned (no aggregating function will be applied at the
#'   repeat level). The columns for individual members have the name of the
#'   workflow as a prefix, separated by "." from the usual column names of the
#'   predictions.
#' @param ... not used in this method.
#' @returns a tibble of predictions
#' @method predict repeat_ensemble
#' @export
#' @keywords predict
#' @examples
#' # we need a dataset to predict, we extract it from one of the models
#' new_data_ex <- workflowsets::extract_mold(
#'   lacerta_rep_ens$workflow[[1]]
#' )$predictors
#' ens_pred <- predict(lacerta_rep_ens,
#'   new_data = new_data_ex,
#'   fun = c("mean", "weighted_mean", "median")
#' )
#' head(ens_pred)
#' # set class thresholds for binary prediction
#' lacerta_rep_ens_calib <- calib_class_thresh(lacerta_rep_ens,
#'   class_thresh = c("tss_max")
#' )
#' ens_class_pred <- predict(lacerta_rep_ens_calib,
#'   new_data = new_data_ex,
#'   fun = c("mean", "median"), type = "class", class_thresh = c("tss_max")
#' )
#' head(ens_class_pred)
predict.repeat_ensemble <-
  function(object,
           new_data,
           type = "prob",
           fun = "mean",
           class_fun = c("majority", "prop"),
           metric_thresh = NULL,
           class_thresh = NULL,
           by_repeat = FALSE,
           ...) {
    plan <- prep_repeat_pred(
      object = object,
      type = type,
      fun = fun,
      class_fun = class_fun,
      metric_thresh = metric_thresh,
      class_thresh = class_thresh,
      by_repeat = by_repeat
    )
    run_repeat_pred(plan, new_data = new_data)
  }

# Validate arguments and prepare per-repeat simple_ensemble plans once
# (reused across predict_raster chunks so warnings and lookups run once)
prep_repeat_pred <- function(object,
                             type = "prob",
                             fun = "mean",
                             class_fun = c("majority", "prop"),
                             metric_thresh = NULL,
                             class_thresh = NULL,
                             by_repeat = FALSE) {
  if (length(fun) > 1L && "none" %in% fun) {
    stop("if 'fun' has length >1, it cannot be 'none'")
  }

  class_fun <- match.arg(class_fun)
  repeat_ids <- unique(object$rep_id)

  if (
    !is.null(metric_thresh) &&
      !metric_thresh[1L] %in% attr(object, "metrics")
  ) {
    stop(
      "'metric_thresh' is not among the metrics estimated ",
      "for this ensemble"
    )
  }

  if (type == "class") {
    if (is.null(class_thresh)) {
      message("as no 'threshold' was defined, a default of 0.5 will be used")
      class_thresh <- 0.5
    }
    if (!is.numeric(class_thresh)) {
      calib_list <- attr(object, "class_thresholds_list", exact = TRUE)
      is_calib <- vapply(repeat_ids, function(i_rep) {
        has_calib(calib_list[[i_rep]], class_thresh, metric_thresh)
      }, logical(1))
      if (!any(is_calib)) {
        stop(
          "this ensemble needs to be first calibrated with this combination ",
          "of class and metric thresholds before classes can ",
          "be produced\n",
          "use 'calib_class_thresh()' first"
        )
      }
    }
  }

  rep_plans <- list()
  valid_ids <- character(0)
  for (i_rep in repeat_ids) {
    object_rep <- get_repeat(object, i = i_rep)
    if (!passes_metric_thresh(object_rep, metric_thresh)) {
      warning(
        paste(
          "Skipping repeat", i_rep,
          "because all models were excluded by metric_thresh"
        )
      )
      next
    }
    rep_plans[[length(rep_plans) + 1L]] <- prep_simple_pred(
      object = object_rep,
      type = type,
      fun = fun,
      metric_thresh = metric_thresh,
      class_thresh = class_thresh,
      members = FALSE
    )
    valid_ids <- c(valid_ids, i_rep)
  }

  if (length(rep_plans) == 0L) {
    stop("All repeats were excluded by metric_thresh")
  }

  class_levels <- if (type == "class") rep_plans[[1L]]$class_levels else NULL
  if (type == "class" && length(class_levels) != 2L) {
    stop("Expected exactly two class levels")
  }

  list(
    rep_plans = rep_plans,
    valid_ids = valid_ids,
    type = type,
    fun = fun,
    class_fun = class_fun,
    by_repeat = by_repeat,
    class_levels = class_levels
  )
}

# Execute a prepared repeat_ensemble plan with streaming accumulation (O(N) RAM
# for mean/weighted_mean/class) and vectorized row-median for median functions
run_repeat_pred <- function(plan, new_data) {
  n_rep <- length(plan$rep_plans)

  if (plan$by_repeat || ("none" %in% plan$fun)) {
    out_cols <- list()
    n <- NULL
    for (k in seq_len(n_rep)) {
      pred_rep <- run_simple_pred(
        plan$rep_plans[[k]],
        new_data = new_data
      )
      if (is.null(n)) n <- nrow(pred_rep)
      prefix <- plan$valid_ids[k]
      col_nms <- names(pred_rep)
      for (j in seq_along(col_nms)) {
        out_cols[[paste(prefix, col_nms[j], sep = ".")]] <- pred_rep[[j]]
      }
    }
    return(structure(
      out_cols,
      class = "data.frame",
      row.names = .set_row_names(n)
    ))
  }

  if (plan$type == "prob") {
    # Stream sums for mean and weighted_mean; keep an N x n_rep matrix only
    # when median or weighted_median is requested
    is_med <- plan$fun %in% c("median", "weighted_median")
    mean_acc <- vector("list", length(plan$fun))
    names(mean_acc) <- plan$fun
    med_mats <- vector("list", length(plan$fun))
    names(med_mats) <- plan$fun
    n <- NULL

    for (k in seq_len(n_rep)) {
      pred_rep <- run_simple_pred(
        plan$rep_plans[[k]],
        new_data = new_data
      )
      if (k == 1L) {
        n <- nrow(pred_rep)
        for (i_idx in seq_along(plan$fun)) {
          f_nm <- plan$fun[i_idx]
          if (is_med[i_idx]) {
            med_mats[[f_nm]] <- matrix(numeric(n * n_rep), nrow = n,
              ncol = n_rep
            )
            med_mats[[f_nm]][, 1L] <- pred_rep[[f_nm]]
          } else {
            mean_acc[[f_nm]] <- pred_rep[[f_nm]]
          }
        }
      } else {
        for (i_idx in seq_along(plan$fun)) {
          f_nm <- plan$fun[i_idx]
          if (is_med[i_idx]) {
            med_mats[[f_nm]][, k] <- pred_rep[[f_nm]]
          } else {
            mean_acc[[f_nm]] <- mean_acc[[f_nm]] + pred_rep[[f_nm]]
          }
        }
      }
    }

    out_cols <- vector("list", length(plan$fun))
    names(out_cols) <- plan$fun
    for (i_idx in seq_along(plan$fun)) {
      f_nm <- plan$fun[i_idx]
      if (is_med[i_idx]) {
        out_cols[[f_nm]] <- aggregate_pred_mat(
          med_mats[[f_nm]],
          fun = "median"
        )[["median"]]
      } else {
        out_cols[[f_nm]] <- mean_acc[[f_nm]] / n_rep
      }
    }
    return(structure(
      out_cols,
      class = "data.frame",
      row.names = .set_row_names(n)
    ))
  }

  # Class predictions: stream integer counts matching the presence label
  presence_level <- plan$class_levels[1L]
  counts <- vector("list", length(plan$fun))
  names(counts) <- plan$fun
  n <- NULL
  for (k in seq_len(n_rep)) {
    pred_rep <- run_simple_pred(
      plan$rep_plans[[k]],
      new_data = new_data
    )
    if (k == 1L) {
      n <- nrow(pred_rep)
      for (f_nm in plan$fun) {
        counts[[f_nm]] <- as.integer(pred_rep[[f_nm]] == presence_level)
      }
    } else {
      for (f_nm in plan$fun) {
        counts[[f_nm]] <- counts[[f_nm]] +
          as.integer(pred_rep[[f_nm]] == presence_level)
      }
    }
  }

  out_cols <- list()
  for (f_nm in plan$fun) {
    prop <- counts[[f_nm]] / n_rep
    res_col <- if (plan$class_fun == "majority") {
      structure(
        2L - as.integer(prop > 0.5),
        levels = plan$class_levels,
        class = "factor"
      )
    } else {
      prop
    }
    out_cols[[paste(f_nm, plan$class_fun, sep = ".")]] <- res_col
  }
  structure(
    out_cols,
    class = "data.frame",
    row.names = .set_row_names(n)
  )
}

#' Check whether any model in a simple ensemble passes a metric threshold
#' @param object a [simple_ensemble]
#' @param metric_thresh a vector of length 2 giving a metric and its threshold,
#'   or NULL
#' @returns TRUE if at least one model passes the threshold (or if
#'   `metric_thresh` is NULL)
#' @keywords internal
#' @noRd
passes_metric_thresh <- function(object, metric_thresh) {
  if (is.null(metric_thresh)) {
    return(TRUE)
  }
  metric_vals <- extract_ensemble_metric_vec(object, metric_thresh[1L])
  # a model with a missing metric (e.g. a boyce_cont that was NA in all folds)
  # does not pass the threshold
  any(metric_vals > as.numeric(metric_thresh[2L]), na.rm = TRUE)
}

#' Check whether a calibration table has an entry for a given combination of
#' class_thresh and metric_thresh
#' @param calib_tb a tibble of class thresholds (or NULL)
#' @param class_thresh the class threshold
#' @param metric_thresh the metric threshold
#' @returns TRUE if the table contains an entry for this combination
#' @keywords internal
#' @noRd
has_calib <- function(calib_tb, class_thresh, metric_thresh) {
  if (is.null(calib_tb)) {
    return(FALSE)
  }
  any(
    vapply(calib_tb$class_thresh, identical, logical(1), class_thresh) &
      vapply(calib_tb$metric_thresh, identical, logical(1), metric_thresh)
  )
}
