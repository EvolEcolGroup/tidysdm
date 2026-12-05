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
    # check that fun is not "none" if length >1
    if (length(fun) > 1 && "none" %in% fun) {
      stop("if 'fun' has length >1, it cannot be 'none'")
    }

    class_fun <- match.arg(class_fun)

    # we add names of the workflows to combine with the repeat ids
    repeat_ids <- unique(object$rep_id)

    # check that metric_thresh is valid before using it to skip repeats
    if (!is.null(metric_thresh) &&
          !metric_thresh[1] %in% attr(object, "metrics")) {
      stop(
        "'metric_thresh' is not among the metrics estimated ",
        "for this ensemble"
      )
    }

    if (type == "class") {
      # set the default threshold here, so that the message is only given once
      if (is.null(class_thresh)) {
        message("as no 'threshold' was defined, a default of 0.5 will be used")
        class_thresh <- 0.5
      }
      # a metric-based threshold requires the ensemble to have been calibrated
      # for this combination of class_thresh and metric_thresh (repeats with
      # no models passing metric_thresh are not calibrated, but they are
      # skipped below)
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

    pred_all <- NULL
    valid_repeats <- c()

    # now predict for each simple ensemble
    for (i_rep in repeat_ids) {
      # get_repeat also restores the calibration for this repeat
      object_rep <- get_repeat(object, i = i_rep)

      # skip repeats with no models passing metric_thresh
      if (!passes_metric_thresh(object_rep, metric_thresh)) {
        warning(
          paste(
            "Skipping repeat", i_rep,
            "because all models were excluded by metric_thresh"
          )
        )
        next
      }

      pred_rep <- stats::predict(
        object_rep,
        new_data = new_data,
        type = type,
        fun = fun,
        metric_thresh = metric_thresh,
        class_thresh = class_thresh
      )

      names(pred_rep) <- paste(i_rep, names(pred_rep), sep = ".")

      valid_repeats <- c(valid_repeats, i_rep)

      if (is.null(pred_all)) {
        pred_all <- pred_rep
      } else {
        pred_all <- pred_all %>% dplyr::bind_cols(pred_rep)
      }
    }

    # if ALL repeats failed
    if (is.null(pred_all)) {
      stop("All repeats were excluded by metric_thresh")
    }

    # return the individual repeat predictions if requested
    if (by_repeat || ("none" %in% fun)) {
      return(pred_all)
    }

    # combine predictions across repeats
    pred_rep_ensemble <- list()
    # if we are predicting probabilities
    if (type == "prob") {
      # if we have an aggregating function
      for (i_fun in fun) {
        # subset to columns for this function
        pred_this_fun <- pred_all[
          ,
          endsWith(names(pred_all), paste0(".", i_fun)),
          drop = FALSE
        ]
        i_rep_fun <- gsub("weighted_", "", i_fun)
        pred_rep_ensemble[[i_fun]] <- apply(
          pred_this_fun, 1,
          eval(parse(text = i_rep_fun))
        )
      }
    } else { # if we are predicting classes
      class_levels <- levels(pred_all[[1]])
      # we assume that the class levels are the same across all predictions,
      # so we can take them from the first column. As for simple ensembles,
      # the presence class is the first level, and the absence class the
      # second one.
      if (length(class_levels) != 2) {
        stop("Expected exactly two class levels")
      }
      presence_level <- class_levels[1]
      absence_level <- class_levels[2]
      # if we have an aggregating function
      for (i_fun in fun) {
        # subset to columns for this function
        pred_this_fun <- pred_all[
          ,
          endsWith(names(pred_all), paste0(".", i_fun)),
          drop = FALSE
        ]
        this_pred <- rowSums(pred_this_fun == presence_level) /
          ncol(pred_this_fun)


        # compute the proportion of suitable classes across repeats for each
        # observation, and then apply the class_fun to get the final prediction
        if (class_fun == "majority") {
          this_pred <- factor(
            ifelse(this_pred > 0.5, presence_level, absence_level),
            levels = class_levels
          )
        }
        pred_rep_ensemble[[paste(i_fun, class_fun, sep = ".")]] <- this_pred
      }
    }
    pred_rep_ensemble <- data.frame(pred_rep_ensemble)
    return(pred_rep_ensemble)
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
  metric_ens <- dplyr::bind_rows(object$metrics) %>%
    dplyr::filter(.data$.metric == metric_thresh[1])
  # a model with a missing metric (e.g. a boyce_cont that was NA in all folds)
  # does not pass the threshold
  any(metric_ens$mean > as.numeric(metric_thresh[2]), na.rm = TRUE)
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
