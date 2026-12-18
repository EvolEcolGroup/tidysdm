#' Predict for a simple ensemble set
#'
#' Predict for a new dataset by using a simple ensemble. Predictions from
#' individual models (i.e. workflows) are combined according to `fun`: if a
#' weighted function is used (`weighted_mean` or `weighted_median`), weights are
#' based on the metric in `metric_thresh` when it is provided, or on the metric
#' used to tune models in the ensemble (see [`simple_ensemble`]) otherwise.
#' @param object an simple_ensemble object
#' @param new_data a data frame in which to look for variables with which to
#'   predict. If `NULL`, the predictors from the first workflow in the ensemble
#'   are used; note that this only makes sense if all workflows have the same
#'   predictors.
#' @param type the type of prediction, "prob" or "class".
#' @param fun string defining the aggregating function. It can take values
#'   `mean`, `median`, `weighted_mean`, `weighted_median` and `none`. It is
#'   possible to combine multiple functions, except for "none". If it is set to
#'   "none", only the individual member predictions are returned (this
#'   automatically sets `member` to TRUE). Weights are based on the metric in
#'   `metric_thresh` when it is provided, or on the metric used to tune models
#'   in the ensemble (see [`simple_ensemble`]) otherwise; the weights are
#'   proportional to the metric values (so, a model with a metric that is 10%
#'   higher than another model will have a weight that is 10% higher).
#' @param metric_thresh a vector of length 2 giving a metric and its threshold,
#'   which will be used to prune which models in the ensemble will be used for
#'   the prediction. The 'metrics' need to have been computed when the workflow
#'   was tuned. When a weighted function (`weighted_mean` or `weighted_median`)
#'   is used, this metric is also used to compute the weights. Examples are
#'   `c("accuracy", 0.8)` or `c("boyce_cont", 0.7)`.
#' @param class_thresh probability threshold used to convert probabilities into
#'   classes. It can be a number (between 0 and 1), or a character metric
#'   (currently "tss_max", "kap_max", or "sensitivity"). For sensitivity, an
#'   additional target value is passed along as a second element of a vector,
#'   e.g. c("sensitivity",0.8).
#' @param members boolean defining whether individual predictions for each
#'   member should be added to the ensemble prediction. The columns for
#'   individual members have the name of the workflow a a prefix, separated by
#'   "." from the usual column names of the predictions.
#' @param ... not used in this method.
#' @returns a tibble of predictions
#' @method predict simple_ensemble
#' @examplesIf rlang::is_installed("ranger")
#' lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
#'   package = "tidysdm"
#' ))
#' head(predict(lacerta_ensemble, new_data = lacerta_thin))
#' # several summary functions at once
#' head(predict(lacerta_ensemble,
#'   new_data = lacerta_thin,
#'   fun = c("mean", "median")
#' ))
#' @export
#' @keywords predict

predict.simple_ensemble <-
  function(object,
           new_data = NULL,
           type = "prob",
           fun = "mean",
           metric_thresh = NULL,
           class_thresh = NULL,
           members = FALSE,
           ...) {
    plan <- prep_simple_pred(
      object = object,
      type = type,
      fun = fun,
      metric_thresh = metric_thresh,
      class_thresh = class_thresh,
      members = members
    )
    run_simple_pred(plan, new_data = new_data)
  }

# Validate arguments, filter workflows passing metric_thresh, and look up
# weights and calibration thresholds once (reused across predict_raster chunks)
prep_simple_pred <- function(object,
                             type = "prob",
                             fun = "mean",
                             metric_thresh = NULL,
                             class_thresh = NULL,
                             members = FALSE) {
  if (!type %in% c("prob", "class")) {
    stop("'type' can only take values 'prob' or 'class'")
  }

  valid_funs <- c("mean", "median", "weighted_mean", "weighted_median")
  thresh_by_fun <- NULL
  class_levels <- NULL

  if (type == "class") {
    if (fun[1] == "none") {
      stop(
        "classes can be generated only if an aggregating ",
        "function is given"
      )
    }
    if (members) {
      message("classes are only provided for aggregated ensemble predictions")
      members <- FALSE
    }
    if (is.null(class_thresh)) {
      message("as no 'threshold' was defined, a default of 0.5 will be used")
      class_thresh <- 0.5
    }

    if (!is.numeric(class_thresh)) {
      ref_calib_tb <- attr(object, "class_thresholds", exact = TRUE)
      if (is.null(ref_calib_tb)) {
        stop(
          "this model needs to be first calibrated before classes can ",
          "be produced\n",
          "use 'calib_class_thresh()' first"
        )
      }
      same_metric <- vapply(
        ref_calib_tb$metric_thresh, identical, logical(1), metric_thresh
      )
      same_class <- vapply(
        ref_calib_tb$class_thresh, identical, logical(1), class_thresh
      )
      matched <- same_metric & same_class
      if (!any(matched)) {
        stop(
          "this model needs to be first calibrated before classes can ",
          "be produced\n",
          "use 'calib_class_thresh()' first"
        )
      }
      ref_sub <- ref_calib_tb[matched & ref_calib_tb$fun %in% fun, ]
      if (all(fun %in% valid_funs)) {
        missing_fun <- setdiff(fun, ref_sub$fun)
        if (length(missing_fun) > 0L) {
          stop(
            "this model is not calibrated for the requested function(s): ",
            paste(missing_fun, collapse = ", "),
            "\nuse 'calib_class_thresh()' to calibrate the ensemble"
          )
        }
      }
      thresh_by_fun <- stats::setNames(ref_sub$optim_value, ref_sub$fun)
    } else {
      thresh_by_fun <- stats::setNames(rep(class_thresh, length(fun)), fun)
    }

    class_levels <- levels(
      workflows::extract_mold(object$workflow[[1L]])$outcomes[[1L]]
    )
  }

  have_fun <- TRUE
  if (is.character(fun)) {
    is_valid <- (length(fun) == 1L && fun[1L] == "none") ||
      all(fun %in% valid_funs)
    if (!is_valid) {
      stop(
        "fun should be either 'none', or a combination of 'mean', ",
        "'median', 'weighted_mean', and 'weighted_median'"
      )
    }
    if (fun[1L] == "none") {
      have_fun <- FALSE
      members <- TRUE
    }
  } else {
    stop(
      "fun should be either 'none', or a combination of 'mean', ",
      "'median', 'weighted_mean', and 'weighted_median'"
    )
  }

  need_weights <- have_fun &&
    any(fun %in% c("weighted_mean", "weighted_median"))

  # Filter models if metric_thresh is supplied, and extract weights only when
  # needed (avoiding dplyr::bind_rows overhead on unweighted calls)
  if (!is.null(metric_thresh)) {
    if (!metric_thresh[1L] %in% attr(object, "metrics")) {
      stop(
        "'metric_thresh' is not among the metrics estimated ",
        "for this ensemble"
      )
    }
    metric_vals <- extract_ensemble_metric_vec(object, metric_thresh[1L])
    pass_thresh <- !is.na(metric_vals) &
      metric_vals > as.numeric(metric_thresh[2L])
    if (!any(pass_thresh)) {
      stop("the current metric_threshold excludes all models")
    }
    metric_ens <- metric_vals[pass_thresh]
  } else {
    pass_thresh <- rep(TRUE, nrow(object))
    metric_ens <- if (need_weights) {
      extract_ensemble_metric_vec(object, attr(object, "best_metric"))
    } else {
      NULL
    }
  }

  list(
    active_wfs = object$workflow[pass_thresh],
    wflow_ids = object$wflow_id[pass_thresh],
    type = type,
    fun = fun,
    have_fun = have_fun,
    members = members,
    weights = metric_ens,
    thresh_by_fun = thresh_by_fun,
    class_levels = class_levels
  )
}

# Extract a numeric vector of mean metric values for `metric_name`, one per row
# of a simple_ensemble, without dplyr::bind_rows()
extract_ensemble_metric_vec <- function(object, metric_name) {
  vapply(
    object$metrics,
    function(mt) {
      idx <- match(metric_name, mt$.metric)
      if (is.na(idx)) NA_real_ else mt$mean[idx]
    },
    numeric(1)
  )
}

# Predict presence probabilities for a list of workflows, preprocessing
# new_data only once for workflows sharing an identical blueprint
predict_workflows_prob_mat <- function(wfs, new_data, need_col_names = FALSE) {
  m <- length(wfs)
  col1_names <- if (need_col_names) character(m) else NULL

  if (is.null(new_data)) {
    mold1 <- workflows::extract_mold(wfs[[1L]])
    outcomes1 <- mold1$outcomes[[1L]]
    if (m > 1L) {
      for (j in 2L:m) {
        outcomes_j <- workflows::extract_mold(wfs[[j]])$outcomes[[1L]]
        if (!identical(outcomes_j, outcomes1)) {
          stop(
            "ensemble members do not share identical training outcomes; ",
            "supply `new_data` explicitly"
          )
        }
      }
    }
    first_pred <- stats::predict(
      workflows::extract_fit_parsnip(wfs[[1L]]),
      new_data = mold1$predictors,
      type = "prob"
    )
    n <- nrow(first_pred)
    pred_mat <- matrix(numeric(n * m), nrow = n, ncol = m)
    pred_mat[, 1L] <- first_pred[[1L]]
    if (need_col_names) col1_names[1L] <- names(first_pred)[1L]
    if (m > 1L) {
      for (j in 2L:m) {
        pj <- stats::predict(
          workflows::extract_fit_parsnip(wfs[[j]]),
          new_data = workflows::extract_mold(wfs[[j]])$predictors,
          type = "prob"
        )
        pred_mat[, j] <- pj[[1L]]
        if (need_col_names) col1_names[j] <- names(pj)[1L]
      }
    }
    return(list(mat = pred_mat, col1_names = col1_names))
  }

  # predict.workflow() forges the predictors with the blueprint of the mold
  # (hardhat::forge(), which validates and preprocesses new_data), then
  # predicts with the parsnip fit. Do the same, but forge only once for
  # workflows sharing an identical blueprint (e.g. members of a workflow_set
  # with the same preprocessor); workflows with a postprocessor go through
  # predict.workflow() itself
  cached_bps <- list()
  cached_forged <- list()
  pred_mat <- NULL

  for (j in seq_len(m)) {
    wf <- wfs[[j]]
    if (is.null(wf$post$actions$tailor)) {
      bp <- workflows::extract_mold(wf)$blueprint
      hit <- 0L
      for (k in seq_along(cached_bps)) {
        if (identical(bp, cached_bps[[k]])) {
          hit <- k
          break
        }
      }
      if (hit == 0L) {
        hit <- length(cached_bps) + 1L
        cached_bps[[hit]] <- bp
        cached_forged[[hit]] <- hardhat::forge(new_data,
          blueprint = bp
        )$predictors
      }
      pj <- stats::predict(
        workflows::extract_fit_parsnip(wf),
        new_data = cached_forged[[hit]],
        type = "prob"
      )
    } else {
      pj <- stats::predict(wf, new_data = new_data, type = "prob")
    }
    if (j == 1L) {
      n <- nrow(pj)
      pred_mat <- matrix(numeric(n * m), nrow = n, ncol = m)
    }
    pred_mat[, j] <- pj[[1L]]
    if (need_col_names) col1_names[j] <- names(pj)[1L]
  }

  list(mat = pred_mat, col1_names = col1_names)
}

# Vectorized row aggregation over an N x M prediction matrix (mean,
# weighted_mean, median, weighted_median) using base R matrix ops and C radix
# sort; processes large matrices in blocks to bound scratch memory
aggregate_pred_mat <- function(pred_mat, fun, weights = NULL) {
  n <- nrow(pred_mat)
  m <- ncol(pred_mat)
  out <- vector("list", length(fun))
  names(out) <- fun

  if (m == 1L) {
    col1 <- pred_mat[, 1L]
    for (i_fun in fun) {
      out[[i_fun]] <- col1
    }
    return(out)
  }

  if ("mean" %in% fun) {
    out[["mean"]] <- rowMeans(pred_mat)
  }

  if ("weighted_mean" %in% fun) {
    if (anyNA(weights)) {
      out[["weighted_mean"]] <- rep(NA_real_, n)
    } else {
      nz <- weights != 0
      w_nz <- weights[nz]
      if (length(w_nz) == 1L) {
        out[["weighted_mean"]] <- pred_mat[, nz]
      } else {
        out[["weighted_mean"]] <- drop(
          pred_mat[, nz, drop = FALSE] %*% w_nz
        ) / sum(w_nz)
      }
    }
  }

  need_med <- "median" %in% fun
  need_wmed <- "weighted_median" %in% fun
  if (need_med && !need_wmed && m <= 3L) {
    if (m == 2L) {
      out[["median"]] <- 0.5 * (pred_mat[, 1L] + pred_mat[, 2L])
    } else {
      a <- pred_mat[, 1L]
      b <- pred_mat[, 2L]
      c_col <- pred_mat[, 3L]
      med3 <- pmin(pmax(a, b), pmax(pmin(a, b), c_col))
      if (anyNA(pred_mat)) {
        med3[is.na(a) | is.na(b) | is.na(c_col)] <- NA_real_
      }
      out[["median"]] <- med3
    }
    need_med <- FALSE
  }

  if (need_med || need_wmed) {
    med_res <- if (need_med) numeric(n) else NULL
    wmed_res <- if (need_wmed) numeric(n) else NULL
    w_norm <- if (need_wmed) weights / sum(weights) else NULL
    all_nonneg <- if (need_wmed) !anyNA(w_norm) && all(w_norm >= 0) else TRUE
    tol <- sqrt(.Machine$double.eps)

    # Bound scratch memory to ~100 MB per block
    block_rows <- max(1L, as.integer(floor(5e6 / m)))
    starts <- if (n > 0L) seq.int(1L, n, by = block_rows) else integer(0)
    for (s in starts) {
      e <- min(n, s + block_rows - 1L)
      idx_rows <- s:e
      bn <- length(idx_rows)
      sub_mat <- pred_mat[idx_rows, , drop = FALSE]

      ord <- order(
        rep.int(seq_len(bn), m),
        as.vector(sub_mat),
        method = "radix",
        na.last = TRUE
      )
      sorted_x <- matrix(sub_mat[ord], nrow = m, ncol = bn)

      if (need_med) {
        if (m %% 2L == 1L) {
          med_b <- sorted_x[(m + 1L) %/% 2L, ]
        } else {
          half <- m %/% 2L
          med_b <- 0.5 * (sorted_x[half, ] + sorted_x[half + 1L, ])
        }
        if (anyNA(sub_mat)) {
          # Because na.last = TRUE, any NA in a row lands in row m of sorted_x
          med_b[is.na(sorted_x[m, ])] <- NA_real_
        }
        med_res[idx_rows] <- med_b
      }

      if (need_wmed) {
        if (anyNA(w_norm)) {
          wmed_res[idx_rows] <- NA_real_
        } else {
          col_id <- ((ord - 1L) %/% bn) + 1L
          w_sorted <- matrix(w_norm[col_id], nrow = m, ncol = bn)
          for (k in 2L:m) {
            w_sorted[k, ] <- w_sorted[k - 1L, ] + w_sorted[k, ]
          }
          if (all_nonneg) {
            ps <- colSums(w_sorted < 0.5 - tol) + 1L
          } else {
            ps <- rep.int(NA_integer_, bn)
            for (k in m:1L) {
              ps[w_sorted[k, ] >= 0.5 - tol] <- k
            }
          }
          flat_idx <- ps + (seq_len(bn) - 1L) * m
          wm_b <- sorted_x[flat_idx]
          tied <- !is.na(ps) & abs(w_sorted[flat_idx] - 0.5) < tol & ps < m
          if (any(tied)) {
            wm_b[tied] <- 0.5 * (wm_b[tied] + sorted_x[flat_idx[tied] + 1L])
          }
          wmed_res[idx_rows] <- wm_b
        }
      }
    }
    if (need_med) out[["median"]] <- med_res
    if (need_wmed) out[["weighted_median"]] <- wmed_res
  }

  out
}

# Execute a prepared prediction plan on new_data
run_simple_pred <- function(plan, new_data = NULL) {
  res_prob <- predict_workflows_prob_mat(
    plan$active_wfs,
    new_data = new_data,
    need_col_names = plan$members
  )
  pred_mat <- res_prob$mat
  n <- nrow(pred_mat)
  out_cols <- list()

  if (plan$have_fun) {
    agg <- aggregate_pred_mat(pred_mat, plan$fun, weights = plan$weights)
    if (plan$type == "class") {
      for (i_fun in plan$fun) {
        agg[[i_fun]] <- prob_to_binary(
          agg[[i_fun]],
          thresh = plan$thresh_by_fun[[i_fun]],
          class_levels = plan$class_levels
        )
      }
    }
    out_cols <- agg
  }

  if (plan$members) {
    mem_names <- make.names(
      paste(plan$wflow_ids, res_prob$col1_names, sep = "."),
      unique = TRUE
    )
    for (j in seq_along(mem_names)) {
      out_cols[[mem_names[j]]] <- pred_mat[, j]
    }
  }

  structure(
    out_cols,
    class = "data.frame",
    row.names = .set_row_names(n)
  )
}


#' Weighted median
#'
#' The weighted median is the smallest value for which the cumulative weight
#' is at least half of the total weight. If the cumulative weight is exactly
#' half of the total for a value, the mean of that value and the next one is
#' returned, so that with equal weights the result is the same as
#' [stats::median()].
#' @param x a vector of values
#' @param w a vector of weights (of the same length as `x`)
#' @returns the weighted median
#' @keywords internal
#' @noRd
weighted_median_vec <- function(x, w) {
  ord <- order(x)
  w <- w[ord]
  x <- x[ord]
  prob <- cumsum(w) / sum(w)
  tol <- sqrt(.Machine$double.eps)
  ps <- which(prob >= 0.5 - tol)[1L]
  if (abs(prob[ps] - 0.5) < tol && ps < length(x)) {
    return(0.5 * (x[ps] + x[ps + 1L]))
  }
  x[ps]
}

#' simple function to convert probability to binary classes
#' @param x a vector of probabilities
#' @param thresh the threshold to convert to binary
#' @param class_levels the binary levels
#' @returns a vector of binary values
#' @keywords internal

prob_to_binary <- function(x, thresh, class_levels) {
  structure(
    2L - as.integer(x >= thresh),
    levels = class_levels,
    class = "factor"
  )
}
