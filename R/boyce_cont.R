#' Boyce continuous index (BCI)
#'
#' This function computes the Boyce Continuous Index, a measure of model
#' accuracy appropriate for Species Distribution Models with presence only data
#' (i.e. using pseudoabsences or background). The algorithm used here comes from
#' the package `enmSdm`, and uses multiple overlapping windows.
#'
#' There is no multiclass version of this function, it only operates on binary
#' predictions (e.g. presences and absences in SDMs).
#'
#' @details The range of predictions is covered by 101 overlapping windows,
#'   each spanning a tenth of that range. For each window, the proportion of
#'   presences that fall in it (predicted, P) is divided by the proportion of
#'   background points that fall in it (expected, E), and the index is the
#'   Spearman correlation between the P/E ratio and the mean prediction of the
#'   window. Windows without presences are dropped.
#'
#'   If predictions take only a few distinct values, only a few windows are
#'   left, and the correlation is not informative: with two windows, it is
#'   always 1 or -1, however weakly the predictions separate presences from
#'   background. `boyce_cont()` therefore returns `NA` (with a warning) if fewer
#'   than `min_windows` distinct windows are left. Windows that contain the same
#'   set of predictions count only once: since windows overlap, three distinct
#'   prediction values can fill 13 windows, but they count as 3. Set
#'   `min_windows = 2` to get the behaviour of `tidysdm` 1.0.4 and earlier.
#'
#'   To change `min_windows` within a [yardstick::metric_set()] (e.g. when
#'   tuning models), use [yardstick::metric_tweak()], which keeps the name of
#'   the metric (so that it can still be used by, e.g., `metric_thresh` in
#'   [predict.simple_ensemble()]):
#'   ```
#'   boyce_cont_10 <- yardstick::metric_tweak("boyce_cont", boyce_cont,
#'     min_windows = 10)
#'   my_metrics <- yardstick::metric_set(boyce_cont_10, roc_auc, tss_max)
#'   ```
#'   Note that [sdm_metric_set()] cannot be used for this, as it already
#'   includes [boyce_cont()].
#'
#' @param data Either a data.frame containing the columns specified by the truth
#'   and estimate arguments, or a table/matrix where the true class results
#'   should be in the columns of the table.
#' @param ... A set of unquoted column names or one or more dplyr selector
#'   functions to choose which variables contain the class probabilities. If
#'   truth is binary, only 1 column should be selected, and it should correspond
#'   to the value of event_level. Otherwise, there should be as many columns as
#'   factor levels of truth and the ordering of the columns should be the same
#'   as the factor levels of truth.
#' @param truth The column identifier for the true class results (that is a
#'   factor). This should be an unquoted column name although this argument is
#'   passed by expression and supports quasiquotation (you can unquote column
#'   names). For _vec() functions, a factor vector.
#' @param estimator One of "binary", "hand_till", "macro", or "macro_weighted"
#'   to specify the type of averaging to be done. "binary" is only relevant for
#'   the two class case. The others are general methods for calculating
#'   multiclass metrics. The default will automatically choose "binary" if truth
#'   is binary, "hand_till" if truth has >2 levels and case_weights isn't
#'   specified, or "macro" if truth has >2 levels and case_weights is specified
#'   (in which case "hand_till" isn't well-defined).
#' @param na_rm A logical value indicating whether NA values should be stripped
#'   before the computation proceeds.
#' @param event_level A single string. Either "first" or "second" to specify
#'   which level of truth to consider as the "event". This argument is only
#'   applicable when estimator = "binary". The default uses an internal helper
#'   that generally defaults to "first"
#' @param case_weights The optional column identifier for case weights. This
#'   should be an unquoted column name that evaluates to a numeric column in
#'   data. For _vec() functions, a numeric vector.
#' @param estimate If truth is binary, a numeric vector of class probabilities
#'   corresponding to the "relevant" class. Otherwise, a matrix with as many
#'   columns as factor levels of truth. It is assumed that these are in the same
#'   order as the levels of truth.
#' @param min_windows The minimum number of distinct windows (see details)
#'   needed to compute the index; if fewer windows are left, `NA` is returned
#'   with a warning. It must be a whole number between 2 and 101 (the number of
#'   windows). Defaults to 3.
#' @returns A tibble with columns .metric, .estimator, and .estimate and 1 row
#'   of values. For grouped data frames, the number of rows returned will be the
#'   same as the number of groups.
#' @family class probability metrics
#'
#' @references
#' Boyce, M.S., P.R. Vernier, S.E. Nielsen and F.K.A. Schmiegelow. 2002.
#' Evaluating resource selection functions. Ecol. Model., 157, 281-300.
#'
#' Hirzel, A.H., G. Le Lay, V. Helfer, C. Randin and A. Guisan. 2006.
#' Evaluating the ability of habitat suitability models to predict
#' species presences. Ecol. Model., 199, 142-152.
#'
#' @examples
#' boyce_cont(two_class_example, truth, Class1)
#'
#' # require at least 10 distinct windows
#' boyce_cont(two_class_example, truth, Class1, min_windows = 10)
#'
#' # use it in a metric set
#' boyce_cont_10 <- yardstick::metric_tweak("boyce_cont", boyce_cont,
#'   min_windows = 10
#' )
#' my_metrics <- yardstick::metric_set(boyce_cont_10, roc_auc, tss_max)
#' my_metrics(two_class_example, truth, Class1)
#'
#' @export
#'
boyce_cont <- function(data, ...) {
  UseMethod("boyce_cont")
}
boyce_cont <- yardstick::new_prob_metric(
  boyce_cont,
  direction = "maximize"
)

#' @rdname boyce_cont
#' @export
boyce_cont.data.frame <- function(data,
                                  truth,
                                  ...,
                                  estimator = NULL,
                                  na_rm = TRUE,
                                  event_level = "first",
                                  case_weights = NULL,
                                  min_windows = 3) {
  yardstick::prob_metric_summarizer(
    name = "boyce_cont",
    fn = boyce_cont_vec,
    data = data,
    truth = !!rlang::enquo(truth),
    ...,
    estimator = estimator,
    na_rm = na_rm,
    case_weights = !!rlang::enquo(case_weights),
    event_level = event_level,
    # pass min_windows on to boyce_cont_vec
    fn_options = list(min_windows = min_windows)
  )
}

#' @rdname boyce_cont
#' @export
boyce_cont.sf <- function(data, ...) {
  data %>%
    sf::st_drop_geometry() %>%
    boyce_cont(...)
}


#' @export
#' @rdname boyce_cont
boyce_cont_vec <- function(truth,
                           estimate,
                           estimator = NULL,
                           na_rm = TRUE,
                           event_level = "first",
                           case_weights = NULL,
                           min_windows = 3,
                           ...) {
  abort_if_class_pred(truth)

  # min_windows must be a single whole number between 2 (the minimum for a
  # correlation) and 101 (the number of windows used by contBoyce)
  valid_min_windows <- is.numeric(min_windows) &&
    length(min_windows) == 1 &&
    !is.na(min_windows) &&
    min_windows == round(min_windows) &&
    min_windows >= 2 &&
    min_windows <= 101
  if (!valid_min_windows) {
    stop("`min_windows` must be a single whole number between 2 and 101")
  }

  estimator <- yardstick::finalize_estimator(truth, estimator, "boyce_cont")

  yardstick::check_prob_metric(truth, estimate, case_weights, estimator)

  if (na_rm) {
    result <- yardstick::yardstick_remove_missing(truth, estimate, case_weights)

    truth <- result$truth
    estimate <- result$estimate
    case_weights <- result$case_weights
  } else if (yardstick::yardstick_any_missing(truth, estimate, case_weights)) {
    return(NA_real_)
  }

  boyce_cont_estimator_impl(
    truth = truth,
    estimate = estimate,
    estimator = estimator,
    event_level = event_level,
    case_weights = case_weights,
    min_windows = min_windows
  )
}

boyce_cont_estimator_impl <- function(truth,
                                      estimate,
                                      estimator,
                                      event_level,
                                      case_weights,
                                      min_windows) {
  if (!identical(estimator, "binary")) {
    stop(
      "boyce_cont is only available for binary classes; multiclass ",
      "is not supported"
    )
  }
  # separate estimates into presences and background
  pres_idx <- if (identical(event_level, "first")) 1L else 2L
  is_pres <- as.integer(truth) == pres_idx
  pres <- estimate[is_pres]
  contrast <- estimate[!is_pres]
  if (!is.null(case_weights)) {
    presWeight <- case_weights[is_pres]
    contrastWeight <- case_weights[!is_pres]
  } else {
    presWeight <- NULL
    contrastWeight <- NULL
  }
  contBoyce(
    pres = pres, contrast = contrast,
    presWeight = presWeight, contrastWeight = contrastWeight,
    min_windows = min_windows
  )
}


# fast implementation of contBoyce (originally from enmSdm) with min_windows

contBoyce <- function(
  pres,
  contrast,
  presWeight = NULL,
  contrastWeight = NULL,
  numBins = 101,
  binWidth = 0.1,
  autoWindow = TRUE,
  method = "spearman",
  dropZeros = TRUE,
  na.rm = FALSE,
  min_windows = 3,
  ...
) {
  # handle empty or all-NA inputs
  if (
    length(pres) == 0L ||
      length(contrast) == 0L ||
      all(is.na(pres)) ||
      all(is.na(contrast)) ||
      (!is.null(presWeight) && all(is.na(presWeight))) ||
      (!is.null(contrastWeight) && all(is.na(contrastWeight)))
  ) {
    return(NA_real_)
  }

  # catch errors
  if (binWidth > 1 || binWidth <= 0) {
    stop('Argument "binWidth" must be between 0 and 1.')
  }

  if (na.rm) {
    ok_p <- !is.na(pres)
    if (!is.null(presWeight)) {
      ok_p <- ok_p & !is.na(presWeight)
      presWeight <- presWeight[ok_p]
    }
    pres <- pres[ok_p]
    ok_c <- !is.na(contrast)
    if (!is.null(contrastWeight)) {
      ok_c <- ok_c & !is.na(contrastWeight)
      contrastWeight <- contrastWeight[ok_c]
    }
    contrast <- contrast[ok_c]
    if (length(pres) == 0L || length(contrast) == 0L) {
      return(NA_real_)
    }
  } else if (anyNA(pres) || anyNA(contrast)) {
    return(NA_real_)
  }

  eps <- .Machine$double.eps
  weighted <- !is.null(presWeight) || !is.null(contrastWeight)
  if (weighted) {
    if (is.null(presWeight)) {
      presWeight <- rep(1, length(pres))
    }
    if (is.null(contrastWeight)) {
      contrastWeight <- rep(1, length(contrast))
    }
    op <- order(pres)
    pres_s <- pres[op]
    pw_s <- presWeight[op]
    oc <- order(contrast)
    contrast_s <- contrast[oc]
    cw_s <- contrastWeight[oc]
  } else {
    pres_s <- sort(pres)
    contrast_s <- sort(contrast)
  }

  # right hand side of each class (assumes max value is >0)
  lowest <- if (autoWindow) {
    min(pres_s[1L], contrast_s[1L])
  } else {
    0
  }
  highest <- if (autoWindow) {
    max(pres_s[length(pres_s)], contrast_s[length(contrast_s)]) + eps
  } else {
    1 + eps
  }

  windowWidth <- binWidth * (highest - lowest)

  lows <- seq(lowest, highest - windowWidth, length.out = numBins)
  highs <- seq(lowest + windowWidth + eps, highest, length.out = numBins)

  # Count presences and contrast points in [lows[i], highs[i]) in C via
  # findInterval() on sorted vectors (O(N log N + numBins) instead of O(101*N))
  p_lo <- findInterval(lows, pres_s, left.open = TRUE)
  p_hi <- findInterval(highs, pres_s, left.open = TRUE)
  c_lo <- findInterval(lows, contrast_s, left.open = TRUE)
  c_hi <- findInterval(highs, contrast_s, left.open = TRUE)

  if (weighted) {
    cum_pw <- c(0, cumsum(pw_s))
    cum_cw <- c(0, cumsum(cw_s))
    freqPres <- cum_pw[p_hi + 1L] - cum_pw[p_lo + 1L]
    freqContrast <- cum_cw[c_hi + 1L] - cum_cw[c_lo + 1L]
    total_pres_w <- cum_pw[length(cum_pw)]
    total_contrast_w <- cum_cw[length(cum_cw)]
  } else {
    freqPres <- p_hi - p_lo
    freqContrast <- c_hi - c_lo
    total_pres_w <- length(pres_s)
    total_contrast_w <- length(contrast_s)
  }

  # mean bin prediction
  meanPred <- 0.5 * (lows + highs)

  # add small number to each bin that has 0 background frequency but does have a
  # presence frequency > 0
  add_small <- freqPres > 0 & freqContrast == 0
  if (any(add_small)) {
    smallValue <- if (weighted) {
      0.5 * min(pw_s[pw_s > 0], cw_s[cw_s > 0])
    } else {
      0.5
    }
    freqContrast[add_small] <- smallValue
  }

  # keep bins with non-zero background frequency (and non-zero presence if
  # dropZeros is TRUE)
  keep <- !is.na(meanPred) & freqContrast > 0
  if (dropZeros) {
    keep <- keep & freqPres > 0
  }

  # tidysdm addition (not in enmSdm): count the distinct windows left, and
  # return NA if there are fewer than min_windows, as the correlation is not
  # informative with so few windows (with 2 windows, it is always 1 or -1).
  # Because lows[keep] and highs[keep] are strictly increasing, (first_value,
  # last_value) pairs are monotonically non-decreasing, so identical pairs are
  # always contiguous.
  if (any(keep)) {
    all_s <- sort(c(pres_s, contrast_s))
    pred_values <- all_s[c(TRUE, all_s[-1L] != all_s[-length(all_s)])]
    first_value <- findInterval(lows[keep], pred_values, left.open = TRUE) + 1L
    last_value <- findInterval(highs[keep], pred_values, left.open = TRUE)
    k <- length(first_value)
    n_windows <- if (k <= 1L) {
      k
    } else {
      1L + sum(
        first_value[-1L] != first_value[-k] |
          last_value[-1L] != last_value[-k]
      )
    }
  } else {
    n_windows <- 0L
  }

  if (n_windows < min_windows) {
    warning(
      "boyce_cont: only ", n_windows, " distinct window(s) with presences ",
      "left, fewer than `min_windows` (", min_windows, "); returning NA. ",
      "The predictions take too few distinct values for the Boyce index ",
      "to be informative.",
      call. = FALSE
    )
    return(NA_real_)
  }

  P <- freqPres[keep] / total_pres_w
  E <- freqContrast[keep] / total_contrast_w
  PE <- P / E

  # calculate continuous Boyce index (cbi)
  stats::cor(x = meanPred[keep], y = PE, method = method)
}
