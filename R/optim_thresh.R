#' Find threshold that optimises a given metric
#'
#' This function returns the threshold to turn probabilities into binary classes
#' whilst optimising a given metric. Currently available for [`tss_max`],
#' [`kap_max`] and `sensitivity` (for which a target sensitivity is required;
#' the highest threshold that achieves at least that sensitivity is returned).
#' @param truth The column identifier for the true class results (that is a
#'   factor). This should be an unquoted column name although this argument is
#'   passed by expression and supports quasiquotation (you can unquote column
#'   names). For _vec() functions, a factor vector.
#' @param estimate the predicted probability for the event
#' @param metric character of metric to be optimised. Currently only "tss_max",
#'   "kap_max", and "sensitivity" with a given target (e.g.
#'   c("sensitivity",0.8))
#' @param event_level A single string. Either "first" or "second" to specify
#'   which level of truth to consider as the "event". This argument is only
#'   applicable when estimator = "binary". The default uses an internal helper
#'   that generally defaults to "first"
#' @returns the probability threshold for the event
#' @examples
#' optim_thresh(two_class_example$truth, two_class_example$Class1,
#'   metric = c("tss_max")
#' )
#' optim_thresh(two_class_example$truth, two_class_example$Class1,
#'   metric = c("sens", 0.9)
#' )
#' @export

optim_thresh <- function(truth, estimate, metric, event_level = "first") {
  if (!is.factor(truth)) {
    stop("truth should be a factor!")
  }
  # separate estimates into presences and background
  if (identical(event_level, "first")) {
    pres_idx <- 1L
    absence_idx <- 2L
  } else if (identical(event_level, "second")) {
    pres_idx <- 2L
    absence_idx <- 1L
  } else {
    stop("event_level should be either 'first' or 'second'")
  }

  truth_int <- as.integer(truth)
  presences <- estimate[!is.na(truth_int) & truth_int == pres_idx]
  absences <- estimate[!is.na(truth_int) & truth_int == absence_idx]

  if (length(metric) == 2 && metric[1] %in% c("sensitivity", "sens")) {
    optim_thresh_sens(presences, absences, as.numeric(metric[2]))
  } else if (identical(metric, "tss_max")) {
    optim_thresh_tss_max(presences, absences)
  } else if (identical(metric, "kap_max")) {
    optim_thresh_kap_max(presences, absences)
  } else {
    stop(
      "invalid metric: `metric` should be one of 'tss_max', 'kap_max', ",
      "or 'sensitivity' with a target value (e.g. c('sensitivity', 0.8))"
    )
  }
}


#' Find threshold that gives a target sensitivity
#'
#' This is an internal function returns the threshold to turn probabilities into
#' binary classes for a given target sensitivity, i.e. the highest threshold
#' for which the sensitivity is at least equal to the target.
#' @param presences Probabilities for presences.
#' @param absences Provabilities for absences
#' @param sens_target the target sensitivity
#' @returns the probability threshold for the event
#' @keywords internal
optim_thresh_sens <- function(presences, absences, sens_target) {
  if (is.na(sens_target) || sens_target < 0 || sens_target > 1) {
    stop("the target sensitivity should be a number between 0 and 1")
  }
  if (anyNA(presences)) {
    presences <- presences[!is.na(presences)]
  }
  if (sens_target == 0) {
    if (anyNA(absences)) {
      absences <- absences[!is.na(absences)]
    }
    return(max(presences, absences))
  }
  n_p <- length(presences)
  if (n_p == 0L) {
    return(NA_real_)
  }
  # Find the smallest integer n_needed such that n_needed / n_p >= sens_target,
  # accounting for floating-point rounding in sens_target * n_p
  n_needed <- as.integer(ceiling(sens_target * n_p))
  if (n_needed > 1L && (n_needed - 1L) / n_p >= sens_target) {
    n_needed <- n_needed - 1L
  }
  while (n_needed < n_p && n_needed / n_p < sens_target) {
    n_needed <- n_needed + 1L
  }
  # The highest threshold with at least n_needed presences >= t is the
  # (n_p - n_needed + 1)-th smallest presence value, found in O(N_p)
  k <- n_p - n_needed + 1L
  sort(presences, partial = k)[k]
}

#' Find threshold that maximises TSS
#'
#' This is an internal function returns the threshold to turn probabilities into
#' binary classes to maximise TSS
#' @param presences Probabilities for presences.
#' @param absences Provabilities for absences
#' @returns the probability threshold for the event
#' @keywords internal
optim_thresh_tss_max <- function(presences, absences) {
  cm <- conf_matrix_df(presences, absences)
  n_p <- sum(!is.na(presences))
  n_a <- sum(!is.na(absences))
  tss <- cm$tp / n_p + cm$tn / n_a - 1
  cm$thresh[which.max(tss)]
}

#' Find threshold that maximises Kappa
#'
#' This is an internal function returns the threshold to turn probabilities into
#' binary classes to maximise kappa
#' @param presences Probabilities for presences.
#' @param absences Provabilities for absences
#' @returns the probability threshold for the event
#' @keywords internal
optim_thresh_kap_max <- function(presences, absences) {
  cm <- conf_matrix_df(presences, absences)
  n_p <- as.numeric(sum(!is.na(presences)))
  n_a <- as.numeric(sum(!is.na(absences)))
  n <- n_p + n_a
  obs_accuracy <- (cm$tp + cm$tn) / n
  exp_accuracy <- (
    n_a * (cm$tn + cm$fn) + n_p * (cm$tp + cm$fp)
  ) / (n * n)
  kap <- (obs_accuracy - exp_accuracy) / (1 - exp_accuracy)
  cm$thresh[which.max(kap)]
}
