#' Make a confusion matrix dataframe for multiple thresholds
#'
#' Create the confusion matrix for multiple thresholds, using to optimise tss
#'
#' @param presences Probabilities for presences
#' @param absences probabilities for absences
#' @returns A data.frame of thresholds with columns *thres*, *tp*, *fp*, *fn*,
#'   and *tn*
#' @keywords internal


conf_matrix_df <- function(presences, absences) {
  # Drop any missing values (yardstick *_vec strips them; optim_thresh may not)
  if (anyNA(presences)) {
    presences <- presences[!is.na(presences)]
  }
  if (anyNA(absences)) {
    absences <- absences[!is.na(absences)]
  }

  n_p <- length(presences)
  n_a <- length(absences)
  n <- n_p + n_a
  if (n == 0L) {
    return(structure(
      list(
        thresh = numeric(0),
        tp = integer(0),
        fp = integer(0),
        fn = integer(0),
        tn = integer(0)
      ),
      class = "data.frame",
      row.names = integer(0)
    ))
  }

  # Sort all predictions once and compute exact confusion counts at every
  # unique threshold in a single O(N log N) pass
  vals <- c(presences, absences)
  is_pres <- c(rep.int(1L, n_p), rep.int(0L, n_a))
  ord <- order(vals)
  vals_s <- vals[ord]
  is_pres_s <- is_pres[ord]

  # First index of each distinct threshold (sorted ascending)
  first_idx <- which(c(TRUE, vals_s[-1L] != vals_s[-n]))
  thresh <- vals_s[first_idx]

  # Predictions strictly before first_idx[k] are strictly < thresh[k]
  cum_p <- c(0L, cumsum(is_pres_s))
  fn <- cum_p[first_idx]
  tn <- (first_idx - 1L) - fn
  tp <- n_p - fn
  fp <- n_a - tn

  structure(
    list(thresh = thresh, tp = tp, fp = fp, fn = fn, tn = tn),
    class = "data.frame",
    row.names = .set_row_names(length(thresh))
  )
}
