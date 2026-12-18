#' Add repeat(s) to a repeated ensemble
#'
#' This function adds repeat(s) to a [`repeat_ensemble`] object, where each
#' repeat is a [`simple_ensemble`]. All repeats must contain the same members,
#' selected using the same metric.
#'
#' Calibrations of class thresholds (see [calib_class_thresh()]) are not
#' carried over when adding repeats: any calibration stored in `x` is removed
#' (with a warning), as is any calibration of the [`simple_ensemble`] objects
#' being added. Use [calib_class_thresh()] on the resulting [repeat_ensemble]
#' once all repeats have been added to ensure that calibration is consistent.
#'
#' @param x a [repeat_ensemble] to which repeat(s) will be added
#' @param rep a repeat, as a single [`simple_ensemble`], or a list of
#' [`simple_ensemble`] objects
#' @param ... not used at the moment.
#' @returns a [repeat_ensemble] with additional repeat(s)
#' @examples
#' # combine simple ensembles (here the same one twice) into a repeat ensemble
#' rep_ens <- repeat_ensemble() %>%
#'   add_repeat(list(lacerta_ensemble, lacerta_ensemble))
#' rep_ens
#' @export
#' @keywords ensemble

# Note that `add_repeat` is tested in `test_repeat_ensemble.R`

add_repeat <- function(x, rep, ...) {
  UseMethod("add_repeat", object = rep)
}

#' @rdname add_repeat
#' @export
add_repeat.default <- function(x, rep, ...) {
  stop("no method available for this object type")
}

#' @rdname add_repeat
#' @export
add_repeat.simple_ensemble <- function(x, rep, ...) {
  # drop any existing calibration, as we cannot guarantee that it would be
  # consistent with the new repeat
  if (!is.null(attr(x, "class_thresholds_list", exact = TRUE))) {
    if (nrow(x) > 0) {
      warning(
        "adding a repeat removes the existing class threshold calibration; ",
        "use 'calib_class_thresh()' again after adding all repeats"
      )
    }
    attr(x, "class_thresholds_list") <- NULL
  }
  # if the repeated ensemble is empty
  if (nrow(x) == 0) {
    attr(x, "best_metric") <- attr(rep, "best_metric")
    attr(x, "metrics") <- attr(rep, "metrics")
    new_rep <- "rep_01"
  } else {
    # check that the new rep is compatible
    # check that metrics match
    if (attr(x, "best_metric") != attr(rep, "best_metric")) {
      stop(
        "the best metric in the repeated ensemble differs ",
        "from the repeat being added"
      )
    }
    if (!setequal(attr(x, "metrics"), attr(rep, "metrics"))) {
      stop(
        "the metrics in the repeated ensemble differ from ",
        "the repeat being added"
      )
    }
    rep_number <- max(as.numeric(substr(x$rep_id, 5, nchar(x$rep_id)))) + 1
    new_rep <- paste0("rep_", sprintf("%02d", rep_number))
    if (!setequal(unique(x$wflow_id), rep$wflow_id)) {
      stop(
        "the models in the repeated ensemble differ ",
        "from the repeat being added"
      )
    }
  }
  rep <- rep %>% dplyr::mutate(rep_id = new_rep, .before = "wflow_id")
  x %>% dplyr::bind_rows(rep)
}

#' @rdname add_repeat
#' @export
add_repeat.list <- function(x, rep, ...) {
  if (length(rep) == 0L) {
    return(x)
  }
  # Drop any existing calibration once
  if (!is.null(attr(x, "class_thresholds_list", exact = TRUE))) {
    if (nrow(x) > 0L) {
      warning(
        "adding a repeat removes the existing class threshold calibration; ",
        "use 'calib_class_thresh()' again after adding all repeats"
      )
    }
    attr(x, "class_thresholds_list") <- NULL
  }

  # Validate every element and assign sequential rep_ids before a single bind
  if (nrow(x) == 0L) {
    if (!inherits(rep[[1L]], "simple_ensemble")) {
      stop("no method available for this object type")
    }
    ref_best <- attr(rep[[1L]], "best_metric")
    ref_metrics <- attr(rep[[1L]], "metrics")
    ref_wflows <- rep[[1L]]$wflow_id
    attr(x, "best_metric") <- ref_best
    attr(x, "metrics") <- ref_metrics
    next_num <- 1L
  } else {
    ref_best <- attr(x, "best_metric")
    ref_metrics <- attr(x, "metrics")
    ref_wflows <- unique(x$wflow_id)
    next_num <- max(as.integer(substr(x$rep_id, 5L, nchar(x$rep_id)))) + 1L
  }

  tagged <- vector("list", length(rep))
  for (i in seq_along(rep)) {
    ri <- rep[[i]]
    if (!inherits(ri, "simple_ensemble")) {
      stop("no method available for this object type")
    }
    if (attr(ri, "best_metric") != ref_best) {
      stop(
        "the best metric in the repeated ensemble differs ",
        "from the repeat being added"
      )
    }
    if (!setequal(ref_metrics, attr(ri, "metrics"))) {
      stop(
        "the metrics in the repeated ensemble differ from ",
        "the repeat being added"
      )
    }
    if (!setequal(ref_wflows, ri$wflow_id)) {
      stop(
        "the models in the repeated ensemble differ ",
        "from the repeat being added"
      )
    }
    new_rep <- paste0("rep_", sprintf("%02d", next_num + i - 1L))
    tagged[[i]] <- dplyr::mutate(ri, rep_id = new_rep, .before = "wflow_id")
  }
  dplyr::bind_rows(c(list(x), tagged))
}
