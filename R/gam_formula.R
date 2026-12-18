#' Create a formula for gam
#'
#' This function takes the formula from a recipe, and turns numeric predictors
#' into smooths with a given k (other predictors, such as factors, are included
#' as linear terms). This formula can be passed to a workflow or
#' workflow set when fitting a gam.
#' @param object a [recipes::recipe], already trained
#' @param k the *k* value for the smooth
#' @returns a formula
#' @examples
#' lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
#'   package = "tidysdm"
#' ))
#' lacerta_rec <- recipe(lacerta_thin, formula = class ~ .)
#' gam_formula(lacerta_rec)
#' gam_formula(lacerta_rec, k = 5)
#' @export
gam_formula <- function(object, k = 10) {
  prepped <- if (recipes::fully_trained(object)) {
    object
  } else {
    recipes::prep(object)
  }
  base_formula <- stats::formula(prepped)
  predictors <- rsample::form_pred(base_formula)
  # Check predictor types in prepped term_info (handles derived columns such as
  # those from step_pca() or step_dummy())
  term_info <- prepped$term_info
  predictors_type <- term_info$type[match(predictors, term_info$variable)]
  is_num <- !is.na(
    vapply(predictors_type, function(tbl) match("numeric", tbl), integer(1))
  )
  predictors_numeric <- predictors[is_num]
  # Keep binary (0/1) derived numeric columns (e.g. from step_dummy()) linear
  # when retained training data are available
  if (length(predictors_numeric) > 0L && isTRUE(prepped$retain)) {
    juiced <- recipes::juice(prepped, dplyr::all_of(predictors_numeric))
    has_spread <- vapply(
      juiced,
      function(col) length(unique(col[!is.na(col)])) > 2L,
      logical(1)
    )
    predictors_numeric <- predictors_numeric[has_spread]
  }
  if (length(predictors_numeric) > 0L) {
    num_names <- vapply(
      predictors_numeric,
      function(nm) deparse1(as.name(nm), backtick = TRUE),
      character(1)
    )
    rhs <- paste0("s(", num_names, ", k = ", k, ")", collapse = " + ")
  } else {
    stop(
      "there are no numeric predictors; a gam does not really ",
      "make much sense..."
    )
  }
  # other predictors are added as linear terms
  predictors_linear <- predictors[!predictors %in% predictors_numeric]
  if (length(predictors_linear) > 0L) {
    lin_names <- vapply(
      predictors_linear,
      function(nm) deparse1(as.name(nm), backtick = TRUE),
      character(1)
    )
    rhs <- paste(c(rhs, lin_names), collapse = " + ")
  }
  resp_name <- deparse1(as.name(form_resp(base_formula)), backtick = TRUE)
  stats::formula(paste(resp_name, "~", rhs))
}

#' Get the response variable from a formula
#'
#' This is the counterpart of [rsample::form_pred].
#'
#' Note: this might not behave well with functions such as log(y). But neither
#' does [rsample::form_pred].
#'
#' modified from
# nolint start
#' https://stackoverflow.com/questions/13217322/how-to-reliably-get-dependent-variable-name-from-formula-object
# nolint end
#' @param x a formula
#' @returns character the name of the response
#' @keywords internal
form_resp <- function(x) {
  if (attr(stats::terms(x), which = "response")) {
    all.vars(x)[1]
  } else {
    NULL
  }
}
