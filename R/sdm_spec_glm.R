#' Model specification for a GLM for SDM
#'
#' This function returns a [parsnip::model_spec] for a Generalised Linear Model
#' to be used as a classifier of presences and absences in Species Distribution
#' Model.
#'
#' When `quadratic = FALSE` (the default), a standard additive linear logistic
#' GLM is fitted via `stats::glm()`. When `quadratic = TRUE`, every numeric
#' predictor with more than two unique values is expanded into a degree-2
#' polynomial at fit time (leaving factors and binary indicator columns as
#' linear terms), allowing unimodal niche responses while sharing a single
#' recipe across models in a [workflowsets::workflow_set()]. Orthogonal
#' polynomials (`stats::poly(x, degree = 2, raw = FALSE)`) are used by default
#' for numerical stability on unscaled environmental predictors; set
#' `raw = TRUE` to use raw polynomial terms.
#'
#' @param ... parameters to be passed to [parsnip::logistic_reg()] to customise
#'   the model. See the help of that function for details.
#' @param quadratic logical; if `TRUE`, fit a quadratic GLM expanding each
#'   continuous numeric predictor with a degree-2 polynomial. Defaults to
#'   `FALSE`.
#' @param raw logical; only used when `quadratic = TRUE`. If `FALSE` (default),
#'   use orthogonal polynomials (`stats::poly(..., raw = FALSE)`); if `TRUE`,
#'   use raw polynomials (`stats::poly(..., raw = TRUE)`).
#' @param tune character defining the tuning strategy. As there are no
#'   hyperparameters to tune in a *glm*, the only valid option is "none". This
#'   parameter is present for consistency with other `sdm_spec_*` functions, but
#'   it does nothing in this case.
#' @returns a [parsnip::model_spec] of the model.
#' @examples
#' my_spec_glm <- sdm_spec_glm()
#' my_spec_glm_quad <- sdm_spec_glm(quadratic = TRUE)
#' @export
#' @family "sdm model specifications"

sdm_spec_glm <- function(..., quadratic = FALSE, raw = FALSE, tune = "none") {
  tune <- rlang::arg_match(tune)
  if (!is.logical(quadratic) || length(quadratic) != 1L || is.na(quadratic)) {
    stop("`quadratic` must be a single logical value (TRUE or FALSE)")
  }
  if (!is.logical(raw) || length(raw) != 1L || is.na(raw)) {
    stop("`raw` must be a single logical value (TRUE or FALSE)")
  }
  if (quadratic) {
    parsnip::logistic_reg(...) %>%
      parsnip::set_engine(engine = "glm_quad", raw = raw) %>%
      parsnip::set_mode("classification")
  } else {
    parsnip::logistic_reg(...) %>% # model type
      parsnip::set_engine(engine = "glm") %>% # model engine
      parsnip::set_mode("classification") # model mode
  }
}

#' Fit a quadratic logistic GLM
#'
#' Internal wrapper around [stats::glm()] used by the `"glm_quad"` engine of
#' [parsnip::logistic_reg()] (created by `sdm_spec_glm(quadratic = TRUE)`).
#' Numeric predictors with more than two unique non-missing values are expanded
#' using [stats::poly()] of degree 2; factors and binary (0/1) predictors remain
#' linear terms.
#'
#' @param formula a model formula defining the outcome and predictors
#' @param data a data.frame containing the outcome and predictors
#' @param weights optional numeric vector of case weights
#' @param raw logical; passed to [stats::poly()]
#' @param family a family object passed to [stats::glm()], defaulting to
#'   [stats::binomial]
#' @param ... additional arguments passed to [stats::glm()]
#' @returns a fitted [stats::glm] object
#' @keywords internal
#' @export
glm_quad_fit <- function(formula,
                         data,
                         weights = NULL,
                         raw = FALSE,
                         family = stats::binomial,
                         ...) {
  # Expand formula against data at fit time so recipes with step_cor() or
  # step_dummy() are handled per fold
  tt <- stats::terms(formula, data = data)
  resp <- form_resp(tt)
  term_labels <- attr(tt, "term.labels")

  # Wrap continuous numeric predictors (> 2 unique values) in degree-2 poly()
  rhs_terms <- vapply(
    term_labels,
    function(term) {
      # terms() backtick-quotes non-syntactic column names (e.g. "`bio 1`")
      clean_term <- gsub("^`|`$", "", term)
      if (clean_term %in% names(data)) {
        col <- data[[clean_term]]
        nm <- deparse1(as.name(clean_term), backtick = TRUE)
        if (is.numeric(col) && length(unique(col[!is.na(col)])) > 2L) {
          sprintf(
            "stats::poly(%s, degree = 2L, raw = %s)",
            nm,
            if (isTRUE(raw)) "TRUE" else "FALSE"
          )
        } else {
          nm
        }
      } else {
        # Preserve any user-specified interaction or transformed term as-is
        term
      }
    },
    character(1)
  )

  # Preserve any formula offset() terms excluded from term.labels
  off_idx <- attr(tt, "offset")
  if (!is.null(off_idx)) {
    vars_expr <- as.list(attr(tt, "variables"))[-1L]
    off_terms <- vapply(
      vars_expr[off_idx],
      function(e) deparse1(e, backtick = TRUE),
      character(1)
    )
    rhs_terms <- c(rhs_terms, off_terms)
  }

  resp_nm <- deparse1(as.name(resp), backtick = TRUE)
  has_intercept <- !identical(attr(tt, "intercept"), 0L)
  if (length(rhs_terms) > 0L) {
    rhs <- paste(rhs_terms, collapse = " + ")
    if (!has_intercept) {
      rhs <- paste(rhs, "- 1")
    }
  } else {
    rhs <- if (has_intercept) "1" else "0"
  }
  quad_formula <- stats::as.formula(
    paste(resp_nm, "~", rhs),
    env = environment(formula)
  )

  if (is.null(weights)) {
    stats::glm(formula = quad_formula, data = data, family = family, ...)
  } else {
    do.call(
      stats::glm,
      c(
        list(
          formula = quad_formula,
          data = data,
          weights = weights,
          family = family
        ),
        list(...)
      )
    )
  }
}

# Register the glm_quad engine on parsnip::logistic_reg at package load time
#' @keywords internal
make_glm_quad <- function() {
  parsnip::set_model_engine(
    model = "logistic_reg",
    mode = "classification",
    eng = "glm_quad"
  )
  parsnip::set_dependency("logistic_reg", eng = "glm_quad", pkg = "stats")
  parsnip::set_dependency("logistic_reg", eng = "glm_quad", pkg = "tidysdm")

  parsnip::set_fit(
    model = "logistic_reg",
    eng = "glm_quad",
    mode = "classification",
    value = list(
      interface = "formula",
      protect = c("formula", "data", "weights"),
      func = c(pkg = "tidysdm", fun = "glm_quad_fit"),
      defaults = list(family = rlang::expr(stats::binomial))
    )
  )

  parsnip::set_encoding(
    model = "logistic_reg",
    eng = "glm_quad",
    mode = "classification",
    options = list(
      predictor_indicators = "traditional",
      compute_intercept = TRUE,
      remove_intercept = TRUE,
      allow_sparse_x = FALSE
    )
  )

  parsnip::set_pred(
    model = "logistic_reg",
    eng = "glm_quad",
    mode = "classification",
    type = "class",
    value = list(
      pre = NULL,
      post = function(x, object) {
        unname(ifelse(x >= 0.5, object$lvl[2], object$lvl[1]))
      },
      func = c(fun = "predict"),
      args = list(
        object = quote(object$fit),
        newdata = quote(new_data),
        type = "response"
      )
    )
  )

  parsnip::set_pred(
    model = "logistic_reg",
    eng = "glm_quad",
    mode = "classification",
    type = "prob",
    value = list(
      pre = NULL,
      post = function(x, object) {
        res <- tibble::tibble(v1 = 1 - x, v2 = x)
        colnames(res) <- object$lvl
        res
      },
      func = c(fun = "predict"),
      args = list(
        object = quote(object$fit),
        newdata = quote(new_data),
        type = "response"
      )
    )
  )

  parsnip::set_pred(
    model = "logistic_reg",
    eng = "glm_quad",
    mode = "classification",
    type = "raw",
    value = list(
      pre = NULL,
      post = NULL,
      func = c(fun = "predict"),
      args = list(
        object = quote(object$fit),
        newdata = quote(new_data)
      )
    )
  )
}
