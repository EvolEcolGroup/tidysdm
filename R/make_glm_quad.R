# function to register the glm_quad engine of parsnip::logistic_reg (used by
# sdm_spec_glm(quadratic = TRUE)); no coverage is computed for this function,
# as it is registered before the package is loaded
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
