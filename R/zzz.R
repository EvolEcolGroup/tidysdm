.onLoad <- function(libname, pkgname) {
  # This defines maxent and glm_quad in the parsnip model database
  current <- parsnip::get_model_env()
  # only set the model/engine if it does not exist yet
  # this allows to use devtools::load_all() repeatedly
  if (!any(current$models == "maxent")) {
    make_maxent()
  }
  glm_engines <- parsnip::get_from_env("logistic_reg")
  if (!any(glm_engines$engine == "glm_quad")) {
    make_glm_quad()
  }
}

# bogus function to avoid xgboost warning
xgboost_dummy <- function() {
  xgboost::xgb.get.config()
}
