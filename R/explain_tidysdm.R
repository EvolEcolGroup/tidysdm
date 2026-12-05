#' Create explainer from your tidysdm ensembles.
#'
#' DALEX is designed to explore and explain the behaviour of Machine Learning
#' methods. This function creates a DALEX explainer (see [DALEX::explain()]),
#' which can then be queried by multiple functions from the DALEX package to
#' create explanations of the model.
#'
#' By default, the response variable is extracted form the ensemble object. Note
#' that, if the response variable is passed directly, `y` should be a factor
#' with presence as a reference level. To check that `y` is formatted correctly,
#' use [check_sdm_presence()]. The response is passed to DALEX as a numeric
#' vector, with 1 for presences and 0 for absences (or background), as expected
#' by the DALEX loss functions for classification (e.g. for computing variable
#' importance). For this reason, `predict_function_target_column`
#' uses by default the first column of the prediction output, which is assumed
#' to be the presence class.
#' @param model object - a model to be explained
#' @param data data.frame or matrix - data which will be used to calculate the
#'   explanations. If not provided, then it will be extracted from the model.
#'   Data should be passed without a target column (this shall be provided as
#'   the \code{y} argument). NOTE: If the target variable is present in the
#'   \code{data}, some of the functionalities may not work properly.
#' @param y a factor with the response, with presences as the reference level
#'   (it will be converted to 1 for presences and 0 for absences). If provided,
#'   then it shall have the same size as \code{data}
#' @param predict_function function that takes two arguments: model and new data
#'   and returns a numeric vector with predictions.   By default it is
#'   \code{yhat}.
#' @param predict_function_target_column Character or numeric containing either
#'   column name or column number in the model prediction object of the class
#'   that should be considered as positive (i.e. the class that is associated
#'   with probability 1). If NULL, the first column of the output will be taken
#'   for binary classification.
#' @param residual_function function that takes four arguments: model, data,
#'   target vector y and predict function (optionally). It should return a
#'   numeric vector with model residuals for given data. If not provided,
#'   response residuals (\eqn{y-\hat{y}}) are calculated. By default it is
#'   \code{residual_function_default}.
#' @param ... other parameters
#' @param label character - the name of the model. By default it's extracted
#'   from the 'class' attribute of the model
#' @param verbose logical. If TRUE (default) then diagnostic messages will be
#'   printed
#' @param precalculate logical. If TRUE (default) then \code{predicted_values}
#'   and \code{residual} are calculated when explainer is created. This will
#'   happen also if \code{verbose} is TRUE. Set both \code{verbose} and
#'   \code{precalculate} to FALSE to omit calculations.
#' @param colorize logical. If TRUE (default) then \code{WARNINGS},
#'   \code{ERRORS} and \code{NOTES} are colorized. Will work only in the R
#'   console. Now by default it is \code{FALSE} while knitting and \code{TRUE}
#'   otherwise.
#' @param model_info a named list (\code{package}, \code{version}, \code{type})
#'   containing information about model. If \code{NULL}, \code{DALEX} will seek
#'   for information on its own.
#' @param type type of a model, only \code{classification} is supported.
#' @param by_workflow boolean determining whether a list of explainer, one per
#'   model, should be returned instead of a single explainer for the ensemble
#' @return explainer object `DALEX::explain` ready to work with DALEX
#' @export
#' @examplesIf rlang::is_installed("RhpcBLASctl")
#' \dontshow{
#' data.table::setDTthreads(2)
#' RhpcBLASctl::blas_set_num_threads(2)
#' RhpcBLASctl::omp_set_num_threads(2)
#' }
#' \donttest{
#' # using the whole ensemble
#' lacerta_explainer <- explain_tidysdm(tidysdm::lacerta_ensemble)
#' # by workflow
#' explainer_list <- explain_tidysdm(tidysdm::lacerta_ensemble,
#'   by_workflow = TRUE
#' )
#' }
explain_tidysdm <- function(model,
                            data,
                            y,
                            predict_function,
                            predict_function_target_column,
                            residual_function,
                            ...,
                            label,
                            verbose,
                            precalculate,
                            colorize,
                            model_info,
                            type,
                            by_workflow) {
  UseMethod("explain_tidysdm", object = model)
}

#' @rdname explain_tidysdm
#' @export
explain_tidysdm.default <- function(
  model,
  data = NULL,
  y = NULL,
  predict_function = NULL,
  predict_function_target_column = NULL,
  residual_function = NULL,
  ...,
  label = NULL,
  verbose = TRUE,
  precalculate = TRUE,
  colorize = !isTRUE(getOption("knitr.in.progress")),
  model_info = NULL,
  type = "classification",
  by_workflow = FALSE
) {
  stop("no method defined for this object type")
}

#' @rdname explain_tidysdm
#' @export
explain_tidysdm.simple_ensemble <- function(
  model,
  data = NULL,
  y = NULL,
  predict_function = NULL,
  predict_function_target_column = NULL,
  residual_function = NULL,
  ...,
  label = NULL,
  verbose = TRUE,
  precalculate = TRUE,
  colorize = !isTRUE(getOption("knitr.in.progress")),
  model_info = NULL,
  type = "classification",
  by_workflow = FALSE
) {
  if (by_workflow) {
    explain_simple_ens_by_wkflow(
      model = model,
      data = data,
      y = y,
      predict_function = predict_function,
      predict_function_target_column = predict_function_target_column,
      residual_function = residual_function,
      weights = NULL,
      label = label,
      verbose = verbose,
      precalculate = precalculate,
      colorize = colorize,
      model_info = model_info,
      type = type
    )
  } else {
    explain_simple_ensemble(
      model = model,
      data = data,
      y = y,
      predict_function = predict_function,
      predict_function_target_column = predict_function_target_column,
      residual_function = residual_function,
      weights = NULL,
      label = label,
      verbose = verbose,
      precalculate = precalculate,
      colorize = colorize,
      model_info = model_info,
      type = type
    )
  }
}

#' @rdname explain_tidysdm
#' @export
explain_tidysdm.repeat_ensemble <- function(
  model,
  data = NULL,
  y = NULL,
  predict_function = NULL,
  predict_function_target_column = NULL,
  residual_function = NULL,
  ...,
  label = NULL,
  verbose = TRUE,
  precalculate = TRUE,
  colorize = !isTRUE(getOption("knitr.in.progress")),
  model_info = NULL,
  type = "classification",
  by_workflow = FALSE
) {
  # we change the names of the workflows to combine with the repeat ids
  model$wflow_id <- paste(model$rep_id, model$wflow_id, sep = ".")
  class(model)[1] <- "simple_ensemble"
  explain_tidysdm(
    model = model,
    data = data,
    y = y,
    predict_function = predict_function,
    predict_function_target_column = predict_function_target_column,
    residual_function = residual_function,
    ...,
    label = label,
    verbose = verbose,
    precalculate = precalculate,
    colorize = colorize,
    model_info = model_info,
    type = type,
    by_workflow = by_workflow
  )
}

explain_simple_ensemble <- function(
  model,
  data = NULL,
  y = NULL,
  predict_function = NULL,
  predict_function_target_column = NULL,
  residual_function = NULL,
  ...,
  label = NULL,
  verbose = TRUE,
  precalculate = TRUE,
  colorize = !isTRUE(getOption("knitr.in.progress")),
  model_info = NULL,
  type = "classification"
) {
  if (type != "classification") {
    stop("type has to be classification for a tidysdm ensemble")
  }
  mold1 <- if (is.null(data) || is.null(y)) {
    workflows::extract_mold(model$workflow[[1L]])
  } else {
    NULL
  }
  if (is.null(data)) {
    if (is.null(model$workflow[[1L]]$pre$actions$recipe$recipe$steps)) {
      data <- mold1$predictors
    } else {
      stop(
        "your recipe contains steps; please provide a copy of the ",
        "original dataset as 'data' argument"
      )
    }
  }
  if (is.null(y)) {
    y <- presence_to_binary(mold1$outcomes[[1L]])
  } else {
    # ideally we would use check_sdm_presence to make sure that the response
    # variable is properly formatted (and not just a factor) the error message
    # suggests as much. However, this would require passing info on column and
    # presence level, which leads to a proliferation of parameters
    if (!is.factor(y)) {
      stop("y should be a factor with presences as reference levels")
    } else {
      y <- presence_to_binary(y)
    }
  }
  if (is.null(predict_function)) {
    predict_function <- predict_ensemble_mean_vec
  }

  # if predict_function_target_column is NULL, set it to 1
  # (which is the presence class)
  if (is.null(predict_function_target_column)) {
    predict_function_target_column <- 1
  }

  DALEX::explain(
    model = model,
    data = data,
    y = y,
    predict_function = predict_function,
    predict_function_target_column = predict_function_target_column,
    residual_function = residual_function,
    weights = NULL,
    label = label,
    verbose = verbose,
    precalculate = precalculate,
    colorize = colorize,
    model_info = model_info,
    type = type
  )
}

# method for model info to work on simple ensemble
#' @importFrom DALEX model_info
#' @export
#' @method model_info simple_ensemble
model_info.simple_ensemble <- function(model, is_multiclass = FALSE, ...) {
  if (is_multiclass) {
    stop("tidysdm simple_ensembles can not be multiclass")
  }
  package <- "tidysdm"
  type <- "classification"
  ver <- try(as.character(utils::packageVersion(package)),
    silent = TRUE
  )
  if (inherits(ver, "try-error")) {
    ver <- "Unknown"
  }
  model_info <- list(package = package, ver = ver, type = type)
  class(model_info) <- "model_info"
  model_info
}

# method for model info to work on simple ensemble
#' @importFrom DALEX model_info
#' @export
#' @method model_info repeat_ensemble
model_info.repeat_ensemble <- function(model, is_multiclass = FALSE, ...) {
  if (is_multiclass) {
    stop("tidysdm repeat_ensembles can not be multiclass")
  }
  package <- "tidysdm"
  type <- "classification"
  ver <- try(as.character(utils::packageVersion(package)),
    silent = TRUE
  )
  if (inherits(ver, "try-error")) {
    ver <- "Unknown"
  }
  model_info <- list(package = package, ver = ver, type = type)
  class(model_info) <- "model_info"
  model_info
}


explain_simple_ens_by_wkflow <- function(
  model,
  data = NULL,
  y = NULL,
  predict_function = NULL,
  predict_function_target_column = NULL,
  residual_function = NULL,
  ...,
  label = NULL,
  verbose = TRUE,
  precalculate = TRUE,
  colorize = !isTRUE(getOption("knitr.in.progress")),
  model_info = NULL,
  type = "classification"
) {
  if (type != "classification") {
    stop("type has to be classification for a tidysdm ensemble")
  }

  if (!requireNamespace("DALEXtra", quietly = TRUE)) {
    stop(
      "to use this function, first install package 'DALEXtra' with\n",
      "install.packages('DALEXtra')"
    )
  }

  if (is.null(predict_function_target_column)) {
    predict_function_target_column <- 1
  }
  y_bin <- if (!is.null(y) && is.factor(y)) presence_to_binary(y) else y

  n_wf <- nrow(model)
  explainer_list <- vector("list", n_wf)
  for (i in seq_len(n_wf)) {
    mold_i <- if (is.null(data) || is.null(y)) {
      workflows::extract_mold(model$workflow[[i]])
    } else {
      NULL
    }
    if (is.null(data)) {
      if (is.null(model$workflow[[i]]$pre$actions$recipe$recipe$steps)) {
        data_train <- mold_i$predictors
      } else {
        stop(
          "your recipe contains steps; please provide a copy of the ",
          "original dataset as data argument"
        )
      }
    } else {
      data_train <- data
    }
    data_response <- if (is.null(y)) {
      presence_to_binary(mold_i$outcomes[[1L]])
    } else {
      y_bin
    }

    explainer_list[[i]] <-
      DALEXtra::explain_tidymodels(
        model$workflow[[i]],
        data = data_train,
        y = data_response,
        predict_function = predict_function,
        predict_function_target_column = predict_function_target_column,
        residual_function = residual_function,
        label = model$wflow_id[[i]],
        verbose = verbose,
        precalculate = precalculate,
        colorize = colorize,
        model_info = model_info,
        type = "classification"
      )
  }
  explainer_list
}

# Fast top-level predict function for DALEX explainers (no captured local frame)
predict_ensemble_mean_vec <- function(model, newdata) {
  rowMeans(predict_workflows_prob_mat(model$workflow, new_data = newdata)$mat)
}

# convert a response factor into the numeric 0/1 vector expected by DALEX,
# where 1 is the presence (the first level of the factor) and 0 is used for
# absences or background points
presence_to_binary <- function(x) {
  as.numeric(as.integer(x) == 1L)
}
