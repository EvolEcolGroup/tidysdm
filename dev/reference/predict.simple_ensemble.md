# Predict for a simple ensemble set

Predict for a new dataset by using a simple ensemble. Predictions from
individual models (i.e. workflows) are combined according to `fun`: if a
weighted function is used (`weighted_mean` or `weighted_median`),
weights are based on the metric in `metric_thresh` when it is provided,
or on the metric used to tune models in the ensemble (see
[`simple_ensemble`](https://evolecolgroup.github.io/tidysdm/dev/reference/simple_ensemble.md))
otherwise.

## Usage

``` r
# S3 method for class 'simple_ensemble'
predict(
  object,
  new_data = NULL,
  type = "prob",
  fun = "mean",
  metric_thresh = NULL,
  class_thresh = NULL,
  members = FALSE,
  ...
)
```

## Arguments

- object:

  an simple_ensemble object

- new_data:

  a data frame in which to look for variables with which to predict. If
  `NULL`, the predictors from the first workflow in the ensemble are
  used; note that this only makes sense if all workflows have the same
  predictors.

- type:

  the type of prediction, "prob" or "class".

- fun:

  string defining the aggregating function. It can take values `mean`,
  `median`, `weighted_mean`, `weighted_median` and `none`. It is
  possible to combine multiple functions, except for "none". If it is
  set to "none", only the individual member predictions are returned
  (this automatically sets `member` to TRUE). Weights are based on the
  metric in `metric_thresh` when it is provided, or on the metric used
  to tune models in the ensemble (see
  [`simple_ensemble`](https://evolecolgroup.github.io/tidysdm/dev/reference/simple_ensemble.md))
  otherwise; the weights are proportional to the metric values (so, a
  model with a metric that is 10% higher than another model will have a
  weight that is 10% higher).

- metric_thresh:

  a vector of length 2 giving a metric and its threshold, which will be
  used to prune which models in the ensemble will be used for the
  prediction. The 'metrics' need to have been computed when the workflow
  was tuned. When a weighted function (`weighted_mean` or
  `weighted_median`) is used, this metric is also used to compute the
  weights. Examples are `c("accuracy", 0.8)` or `c("boyce_cont", 0.7)`.

- class_thresh:

  probability threshold used to convert probabilities into classes. It
  can be a number (between 0 and 1), or a character metric (currently
  "tss_max", "kap_max", or "sensitivity"). For sensitivity, an
  additional target value is passed along as a second element of a
  vector, e.g. c("sensitivity",0.8).

- members:

  boolean defining whether individual predictions for each member should
  be added to the ensemble prediction. The columns for individual
  members have the name of the workflow a a prefix, separated by "."
  from the usual column names of the predictions.

- ...:

  not used in this method.

## Value

a tibble of predictions

## Examples

``` r
lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
  package = "tidysdm"
))
head(predict(lacerta_ensemble, new_data = lacerta_thin))
#>        mean
#> 1 0.6156922
#> 2 0.5810859
#> 3 0.5966579
#> 4 0.3804660
#> 5 0.3849438
#> 6 0.5492309
# several summary functions at once
head(predict(lacerta_ensemble,
  new_data = lacerta_thin,
  fun = c("mean", "median")
))
#>        mean    median
#> 1 0.6156922 0.6581988
#> 2 0.5810859 0.6195970
#> 3 0.5966579 0.6208221
#> 4 0.3804660 0.3863517
#> 5 0.3849438 0.3933512
#> 6 0.5492309 0.5187401
```
