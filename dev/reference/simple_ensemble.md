# Simple ensemble

A simple ensemble is a collection of workflows for which predictions
will be combined in a simple way (e.g. by taking either the mean or
median). Usually these workflows will consists each of the best version
of a given model algorithm following tuning based on a chosen metric
(note that the metric is defined when tuning the workflows, it can not
be changed at this stage). The workflows are fitted to the full training
dataset before making predictions.

## Usage

``` r
simple_ensemble(...)
```

## Arguments

- ...:

  not used, this function just creates an empty `simple_ensemble`
  object. Members are added with
  [`add_member()`](https://evolecolgroup.github.io/tidysdm/dev/reference/add_member.md)

## Value

an empty `simple_ensemble`. This is a tibble with columns:

- `wflow_id`: the name of the workflows for which the best model was
  chosen

- `workflow`: the trained workflow objects

- `metrics`: metrics based on the crossvalidation resampling used to
  tune the models

## Examples

``` r
# an empty simple ensemble, to which members are added with add_member()
# (here the glm and cart workflows of a workflow set)
two_class_ens <- simple_ensemble() %>%
  add_member(workflowsets::two_class_res[c(1, 2, 4, 5), ],
    metric = "roc_auc"
  )
two_class_ens
#> A simple_ensemble of models
#> 
#> Members:
#> • none_cart
#> • none_glm
#> • yj_trans_cart
#> • yj_trans_glm
#> 
#> Available metrics:
#> • accuracy
#> • roc_auc
#> 
#> Metric used to tune workflows:
#> • roc_auc
```
