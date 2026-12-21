# Repeat ensemble

An ensemble based multiple sets of pseudoabsences/background. This
object is a collection (list) of
[`simple_ensemble`](https://evolecolgroup.github.io/tidysdm/dev/reference/simple_ensemble.md)
objects for which predictions will be combined in a simple way (e.g. by
taking either the mean or median). Each
[`simple_ensemble`](https://evolecolgroup.github.io/tidysdm/dev/reference/simple_ensemble.md)
contains the best version of a each given model type following turning;
all simple ensembles will need to have the same metric estimated during
the cross-validation process.

## Usage

``` r
repeat_ensemble(...)
```

## Arguments

- ...:

  not used, this function just creates an empty `repeat_ensemble`
  object. Repeats are added with
  [`add_repeat()`](https://evolecolgroup.github.io/tidysdm/dev/reference/add_repeat.md)

## Value

an empty `repeat_ensemble`

## Examples

``` r
# an empty repeat ensemble, to which repeats are added with add_repeat()
rep_ens <- repeat_ensemble() %>%
  add_repeat(list(lacerta_ensemble, lacerta_ensemble))
rep_ens
#> A repeat_ensemble of models
#> 
#> Number of repeats:
#> • 2
#> 
#> Members:
#> • default_glm
#> • default_rf
#> • default_gbm
#> • default_maxent
#> 
#> Available metrics:
#> • boyce_cont
#> • roc_auc
#> • tss_max
#> 
#> Metric used to tune workflows:
#> • boyce_cont
```
