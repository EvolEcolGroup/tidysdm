# Control wrappers

Supply these light wrappers as the `control` argument in a
[`tune::tune_grid()`](https://tune.tidymodels.org/reference/tune_grid.html),
[`tune::tune_bayes()`](https://tune.tidymodels.org/reference/tune_bayes.html),
or
[`tune::fit_resamples()`](https://tune.tidymodels.org/reference/fit_resamples.html)
call to return the needed elements for use in an ensemble. These
functions will return the appropriate control grid to ensure that
assessment set predictions and information on model specifications and
preprocessors, is supplied in the resampling results object!

To integrate ensemble settings with your existing control settings, note
that these functions just call the appropriate `tune::control_*`
function with `save_pred = TRUE, save_workflow = TRUE` by default, and
forward any additional arguments via `...` (for example
`parallel_over = "everything"` or `pkgs = "tidysdm"`). Setting
`save_pred = FALSE` reduces memory use and serialization overhead when
only building
[`simple_ensemble()`](https://evolecolgroup.github.io/tidysdm/dev/reference/simple_ensemble.md)
or
[`repeat_ensemble()`](https://evolecolgroup.github.io/tidysdm/dev/reference/repeat_ensemble.md)
objects (out-of-fold predictions are only needed for `stacks` or
[`tune::collect_predictions()`](https://tune.tidymodels.org/reference/collect_predictions.html)).

These wrappers are equivalent to the ones used in the `stacks` package.

## Usage

``` r
control_ensemble_grid(save_pred = TRUE, save_workflow = TRUE, ...)

control_ensemble_resamples(save_pred = TRUE, save_workflow = TRUE, ...)

control_ensemble_bayes(save_pred = TRUE, save_workflow = TRUE, ...)
```

## Arguments

- save_pred:

  A logical for whether out-of-sample predictions should be saved.
  Defaults to `TRUE`.

- save_workflow:

  A logical for whether the workflow should be appended to the output.
  Defaults to `TRUE` (required by
  [`add_member()`](https://evolecolgroup.github.io/tidysdm/dev/reference/add_member.md)).

- ...:

  Additional arguments passed to
  [`tune::control_grid()`](https://tune.tidymodels.org/reference/control_grid.html),
  [`tune::control_resamples()`](https://tune.tidymodels.org/reference/control_grid.html),
  or
  [`tune::control_bayes()`](https://tune.tidymodels.org/reference/control_bayes.html).

## Value

A
[tune::control_grid](https://tune.tidymodels.org/reference/control_grid.html),
[tune::control_bayes](https://tune.tidymodels.org/reference/control_bayes.html),
or
[tune::control_resamples](https://tune.tidymodels.org/reference/control_grid.html)
object.

## See also

See the vignettes for examples of these functions used in context.

## Examples

``` r
# keep the predictions and the workflows, as needed to build an ensemble
control_ensemble_grid()
#> Grid/resamples control object
#>   `verbose`: FALSE
#>   `allow_par`: TRUE
#>   `extract`: NULL
#>   `save_pred`: TRUE
#>   `pkgs`: NULL
#>   `save_workflow`: TRUE
#>   `event_level`: "first"
#>   `parallel_over`: NULL
#>   `backend_options`: NULL
#>   `workflow_size`: 100
control_ensemble_resamples()
#> Grid/resamples control object
#>   `verbose`: FALSE
#>   `allow_par`: TRUE
#>   `extract`: NULL
#>   `save_pred`: TRUE
#>   `pkgs`: NULL
#>   `save_workflow`: TRUE
#>   `event_level`: "first"
#>   `parallel_over`: NULL
#>   `backend_options`: NULL
#>   `workflow_size`: 100
control_ensemble_bayes()
#> Bayes control object
#>   `verbose`: FALSE
#>   `verbose_iter`: FALSE
#>   `allow_par`: TRUE
#>   `no_improve`: 10
#>   `uncertain`: Inf
#>   `seed`: 68444
#>   `extract`: NULL
#>   `save_pred`: TRUE
#>   `time_limit`: NA
#>   `pkgs`: NULL
#>   `save_workflow`: TRUE
#>   `save_gp_scoring`: FALSE
#>   `event_level`: "first"
#>   `parallel_over`: NULL
#>   `backend_options`: NULL
#>   `workflow_size`: 100
```
