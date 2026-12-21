# Make predictions for a whole raster

This function allows to use a raster as data to make predictions from a
variety of `tidymodels` objects, such as
[`simple_ensemble`](https://evolecolgroup.github.io/tidysdm/dev/reference/simple_ensemble.md)
or
[`stacks::stacks`](https://stacks.tidymodels.org/reference/stacks.html)

## Usage

``` r
predict_raster(object, raster, ...)

# Default S3 method
predict_raster(object, raster, filename = "", n = 4, ...)

# S3 method for class 'simple_ensemble'
predict_raster(
  object,
  raster,
  filename = "",
  n = 4,
  type = "prob",
  fun = "mean",
  metric_thresh = NULL,
  class_thresh = NULL,
  members = FALSE,
  ...
)

# S3 method for class 'repeat_ensemble'
predict_raster(
  object,
  raster,
  filename = "",
  n = 4,
  type = "prob",
  fun = "mean",
  class_fun = c("majority", "prop"),
  metric_thresh = NULL,
  class_thresh = NULL,
  by_repeat = FALSE,
  ...
)
```

## Arguments

- object:

  the `tidymodels` object of interest

- raster:

  the
  [`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  or `stars` with the input data. It has to include levels with the same
  names as the variables used in `object`

- ...:

  parameters to be passed to the standard
  [`predict()`](https://rdrr.io/r/stats/predict.html) function for the
  appropriate object type (e.g. `metric_thresh`, `class_thresh` or
  `fun`). See the documentation of the relevant
  [`predict()`](https://rdrr.io/r/stats/predict.html) method for
  possible parameters (e.g.
  [`predict.simple_ensemble()`](https://evolecolgroup.github.io/tidysdm/dev/reference/predict.simple_ensemble.md)).

- filename:

  the name of the output file raster file; this is only needed to save
  large rasters, and can be left blank for rasters that can be kept in
  memory. The file has the layer names, categories and time of the
  returned raster.

- n:

  positive integer indicating how many copies the data may be in memory
  at any point in time (it defaults to 4). This is used to determine
  whether rasters can be processed in one go, or in chunks. If you get
  an out of memory error, increase `n`. See
  [`terra::writeStart()`](https://rspatial.github.io/terra/reference/readwrite.html)
  for more details.

- type, fun, class_fun, metric_thresh, class_thresh, members, by_repeat:

  arguments passed to
  [`predict.simple_ensemble()`](https://evolecolgroup.github.io/tidysdm/dev/reference/predict.simple_ensemble.md)
  or
  [`predict.repeat_ensemble()`](https://evolecolgroup.github.io/tidysdm/dev/reference/predict.repeat_ensemble.md).

## Value

a
[`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
(or `stars` if that is the input) with the predictions

## Examples

``` r
climate_future <- terra::readRDS(
  system.file("extdata/lacerta_climate_future_10m.rds", package = "tidysdm")
)
pred_future <- predict_raster(lacerta_ensemble, climate_future)
pred_future
#> class       : SpatRaster
#> size        : 49, 87, 1  (nrow, ncol, nlyr)
#> resolution  : 0.1666667, 0.1666667  (x, y)
#> extent      : -10.66667, 3.833333, 36, 44.16667  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326)
#> source(s)   : memory
#> name        :     mean
#> min value   : 0.056627
#> max value   : 0.557296
#> time (years): 2090-00-00
# binary predictions, with a threshold chosen to maximise TSS
lacerta_ensemble <- calib_class_thresh(lacerta_ensemble,
  class_thresh = "tss_max", metric_thresh = c("boyce_cont", 0.7)
)
predict_raster(lacerta_ensemble, climate_future,
  type = "class", class_thresh = "tss_max",
  metric_thresh = c("boyce_cont", 0.7)
)
#> class       : SpatRaster
#> size        : 49, 87, 1  (nrow, ncol, nlyr)
#> resolution  : 0.1666667, 0.1666667  (x, y)
#> extent      : -10.66667, 3.833333, 36, 44.16667  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326)
#> source(s)   : memory
#> categories  : class
#> name        : binary_mean
#> min value   :    presence
#> max value   :  background
#> time (years): 2090-00-00
```
