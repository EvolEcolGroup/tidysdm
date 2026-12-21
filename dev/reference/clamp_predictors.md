# Clamp the predictors to match values in training set

This function clamps the environmental variables in a
[`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
or
[`terra::SpatRasterDataset`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
so that their minimum and maximum values do not exceed the range in the
training dataset.

## Usage

``` r
clamp_predictors(x, training, .col, use_na)

# Default S3 method
clamp_predictors(x, training, .col, use_na)

# S3 method for class 'stars'
clamp_predictors(x, ...)

# S3 method for class 'SpatRaster'
clamp_predictors(x, training, .col, use_na = FALSE)

# S3 method for class 'SpatRasterDataset'
clamp_predictors(x, training, .col, use_na = FALSE)
```

## Arguments

- x:

  a
  [`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html),
  `stars` or
  [`terra::SpatRasterDataset`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  to clamp.

- training:

  the training dataset (a
  [`data.frame`](https://rdrr.io/r/base/data.frame.html) or a
  [`sf::sf`](https://r-spatial.github.io/sf/reference/sf.html) object.

- .col:

  the column containing the presences (optional). If specified, it is
  excluded from the clamping.

- use_na:

  a boolean determining whether values outside the range of the training
  dataset are removed (set to NA). If FALSE (the default), values
  outside the training range are replaced with the extremes of the
  training range.

- ...:

  additional arguments specific to a given object type

## Value

a
[`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
or
[`terra::SpatRasterDataset`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
clamped to the ranges in `training`

## Examples

``` r
lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
  package = "tidysdm"
))
climate_future <- terra::readRDS(
  system.file("extdata/lacerta_climate_future_10m.rds", package = "tidysdm")
)
# keep only the predictors in the raster
lacerta_train <- lacerta_thin %>%
  dplyr::select(dplyr::all_of(c("class", names(climate_future))))
climate_clamped <- clamp_predictors(climate_future,
  training = lacerta_train, .col = class
)
climate_clamped
#> class       : SpatRaster
#> size        : 49, 87, 4  (nrow, ncol, nlyr)
#> resolution  : 0.1666667, 0.1666667  (x, y)
#> extent      : -10.66667, 3.833333, 36, 44.16667  (xmin, xmax, ymin, ymax)
#> coord. ref. : lon/lat WGS 84 (EPSG:4326)
#> source(s)   : memory
#> names       :     bio15,     bio05,      bio13,    bio06
#> min values  : 17.189848, 25.700001,  31.139425,       -5
#> max values  :      76.5, 35.563572, 249.788528, 8.785973
#> time (years): 2090-00-00
```
