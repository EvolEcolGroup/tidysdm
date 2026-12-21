# Thin point dataset to have 1 observation per raster cell per time slice

This function thins a dataset so that only one observation per cell per
time slice is retained. We use a raster with layers as time slices to
define the data cube on which thinning is enforced (see details below on
how time should be formatted).

## Usage

``` r
thin_by_cell_time(
  data,
  raster,
  coords = NULL,
  time_col = "time",
  lubridate_fun = c,
  drop_na = TRUE,
  agg_fact = NULL
)
```

## Arguments

- data:

  An [`sf::sf`](https://r-spatial.github.io/sf/reference/sf.html) data
  frame, or a data frame with coordinate variables. These can be defined
  in `coords`, unless they have standard names (see details below).

- raster:

  A
  [`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  or `stars` object that defined the grid with layers corresponding to
  the time slices (times should be set as either `POSIXct`, `Date` or
  `"years"`, see
  [`terra::time()`](https://rspatial.github.io/terra/reference/time.html)
  for details), or a
  [`terra::SpatRasterDataset`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  where the first dataset will be used (again, times for that dataset
  should be set as either `POSIXct`, `Date` or `"years"`).

- coords:

  a vector of length two giving the names of the "x" and "y"
  coordinates, as found in `data`. If left to NULL, the function will
  try to guess the columns based on standard names `c("x", "y")`,
  `c("X","Y")`, `c("longitude", "latitude")`, or `c("lon", "lat")`

- time_col:

  The name of the column with time; if time is not a lubridate object,
  use `lubridate_fun` to provide a function that can be used to convert
  appropriately

- lubridate_fun:

  function to convert the time column into a lubridate object

- drop_na:

  boolean on whether locations that are NA in the raster should be
  dropped.

- agg_fact:

  positive integer. Aggregation factor expressed as number of cells in
  each direction (horizontally and vertically). Or two integers
  (horizontal and vertical aggregation factor) or three integers (when
  also aggregating over layers). Defaults to NULL, which implies no
  aggregation (i.e. thinning is done on the grid of `raster`)

## Value

An object of class
[`sf::sf`](https://r-spatial.github.io/sf/reference/sf.html) or
[`data.frame`](https://rdrr.io/r/base/data.frame.html), the same as
"data".

## Details

Further spatial thinning can be achieved by aggregating cells in the
raster before thinning, as achieved by setting `agg_fact` \> 1
(aggregation works in a manner equivalent to
[`terra::aggregate()`](https://rspatial.github.io/terra/reference/aggregate.html)).
Note that if `data` is an `sf` object, the function will transform the
coordinates to the same projection as the `raster` (recommended); if
`data` is a data.frame, it is up to the user to ensure that the
coordinates are in the correct units.

## Examples

``` r
# a small raster with three time steps
grid_raster <- terra::rast(matrix(1:64, ncol = 8, byrow = TRUE),
  extent = terra::ext(c(-2, 2, -2, 2)), crs = "lonlat"
)
grid_raster <- c(grid_raster, grid_raster, grid_raster)
terra::time(grid_raster) <- as.Date(
  c("2000-01-01", "2010-01-01", "2020-01-01")
)
# presences with their dates
locations <- data.frame(
  lon = c(0.8, 1.9, 0.7, 0.4, 0.45),
  lat = c(1.3, -1.8, -0.9, 1.2, 1.25),
  time = lubridate::ymd(c(
    "2000-03-01", "2010-06-01", "2010-07-01", "2020-01-01", "2020-02-01"
  ), tz = "UTC")
)
# keep one presence per cell and time step
thin_by_cell_time(locations, raster = grid_raster, coords = c("lon", "lat"))
#>   lon  lat       time
#> 1 0.8  1.3 2000-03-01
#> 2 1.9 -1.8 2010-06-01
#> 3 0.7 -0.9 2010-07-01
#> 4 0.4  1.2 2020-01-01
```
