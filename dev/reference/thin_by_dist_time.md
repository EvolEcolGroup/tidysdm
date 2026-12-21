# Thin points dataset based on geographic and temporal distance

This function thins a dataset so that only observations that have a
distance from each other greater than "dist_min" in space and
"interval_min" in time are retained.

## Usage

``` r
thin_by_dist_time(
  data,
  dist_min,
  interval_min,
  coords = NULL,
  time_col = "time",
  lubridate_fun = c,
  dist_method = c("great_circle", "euclidean")
)
```

## Arguments

- data:

  An [`sf::sf`](https://r-spatial.github.io/sf/reference/sf.html) data
  frame, or a data frame with coordinate variables. These can be defined
  in `coords`, unless they have standard names (see details below).

- dist_min:

  Minimum distance between points (in units appropriate for the
  projection, or meters for lonlat data).

- interval_min:

  Minimum time interval between points, in days.

- coords:

  A vector of length two giving the names of the "x" and "y"
  coordinates, as found in `data`. If left to NULL, the function will
  try to guess the columns based on standard names `c("x", "y")`,
  `c("X","Y")`, `c("longitude", "latitude")`, or `c("lon", "lat")`

- time_col:

  The name of the column with time; if time is not a lubridate object,
  use `lubridate_fun` to provide a function that can be used to convert
  appropriately

- lubridate_fun:

  function to convert the time column into a lubridate object

- dist_method:

  method to compute distance, either "euclidean" or "great_circle".
  Defaults to "great_circle", which is more accurate but takes slightly
  longer.

## Value

An object of class
[`sf::sf`](https://r-spatial.github.io/sf/reference/sf.html) or
[`data.frame`](https://rdrr.io/r/base/data.frame.html), the same as
"data".

## Details

Geographic distances are measured in the appropriate units for the
projection used. In case of raw latitude and longitude (e.g. as provided
in a data.frame), the crs is set to WGS84, and units are set to meters.
Time interval are estimated in days. Note that for very long time
period, the simple conversion x years = 365 \* x days might lead to
slightly shorter intervals than expected, as it ignores leap years. The
function
[`y2d()`](https://evolecolgroup.github.io/tidysdm/dev/reference/y2d.md)
provides a closer approximation.

This function an algorithm analogous to `spThin`, with the exception
that neighbours are defined in terms of both space and time.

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
# remove presences closer than 20 km and one year
set.seed(123)
thin_by_dist_time(locations,
  dist_min = km2m(20), interval_min = 365,
  coords = c("lon", "lat")
)
#>    lon   lat       time
#> 1 0.80  1.30 2000-03-01
#> 2 1.90 -1.80 2010-06-01
#> 3 0.70 -0.90 2010-07-01
#> 5 0.45  1.25 2020-02-01
```
