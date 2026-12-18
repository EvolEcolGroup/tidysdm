# Compute overlap metrics of the two niches

This function computes overlap metrics between two rasters: Schoener's D
and Warren's I (based on the Hellinger distance).

## Usage

``` r
niche_overlap(x, y, method = c("Schoener", "Hellinger"))
```

## Arguments

- x:

  a
  [terra::SpatRaster](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  with a single layer

- y:

  a
  [terra::SpatRaster](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  with a single layer

- method:

  a string (or vector of strings) taking values "Schoener" (for D) and
  "Hellinger" (for I)

## Value

a list of overlap metrics, with slots *D* and *I* (depending on
`method`)

## Details

Only the cells where both `x` and `y` have values are used (as in
`dismo::nicheOverlap()`), so that both metrics compare the two niches
over the same cells. The values of each raster are scaled to sum to 1
over those cells, giving \\p_x\\ and \\p_y\\ in each cell. If either
raster sums to zero over those cells (or they share no cells), the
overlap is undefined, and an error is raised.

- `"Schoener"`: Schoener's D, \\1 - \frac{1}{2} \sum \|p_x - p_y\|\\
  (Schoener 1968; Warren et al. 2008), from 0 (no overlap) to 1
  (identical niches).

- `"Hellinger"`: Warren's I, \\1 - H^2 / 2\\, with \\H = \sqrt{\sum
  (\sqrt{p_x} - \sqrt{p_y})^2}\\ (the Hellinger distance as defined by
  Warren et al. 2008, from 0 to \\\sqrt{2}\\), from 0 (no overlap) to 1
  (identical niches). I equals \\\sum \sqrt{p_x p_y}\\.

The formula of I published by Warren et al. (2008) was incorrect: it
gave \\I = 1 - H / 2\\, which ranges from \\1 - 1 / \sqrt{2}\\ (about
0.29) to 1. The corrected formula, \\I = 1 - H^2 / 2\\ (Warren 2010;
Rödder and Engler 2011), is the one used here and in ENMTools, `dismo`
and `ecospat`. Versions of `tidysdm` up to 1.0.4 computed \\1 - H /
\sqrt{2}\\ instead, which also ranges from 0 to 1 but gives different
values (0.5 where I is 0.75). When `x` and `y` have missing values in
the same cells, those values are \\1 - \sqrt{1 - I}\\; when they do not,
earlier versions also scaled each raster over its own cells, so their
values cannot be converted.

## References

Rödder, D. & Engler, J.O. (2011) Quantitative metrics of overlaps in
Grinnellian niches: advances and possible drawbacks. Global Ecology and
Biogeography 20: 915-927.
[doi:10.1111/j.1466-8238.2011.00659.x](https://doi.org/10.1111/j.1466-8238.2011.00659.x)

Schoener, T.W. (1968) The Anolis lizards of Bimini: resource
partitioning in a complex fauna. Ecology 49: 704-726.
[doi:10.2307/1935534](https://doi.org/10.2307/1935534)

Warren, D.L., Glor, R.E. & Turelli M. (2008) Environmental niche
equivalency versus conservativism: quantitative approaches to niche
evolution. Evolution 62: 2868-2883.
[doi:10.1111/j.1558-5646.2008.00482.x](https://doi.org/10.1111/j.1558-5646.2008.00482.x)

Warren, D.L. (2010) Error in I metric (but don't panic!). ENMTools blog,
7 September 2010. <https://enmtools.blogspot.com/2010/09/>

## Examples

``` r
climate_present <- terra::readRDS(
  system.file("extdata/lacerta_climate_present_10m.rds", package = "tidysdm")
)
climate_future <- terra::readRDS(
  system.file("extdata/lacerta_climate_future_10m.rds", package = "tidysdm")
)
pred_present <- predict_raster(lacerta_ensemble, climate_present)
pred_future <- predict_raster(lacerta_ensemble, climate_future)
niche_overlap(pred_present, pred_future)
#> $D
#> [1] 0.9193049
#> 
#> $I
#> [1] 0.9946346
#> 
niche_overlap(pred_present, pred_future, method = "Hellinger")
#> $I
#> [1] 0.9946346
#> 
```
