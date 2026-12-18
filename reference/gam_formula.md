# Create a formula for gam

This function takes the formula from a recipe, and turns numeric
predictors into smooths with a given k (other predictors, such as
factors, are included as linear terms). This formula can be passed to a
workflow or workflow set when fitting a gam.

## Usage

``` r
gam_formula(object, k = 10)
```

## Arguments

- object:

  a
  [recipes::recipe](https://recipes.tidymodels.org/reference/recipe.html),
  already trained

- k:

  the *k* value for the smooth

## Value

a formula

## Examples

``` r
lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
  package = "tidysdm"
))
lacerta_rec <- recipe(lacerta_thin, formula = class ~ .)
gam_formula(lacerta_rec)
#> class ~ s(bio01, k = 10) + s(bio02, k = 10) + s(bio03, k = 10) + 
#>     s(bio04, k = 10) + s(bio05, k = 10) + s(bio06, k = 10) + 
#>     s(bio07, k = 10) + s(bio08, k = 10) + s(bio09, k = 10) + 
#>     s(bio10, k = 10) + s(bio11, k = 10) + s(bio12, k = 10) + 
#>     s(bio13, k = 10) + s(bio14, k = 10) + s(bio15, k = 10) + 
#>     s(bio16, k = 10) + s(bio17, k = 10) + s(bio18, k = 10) + 
#>     s(bio19, k = 10) + s(altitude, k = 10)
#> <environment: 0x5596d984c4f0>
gam_formula(lacerta_rec, k = 5)
#> class ~ s(bio01, k = 5) + s(bio02, k = 5) + s(bio03, k = 5) + 
#>     s(bio04, k = 5) + s(bio05, k = 5) + s(bio06, k = 5) + s(bio07, 
#>     k = 5) + s(bio08, k = 5) + s(bio09, k = 5) + s(bio10, k = 5) + 
#>     s(bio11, k = 5) + s(bio12, k = 5) + s(bio13, k = 5) + s(bio14, 
#>     k = 5) + s(bio15, k = 5) + s(bio16, k = 5) + s(bio17, k = 5) + 
#>     s(bio18, k = 5) + s(bio19, k = 5) + s(altitude, k = 5)
#> <environment: 0x5596d9c78448>
```
