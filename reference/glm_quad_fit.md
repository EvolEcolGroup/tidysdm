# Fit a quadratic logistic GLM

Internal wrapper around
[`stats::glm()`](https://rdrr.io/r/stats/glm.html) used by the
`"glm_quad"` engine of
[`parsnip::logistic_reg()`](https://parsnip.tidymodels.org/reference/logistic_reg.html)
(created by `sdm_spec_glm(quadratic = TRUE)`). Numeric predictors with
more than two unique non-missing values are expanded using
[`stats::poly()`](https://rdrr.io/r/stats/poly.html) of degree 2;
factors and binary (0/1) predictors remain linear terms.

## Usage

``` r
glm_quad_fit(
  formula,
  data,
  weights = NULL,
  raw = FALSE,
  family = stats::binomial,
  ...
)
```

## Arguments

- formula:

  a model formula defining the outcome and predictors

- data:

  a data.frame containing the outcome and predictors

- weights:

  optional numeric vector of case weights

- raw:

  logical; passed to
  [`stats::poly()`](https://rdrr.io/r/stats/poly.html)

- family:

  a family object passed to
  [`stats::glm()`](https://rdrr.io/r/stats/glm.html), defaulting to
  [stats::binomial](https://rdrr.io/r/stats/family.html)

- ...:

  additional arguments passed to
  [`stats::glm()`](https://rdrr.io/r/stats/glm.html)

## Value

a fitted [stats::glm](https://rdrr.io/r/stats/glm.html) object
