# Troubleshooting models that fail

In this vignette, we illustrate how to troubleshoot tuning errors. This
is not a comprehensive list (yet), but rather an attempt to illustrate
how an error can be approached.

## NAs in the data

Several algorithms do not allow NAs. We can generate a problematic
dataset by loading the *Lacerta* dataset, and manually add an NA:

``` r

library(tidysdm)
#> Loading required package: tidymodels
#> ── Attaching packages ────────────────────────────────────── tidymodels 1.5.0 ──
#> ✔ broom        1.0.13     ✔ recipes      1.4.0 
#> ✔ dials        1.4.5      ✔ rsample      1.3.2 
#> ✔ dplyr        1.2.1      ✔ tailor       0.1.0 
#> ✔ ggplot2      4.0.5      ✔ tidyr        1.3.2 
#> ✔ infer        1.1.0      ✔ tune         2.1.0 
#> ✔ modeldata    1.6.0      ✔ workflows    1.3.0 
#> ✔ parsnip      1.7.0      ✔ workflowsets 1.1.1 
#> ✔ purrr        1.3.0      ✔ yardstick    1.5.0
#> ── Conflicts ───────────────────────────────────────── tidymodels_conflicts() ──
#> ✖ purrr::discard() masks scales::discard()
#> ✖ dplyr::filter()  masks stats::filter()
#> ✖ dplyr::lag()     masks stats::lag()
#> ✖ recipes::step()  masks stats::step()
#> Loading required package: spatialsample
lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
  package = "tidysdm"
))

lacerta_thin$bio05[37] <- NA
```

Let us set up a recipe and fit workflow_set

``` r

lacerta_rec <- recipe(lacerta_thin, formula = class ~ .) %>%
  step_rm(all_of(c(
    "bio01", "bio02", "bio03", "bio04", "bio07", "bio08",
    "bio09", "bio10", "bio11", "bio12", "bio14", "bio16",
    "bio17", "bio18", "bio19", "altitude"
  )))

lacerta_models <-
  # create the workflow_set
  workflow_set(
    preproc = list(default = lacerta_rec),
    models = list(
      # the standard glm specs
      glm = sdm_spec_glm(),
      # maxent specs with tuning
      maxent = sdm_spec_maxent()
    ),
    # make all combinations of preproc and models,
    cross = TRUE
  ) %>%
  # tweak controls to store information needed later to create the ensemble
  option_add(control = control_ensemble_grid())
```

``` r

set.seed(100)
lacerta_cv <- spatial_block_cv(lacerta_thin, v = 5)
lacerta_models <-
  lacerta_models %>%
  workflow_map("tune_grid",
    resamples = lacerta_cv, grid = 3,
    metrics = sdm_metric_set(), verbose = TRUE
  )
#> Warning: Using `all_of()` outside of a selecting function was deprecated in tidyselect
#> 1.2.0.
#> ℹ See details at
#>   <https://tidyselect.r-lib.org/reference/faq-selection-context.html>
#> This warning is displayed once per session.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
#> i  No tuning parameters. `fit_resamples()` will be attempted
#> i 1 of 2 resampling: default_glm
#> ✔ 1 of 2 resampling: default_glm (542ms)
#> i 2 of 2 tuning:     default_maxent
#> → A | error:   NA values in data table. Please remove them and rerun.
#> There were issues with some computations   A: x1
#> There were issues with some computations   A: x19
#> There were issues with some computations   A: x24
#> 
#> ✔ 2 of 2 tuning:     default_maxent (1.5s)
```

We can see that the error for maxent is self-explanatory. Also, note
that the error impacts all data splits (technically, `rset` objects):
error A is repeated 12 times (4 splits for 3 hyperparameter values; one
split would have the NA in the testing set, which does not cause an
error in this case).

Prepping the recipe (which trains it on the dataset) can help diagnosing
problems:

``` r

lacerta_prep <- lacerta_rec %>% prep(lacerta_thin)
lacerta_prep
#> 
#> ── Recipe ──────────────────────────────────────────────────────────────────────
#> 
#> ── Inputs
#> Number of variables by role
#> outcome:    1
#> predictor: 20
#> coords:     2
#> 
#> ── Training information
#> Training data contained 448 data points and 1 incomplete row.
#> 
#> ── Operations
#> • Variables removed: bio01, bio02, bio03, bio04, bio07, bio08, ... | Trained
```

Note that, in the training information, we were warned that 1 row was
incomplete. You could use `step_naomit` to deal with this
programmatically, or ascertain why you are generating missing data (we
prefer the latter, as a good SDM pipeline should not generate
observations, presences or pseudoabsences, with missing data).

## Recipes and the response variable

The response variable is treated in a special way in `recipes`, and this
can lead to problems. It is best not to manipulate (e.g. transform
character into factor) the response variable in a recipe, since that
response variable will only be available when we train and test models,
but not when we make projections. If we hard-coded a step in a recipe
that includes the response variable, the model will fit, but then it
will fail when we start making predictions.

Another potential mistake is to remove the response variable when
selecting variables of interest. This can happen if we use `step_select`
to choose variables of interest (**Note** that `step_select()` is now
deprecated in `recipes`; so it is best avoided), and the error is less
than clear:

Let’s load the data and create a recipe with `step_select`:

``` r

lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
  package = "tidysdm"
))
suggested_vars <- c("bio05", "bio06", "bio13", "bio14", "bio15")
lacerta_rec_sel <- recipe(lacerta_thin, formula = class ~ .) %>%
  step_select(all_of(suggested_vars))
#> Warning: `step_select()` was deprecated in recipes 1.3.0.
#> ℹ See `?step_select()` for recommended alternatives.
#> This warning is displayed once per session.
#> Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
#> generated.
```

Now we create the workflow set and fit it:

``` r

lacerta_models <-
  # create the workflow_set
  workflow_set(
    preproc = list(default = lacerta_rec_sel),
    models = list(
      # the standard glm specs
      glm = sdm_spec_glm(),
      # rf specs with tuning
      rf = sdm_spec_rf()
    ),
    # make all combinations of preproc and models,
    cross = TRUE
  ) %>%
  # tweak controls to store information needed later to create the ensemble
  option_add(control = control_ensemble_grid())

set.seed(100)
lacerta_cv <- spatial_block_cv(lacerta_thin, v = 5)
lacerta_models <-
  lacerta_models %>%
  workflow_map("tune_grid",
    resamples = lacerta_cv, grid = 3,
    metrics = sdm_metric_set(), verbose = TRUE
  )
#> i  No tuning parameters. `fit_resamples()` will be attempted
#> i 1 of 2 resampling: default_glm
#> → A | error:   ! `logistic_reg()` was unable to find an outcome.
#>                ℹ Ensure that you have specified an outcome column and that it hasn't been
#>                  removed in pre-processing.
#> ✖ 1 of 2 resampling: default_glm failed with: Error in `$<-`(`*tmp*`, "outcome_names", value = character(0)) :   Assigned data `static$y_name` must be compatible with existing data.✖ Existing data has 1 row.✖ Assigned data has 0 rows.ℹ Row updates require a list value. Do you need `list()` or `as.list()`?Caused by error in `vectbl_recycle_rhs_rows()`:! Can't recycle input of size 0 to size 1.
#> i 2 of 2 tuning:     default_rf
#> i Creating pre-processing data to finalize 1 unknown parameter: "mtry"
#> → A | error:   ! `rand_forest()` was unable to find an outcome.
#>                ℹ Ensure that you have specified an outcome column and that it hasn't been
#>                  removed in pre-processing.
#> ✖ 2 of 2 tuning:     default_rf failed with: Error in `$<-`(`*tmp*`, "outcome_names", value = character(0)) :   Assigned data `static$y_name` must be compatible with existing data.✖ Existing data has 1 row.✖ Assigned data has 0 rows.ℹ Row updates require a list value. Do you need `list()` or `as.list()`?Caused by error in `vectbl_recycle_rhs_rows()`:! Can't recycle input of size 0 to size 1.
```

The errors are not very intuitive. However, all models have failed for
all algorithms, which suggests that the problem lies with the data
preparation side (either the data themselves, or what we did with the
recipe).

Ideally, you should have already had a look at your data (with `summary`
or `glimpse`). So, in this case, we know that the data are fine. Whilst
prepping (and sometimes baking) the recipe is generally informative for
predictor variables, it is hard to diagnose problems with the outcome
variable in a recipe. Prepping will not show anything obvious:

``` r

lacerta_prep_sel <- lacerta_rec_sel %>% prep(lacerta_thin)
lacerta_prep_sel
#> 
#> ── Recipe ──────────────────────────────────────────────────────────────────────
#> 
#> ── Inputs
#> Number of variables by role
#> outcome:    1
#> predictor: 20
#> coords:     2
#> 
#> ── Training information
#> Training data contained 448 data points and no incomplete rows.
#> 
#> ── Operations
#> • Variables selected: bio05, bio06, bio13, bio14, bio15 | Trained
```

In this case, it is a process of exclusion. Everything seems fine, but
the models don’t work. Then ask yourself if the outcome variable might
be problematic. As a general rule, we have found it easier to rely on
`step_rm` to remove variables (e.g. correlated variables highlighted by
[`tidysdm::filter_collinear()`](https://evolecolgroup.github.io/tidysdm/dev/reference/filter_collinear.md)).

## Using the desired formula with GAM

General Additive Models have an unusual syntax, as the user has to
define which variables are fitted with splines. `tidysdm` has some
functions to simplify this process, assuming that the user just wants to
fit a standard smooth to every continuous predictor.

``` r

lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
  package = "tidysdm"
))

lacerta_rec <- recipe(lacerta_thin, formula = class ~ .) %>%
  step_rm(all_of(c(
    "bio01", "bio02", "bio03", "bio04", "bio07", "bio08",
    "bio09", "bio10", "bio11", "bio12", "bio14", "bio16",
    "bio17", "bio18", "bio19", "altitude"
  )))

lacerta_models <-
  # create the workflow_set
  workflow_set(
    preproc = list(default = lacerta_rec),
    models = list(
      # the standard glm specs
      glm = sdm_spec_glm(),
      # the standard gam specs
      gam = sdm_spec_gam()
    ),
    # make all combinations of preproc and models,
    cross = TRUE
  ) %>%
  # set formula for gams
  update_workflow_model("default_gam",
    spec = sdm_spec_gam(),
    formula = gam_formula(lacerta_rec)
  ) %>%
  # tweak controls to store information needed later to create the ensemble
  option_add(control = control_ensemble_grid())
```

``` r

set.seed(100)
lacerta_cv <- spatial_block_cv(lacerta_thin, v = 5)
lacerta_models <-
  lacerta_models %>%
  workflow_map("tune_grid",
    resamples = lacerta_cv, grid = 3,
    metrics = sdm_metric_set(), verbose = TRUE
  )
#> i  No tuning parameters. `fit_resamples()` will be attempted
#> i 1 of 2 resampling: default_glm
#> ✔ 1 of 2 resampling: default_glm (473ms)
#> i  No tuning parameters. `fit_resamples()` will be attempted
#> i 2 of 2 resampling: default_gam
#> ✔ 2 of 2 resampling: default_gam (825ms)
```

Note that the step of defining a formula is incompatible with using
`step_cor` in a recipe. `step_cor` removes correlated variables in
recipes, using a similar algorithm to `filter_collinear` using method
`cor_caret`. However, the algorithm is fitted to each data split when
cross-validating. This means that different variables will eventually be
presented to the model when it is fitted for each split, leading to an
error as there will be a mismatch between the formula and the available
variables. This is a known issue of how GAMs are implemented in
`tidymodels`.

## When only some splits fail

In the examples above, all the splits used for cross-validation of a
given algorithms failed. However, it is also possible that failures
occur only on some splits for certain algorithms (technically, a
specific `rsplit` within certain `workflows`). When this type of problem
occurs, it is best to extract the problematic workflow, and potentially
investigate fitting it to the specific `rsplit`.

We generate a problematic dataset by subsampling the lacerta dataset:

``` r

lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
  package = "tidysdm"
))
set.seed(8)
lacerta_thin <- lacerta_thin[sample(
  seq_len(nrow(lacerta_thin)),
  nrow(lacerta_thin) / 7
), ]

lacerta_rec <- recipe(lacerta_thin, formula = class ~ .) %>%
  step_rm(all_of(c(
    "bio01", "bio02", "bio03", "bio04", "bio07", "bio08",
    "bio09", "bio10", "bio11", "bio12", "bio14", "bio16",
    "bio17", "bio18", "bio19", "altitude"
  )))

lacerta_models <-
  # create the workflow_set
  workflow_set(
    preproc = list(default = lacerta_rec),
    models = list(
      # the standard glm specs
      glm = sdm_spec_glm(),
      # the standard gam specs
      gam = sdm_spec_gam(),
      # rf specs with tuning
      rf = sdm_spec_rf()
    ),
    # make all combinations of preproc and models,
    cross = TRUE
  ) %>%
  # set formula for gams
  update_workflow_model("default_gam",
    spec = sdm_spec_gam(),
    formula = gam_formula(lacerta_rec)
  ) %>%
  # tweak controls to store information needed later to create the ensemble
  option_add(control = control_ensemble_grid())
```

We then create 3 folds and attempt to fit the models:

``` r

set.seed(100)
lacerta_cv <- spatial_block_cv(lacerta_thin, v = 3)
lacerta_models <-
  lacerta_models %>%
  workflow_map("tune_grid",
    resamples = lacerta_cv, grid = 3,
    metrics = sdm_metric_set(), verbose = TRUE
  )
#> i  No tuning parameters. `fit_resamples()` will be attempted
#> i 1 of 3 resampling: default_glm
#> ✔ 1 of 3 resampling: default_glm (305ms)
#> i  No tuning parameters. `fit_resamples()` will be attempted
#> i 2 of 3 resampling: default_gam
#> → A | warning: boyce_cont: only 2 distinct window(s) with presences left, fewer than `min_windows` (3); returning NA. The predictions take too few distinct values for the Boyce index to be informative.
#> There were issues with some computations   A: x1
#> → B | warning: Fitting terminated with step failure - check results carefully
#> There were issues with some computations   A: x1There were issues with some computations   A: x1   B: x1
#> There were issues with some computations   A: x2   B: x2
#> 
#> ✔ 2 of 3 resampling: default_gam (1.9s)
#> i 3 of 3 tuning:     default_rf
#> i Creating pre-processing data to finalize 1 unknown parameter: "mtry"
#> ✔ 3 of 3 tuning:     default_rf (822ms)
```

We see that one of the folds gives us an error when using GAMs. The
error (“Fitting terminated with step failure - check results carefully”)
comes from the gam function in the package `mgcv`. A quick search on
[Cross
Validated](https://stats.stackexchange.com/questions/576273/gam-model-warning-message-step-failure-in-theta-estimation)
gives us an idea of where this error comes from.

We start by extracting the results of the gam fits:

``` r

gam_results <- extract_workflow_set_result(lacerta_models, id = "default_gam")
gam_results
#> # Resampling results
#> # 3-fold spatial block cross-validation 
#> # A tibble: 3 × 5
#>   splits          id    .metrics         .notes           .predictions     
#>   <list>          <chr> <list>           <list>           <list>           
#> 1 <split [44/20]> Fold1 <tibble [3 × 4]> <tibble [1 × 4]> <tibble [20 × 5]>
#> 2 <split [42/22]> Fold2 <tibble [3 × 4]> <tibble [0 × 4]> <tibble [22 × 5]>
#> 3 <split [42/22]> Fold3 <tibble [3 × 4]> <tibble [2 × 4]> <tibble [22 × 5]>
#> 
#> There were issues with some computations:
#> 
#>   - Warning(s) x1: Fitting terminated with step failure - check results carefully
#>   - Warning(s) x2: boyce_cont: only 2 distinct window(s) with presences left, fewer ...
#> 
#> Run `show_notes(.Last.tune.result)` for more information.
```

We can

We see that, in the `.notes` column, the third item is not empty (it
does not have zero rows). We can check that it indeed contains the error
that we wanted:

``` r

gam_results$.notes
#> [[1]]
#> # A tibble: 1 × 4
#>   location type    note                                               trace     
#>   <chr>    <chr>   <chr>                                              <list>    
#> 1 internal warning boyce_cont: only 2 distinct window(s) with presen… <rlng_trc>
#> 
#> [[2]]
#> # A tibble: 0 × 4
#> # ℹ 4 variables: location <chr>, type <chr>, note <chr>, trace <list>
#> 
#> [[3]]
#> # A tibble: 2 × 4
#>   location                    type    note                            trace     
#>   <chr>                       <chr>   <chr>                           <list>    
#> 1 preprocessor 1/1, model 1/1 warning Fitting terminated with step f… <rlng_trc>
#> 2 internal                    warning boyce_cont: only 2 distinct wi… <rlng_trc>
```

We can now get the problematic data split, and extract the training
data:

``` r

problem_split <- gam_results$splits[3][[1]]
summary(training(problem_split))
#>         class             geometry      bio01            bio02       
#>  presence  : 9   POINT        :42   Min.   : 8.071   Min.   : 6.441  
#>  background:33   epsg:NA      : 0   1st Qu.:13.337   1st Qu.: 9.085  
#>                  +proj=aea ...: 0   Median :14.095   Median : 9.617  
#>                                     Mean   :14.378   Mean   : 9.562  
#>                                     3rd Qu.:16.348   3rd Qu.:10.501  
#>                                     Max.   :18.111   Max.   :11.812  
#>      bio03           bio04           bio05           bio06       
#>  Min.   :35.42   Min.   :328.5   Min.   :21.78   Min.   :-1.773  
#>  1st Qu.:38.38   1st Qu.:448.2   1st Qu.:26.35   1st Qu.: 1.782  
#>  Median :39.66   Median :542.8   Median :27.87   Median : 3.930  
#>  Mean   :40.21   Mean   :514.5   Mean   :27.70   Mean   : 3.847  
#>  3rd Qu.:42.16   3rd Qu.:575.3   3rd Qu.:29.55   3rd Qu.: 5.830  
#>  Max.   :45.22   Max.   :632.9   Max.   :33.67   Max.   : 8.189  
#>      bio07           bio08            bio09            bio10      
#>  Min.   :16.25   Min.   : 2.869   Min.   : 4.931   Min.   :15.20  
#>  1st Qu.:21.44   1st Qu.: 9.068   1st Qu.:18.296   1st Qu.:19.41  
#>  Median :25.09   Median :11.886   Median :20.130   Median :21.21  
#>  Mean   :23.85   Mean   :11.388   Mean   :19.049   Mean   :21.04  
#>  3rd Qu.:26.35   3rd Qu.:13.130   3rd Qu.:21.747   3rd Qu.:21.90  
#>  Max.   :27.89   Max.   :17.972   Max.   :25.226   Max.   :25.42  
#>      bio11            bio12            bio13            bio14        
#>  Min.   : 1.946   Min.   : 427.3   Min.   : 67.46   Min.   : 0.5818  
#>  1st Qu.: 6.910   1st Qu.: 619.9   1st Qu.: 88.27   1st Qu.: 5.8488  
#>  Median : 8.587   Median : 787.6   Median :113.22   Median :17.1192  
#>  Mean   : 8.512   Mean   : 851.0   Mean   :119.20   Mean   :21.2875  
#>  3rd Qu.:10.861   3rd Qu.:1048.6   3rd Qu.:140.62   3rd Qu.:33.9175  
#>  Max.   :12.220   Max.   :1635.6   Max.   :225.94   Max.   :73.6455  
#>      bio15           bio16           bio17            bio18       
#>  Min.   :19.97   Min.   :162.4   Min.   : 15.27   Min.   : 21.43  
#>  1st Qu.:28.79   1st Qu.:237.4   1st Qu.: 31.06   1st Qu.: 39.05  
#>  Median :51.30   Median :313.5   Median : 83.41   Median : 89.86  
#>  Mean   :47.22   Mean   :330.5   Mean   : 89.03   Mean   :103.76  
#>  3rd Qu.:62.45   3rd Qu.:394.5   3rd Qu.:134.01   3rd Qu.:167.66  
#>  Max.   :77.00   Max.   :635.7   Max.   :246.88   Max.   :259.10  
#>      bio19          altitude      
#>  Min.   :108.6   Min.   :  20.12  
#>  1st Qu.:182.5   1st Qu.: 108.54  
#>  Median :291.3   Median : 283.16  
#>  Mean   :299.2   Mean   : 372.83  
#>  3rd Qu.:374.5   3rd Qu.: 592.46  
#>  Max.   :634.3   Max.   :1300.63
```

In this case, there is nothing too obvious that leads to the error (an
important check is to make sure that you have enough presences in a
split; too few presences will generally lead to errors; you can use
`tidysdm::check_split_balance()` to investigate split balance ).

We can now extract the workflow and refit it to the split to confirm
that we have isolated the problem:

``` r

gam_workflow <- extract_workflow(lacerta_models, id = "default_gam")
faulty_gam <- fit(gam_workflow, training(problem_split))
#> Warning in newton(lsp = lsp, X = G$X, y = G$y, Eb = G$Eb, UrS = G$UrS, L = G$L,
#> : Fitting terminated with step failure - check results carefully
```

The next step would be to dig deeper into the data, trying to understand
whether there are some outliers that are problematic. The specific steps
will depend on the algorithm that is giving problems. Note that some
algorithms, such as GAMs, tend to be fragile with small datasets.

## Further reading

The [`tidysdm` website](https://evolecolgroup.github.io/tidysdm/) has
further articles, available only online: an [application with
palaeodata](https://evolecolgroup.github.io/tidysdm/articles/a1_palaeodata_application.html),
and [examples of additional tidymodels
features](https://evolecolgroup.github.io/tidysdm/articles/a2_tidymodels_additions.html),
such as categorical predictors, explaining models with DALEX and
stacking.
