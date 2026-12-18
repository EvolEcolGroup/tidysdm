# Find threshold that gives a target sensitivity

This is an internal function returns the threshold to turn probabilities
into binary classes for a given target sensitivity, i.e. the highest
threshold for which the sensitivity is at least equal to the target.

## Usage

``` r
optim_thresh_sens(presences, absences, sens_target)
```

## Arguments

- presences:

  Probabilities for presences.

- absences:

  Provabilities for absences

- sens_target:

  the target sensitivity

## Value

the probability threshold for the event
