# tidysdm: Species Distribution Models with Tidymodels

Fit species distribution models (SDMs) using the 'tidymodels' framework,
which provides a standardised interface to define models and process
their outputs. 'tidysdm' expands 'tidymodels' by providing methods for
spatial objects, models and metrics specific to SDMs, as well as a
number of specialised functions to process occurrences for contemporary
and palaeo datasets. The full functionalities of the package are
described in Leonardi et al. (2024)
[doi:10.1111/2041-210X.14406](https://doi.org/10.1111/2041-210X.14406) .

## Learning tidysdm

Start with the overview vignette,
[`vignette("tidysdm", package = "tidysdm")`](https://evolecolgroup.github.io/tidysdm/dev/articles/tidysdm.md),
a step-by-step tutorial on fitting SDMs to contemporary species data.
Further articles are on the package website
(<https://evolecolgroup.github.io/tidysdm/>), and two of them are only
available there:

- [Application with
  palaeodata](https://evolecolgroup.github.io/tidysdm/articles/a1_palaeodata_application.html):
  SDMs for time-scattered (palaeontological, archaeozoological,
  archaeological) data.

- [Examples of additional tidymodels
  features](https://evolecolgroup.github.io/tidysdm/articles/a2_tidymodels_additions.html):
  categorical predictors, explaining models with DALEX, initial splits
  with a test set, stacking and more.

- Troubleshooting models that fail, also installed with the package:
  [`vignette("a3_troubleshooting", package = "tidysdm")`](https://evolecolgroup.github.io/tidysdm/dev/articles/a3_troubleshooting.md).

## See also

Useful links:

- <https://github.com/EvolEcolGroup/tidysdm>

- <https://evolecolgroup.github.io/tidysdm/>

- Report bugs at <https://github.com/EvolEcolGroup/tidysdm/issues>

## Author

**Maintainer**: Andrea Manica <am315@cam.ac.uk>

Authors:

- Andrea Manica <am315@cam.ac.uk>

- Michela Leonardi

- Margherita Colucci

- Andrea Vittorio Pozzi

- Eleanor M.L. Scerri

Other contributors:

- Ben Tupper \[contributor\]

- Ondrej Pelanek \[contributor\]
