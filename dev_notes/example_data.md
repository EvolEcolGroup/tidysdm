# tidysdm: example data and how to regenerate them

The example datasets in `data/` and `inst/extdata/` are built by the overview
vignette, `vignettes/tidysdm.Rmd`, run with `create_sample_data <- TRUE` in
its setup chunk. The scripts in `data-raw/make_data/` that once built them are
obsolete (each says so in its header). Last regenerated on 2026-12-06
(branch `refit_examples`, version 1.0.4.9011).

## What the vignette writes

With `create_sample_data <- TRUE` (which sets `download_data <- TRUE`), the
vignette downloads the GBIF presences (rgbif, cleaned with
CoordinateCleaner) and WorldClim through pastclim, and writes:

| File | Chunk | Used by |
|---|---|---|
| `data/lacerta.rda` | after `download_presences` | everything |
| `inst/extdata/lacerta_land_mask.rds` | `land_mask_save` | overview vignette |
| `data/lacertidae_background.rda` | after `projection_background` (the download chunks are `eval=FALSE`: it re-saves the packaged copy) | overview vignette |
| `inst/extdata/lacerta_climate_present_10m.rds` | after `load_climate` | vignettes, tests, examples |
| `inst/extdata/lacerta_thin_all_vars.rds` | after the climate extraction | 9 test files, a2, a3, `check_splits_balance()` example |
| `data/lacerta_ensemble.rda` | after the ensemble | a2 (DALEX), examples, tests |
| `inst/extdata/lacerta_climate_future_10m.rds` | after the future climate | vignettes, tests |
| `data/lacerta_rep_ens.rda` | after the repeat ensemble | examples, tests |

When `create_sample_data` is `FALSE` (as on CRAN and the website), the
overview vignette still fits its models live, from the packaged presences and
rasters; only `lacerta_thin_all_vars.rds` and the two ensembles are not used
by it.

## How to regenerate them

1. On a branch from `dev`, install the branch into its own library
   (`git archive HEAD | tar -x -C <src>`, then
   `R CMD INSTALL --library=<lib> <src>`), with CoordinateCleaner, rgbif,
   readr and usethis available.
2. Set `create_sample_data <- TRUE` in the setup chunk (temporarily), then
   render from the repository root with the branch's library first:
   `R_LIBS=<lib> Rscript -e "rmarkdown::render('vignettes/tidysdm.Rmd', output_dir = '<out>', intermediates_dir = '<out>/tmp')"`.
   It writes into the checkout (paths are relative to `vignettes/`). It took
   81 s on laptopX1 (WorldClim already downloaded).
3. Restore the setup chunk (`git checkout vignettes/tidysdm.Rmd`).
4. Compare every rewritten file with the committed one (content, not bytes:
   `all.equal()` for data, names, geometry, values and time for rasters;
   members, `collect_metrics()` and `predict_raster()` for the ensembles).
   Keep the committed file when the content is the same, so that the
   history does not grow with identical binaries.
5. Install the working tree, with the regenerated files, into a new library
   (copy it without `.git`, e.g. `rsync -a --exclude .git`, since
   `git archive HEAD` would leave out the uncommitted files), and run the
   tests, examples and all vignettes with it, in fresh R processes: the
   vignettes read the installed files through `system.file()`, and tests
   and vignettes that read `lacerta_thin_all_vars.rds` depend on its exact
   rows. Compare the vignettes with renders against the old library.

## Decisions

- **Full regeneration through the vignette** (Andrea, 2026-12-06), rather
  than refitting only the two ensembles from the packaged data: the data stay
  what the documented procedure produces.
- **Ship the new `lacerta_thin_all_vars.rds`** (Andrea, 2026-12-06), rather
  than keeping the old one: since #116, `sample_background(method = "bias")`
  draws different points for a given seed, so the regenerated file has the
  same 112 presences but different background points. Shipping it keeps the
  file consistent with `lacerta_ensemble` and with the vignette. It required
  updating `test_filter_collinear.R` (the kept variables) and the subsample
  seed of the a3 example "When only some splits fail" (123 to 8, which
  restores a single failing GAM fold, fold 3, as the text describes).
- **Removed `inst/extdata/lacerta_rep_ens.rds`** (Andrea, 2026-12-06): an
  early copy that nothing read.

## Numbers (2026-12-06, laptopX1, `refit_examples`)

- `lacerta`, `lacertidae_background`, the land mask and the present and
  future climate: same content as before (kept).
- `lacerta_rep_ens`: identical predictions on `climate_present` (max |diff|
  0); `tss_max` moves slightly (exact thresholds since #116); its 3 maxent
  members now give `NA` classes for incomplete rows.
- `lacerta_ensemble`: refit on the new background points; mean prediction on
  `climate_present` correlates 0.95 with the old object. Cross-validated
  `boyce_cont` (old to new): glm 0.44 to 0.45, rf 0.60 to 0.62, gbm 0.52 to
  0.78, maxent 0.43 to 0.45; the same two members (rf, gbm) pass 0.5.

## Open questions

- The a3 text says error A "is repeated 12 times", while the output shows
  `A: x24` (before and after the regeneration).
- The overview vignette says the five chosen variables "seem good
  candidates with a clear signal", but bio06 has one of the lowest
  presence-background distances (18th of 20; it was last with the old
  background).
