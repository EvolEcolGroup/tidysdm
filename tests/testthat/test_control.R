test_that("control_ensemble_* defaults match stacks and forward ...", {
  cg <- control_ensemble_grid()
  expect_true(cg$save_pred)
  expect_true(cg$save_workflow)

  cg_fast <- control_ensemble_grid(
    save_pred = FALSE,
    parallel_over = "everything",
    pkgs = "tidysdm"
  )
  expect_false(cg_fast$save_pred)
  expect_true(cg_fast$save_workflow)
  expect_identical(cg_fast$parallel_over, "everything")
  expect_identical(cg_fast$pkgs, "tidysdm")

  cr <- control_ensemble_resamples(save_pred = FALSE, verbose = TRUE)
  expect_false(cr$save_pred)
  expect_true(cr$verbose)

  cb <- control_ensemble_bayes(save_pred = FALSE, parallel_over = "resamples")
  expect_false(cb$save_pred)
  expect_identical(cb$parallel_over, "resamples")
})
