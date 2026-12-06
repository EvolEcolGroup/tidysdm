test_that("tss returns correct value", {
  # tss is really a wrapper around the j_index,
  # so we expect them to be identical
  expect_identical(
    tss(two_class_example, truth, predicted)$.estimate,
    yardstick::j_index(two_class_example, truth, predicted)$.estimate
  )
})

test_that("tss works on sf objects without geometry union", {
  df_sf <- sf::st_as_sf(
    data.frame(
      truth = two_class_example$truth[1:20],
      predicted = two_class_example$predicted[1:20],
      x = seq_len(20),
      y = seq_len(20)
    ),
    coords = c("x", "y")
  )
  res <- tss(df_sf, truth, predicted)
  expect_false(inherits(res, "sf"))
  expect_identical(
    res$.estimate,
    tss(sf::st_drop_geometry(df_sf), truth, predicted)$.estimate
  )
})
