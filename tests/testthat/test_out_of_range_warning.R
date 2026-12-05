test_that("out_of_range_warning catches extreme values", {
  time_steps <- seq(10, 100, by = 10)
  times <- c(5, 20, 30, 50)
  # this should be fine
  expect_null(out_of_range_warning(times = times, time_steps = time_steps))
  # now get a warning
  times <- c(-5, 20, 30, 50)
  expect_warning(
    out_of_range_warning(times = times, time_steps = time_steps),
    "^Some dates are out of the range"
  )
  times <- c(20, 30, 50, 1000)
  expect_warning(
    out_of_range_warning(times = times, time_steps = time_steps),
    "^Some dates are out of the range"
  )
  # the problematic dates are listed (ignoring NAs)
  expect_warning(
    out_of_range_warning(times = c(-5, 20, 1000), time_steps = time_steps),
    "problematic dates are:\n-5, 1000$"
  )
  expect_warning(
    out_of_range_warning(times = c(-5, NA, 20, 1000), time_steps = time_steps),
    "problematic dates are:\n-5, 1000$"
  )
  expect_null(
    out_of_range_warning(times = c(NA, 20, 30), time_steps = time_steps)
  )
  # with a single time step, warn if any date differs from it, otherwise NULL
  expect_null(out_of_range_warning(times = c(10, 10), time_steps = 10))
  expect_warning(
    out_of_range_warning(times = times, time_steps = 10),
    "only a single time step"
  )
})
