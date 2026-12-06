test_that("optim_thresh returns thresholds for valid metrics", {
  # check the return value for maximisation and target sensitivity
  for (this_metric in list("tss_max", "kap_max", c("sens", 0.9))) {
    this_thresh <- optim_thresh(two_class_example$truth,
      two_class_example$Class1,
      metric = this_metric
    )
    expect_true(is.numeric(this_thresh))
    expect_length(this_thresh, 1)
    expect_gte(this_thresh, 0)
    expect_lte(this_thresh, 1)
  }
})

test_that("optim_thresh gives an error for invalid metrics", {
  # reject unsupported metrics with or without a target
  expect_error(
    optim_thresh(two_class_example$truth, two_class_example$Class1,
      metric = "blah"
    ),
    "invalid metric"
  )
  expect_error(
    optim_thresh(two_class_example$truth, two_class_example$Class1,
      metric = c("accuracy", 0.8)
    ),
    "invalid metric"
  )

  # only one metric can be optimised per call
  # check that several names trigger the metric validation error
  expect_error(
    optim_thresh(two_class_example$truth, two_class_example$Class1,
      metric = c("tss_max", "kap_max", "sens")
    ),
    "invalid metric"
  )

  # check the errors for a non-factor truth and an invalid event level
  expect_error(
    optim_thresh(as.character(two_class_example$truth),
      two_class_example$Class1,
      metric = "tss_max"
    ),
    "truth should be a factor"
  )
  expect_error(
    optim_thresh(two_class_example$truth, two_class_example$Class1,
      metric = "tss_max", event_level = "blah"
    ),
    "event_level should be either"
  )
})

test_that("optim_thresh achieves the target sensitivity", {
  truth <- factor(c(rep("presence", 10), rep("absence", 10)),
    levels = c("presence", "absence")
  )
  estimate <- c(seq(0.55, 1, length.out = 10), seq(0, 0.45, length.out = 10))
  presences <- estimate[truth == "presence"]
  for (sens_target in c(0, 0.05, 0.1, 0.5, 0.85, 0.9, 0.95, 1)) {
    this_thresh <- optim_thresh(truth, estimate,
      metric = c("sensitivity", sens_target)
    )
    # the target sensitivity is achieved
    expect_gte(mean(presences >= this_thresh), sens_target)
    # and it would not be with any higher threshold (thresholds are rounded
    # to 8 digits)
    higher_thresh <- estimate[estimate > this_thresh + 1e-8]
    for (i_thresh in higher_thresh) {
      expect_lt(mean(presences >= i_thresh), sens_target)
    }
  }
  # with very low targets, the threshold is the highest presence
  expect_identical(
    optim_thresh(truth, estimate, metric = c("sens", 0.05)),
    max(presences)
  )
  expect_error(
    optim_thresh(truth, estimate, metric = c("sens", 1.5)),
    "should be a number between 0 and 1"
  )
})

test_that("optim_thresh and tss_max/kap_max are exact for n > 1000", {
  # 1,200 presences and 1,200 absences with an interior optimum at 0.5003
  # (not on a 0.001 quantile break, so the old quantile shortcut missed it)
  truth <- factor(
    c(rep("presence", 1200), rep("absence", 1200)),
    levels = c("presence", "absence")
  )
  estimate <- c(
    seq(0.1, 0.2, length.out = 10),
    seq(0.5003, 0.9, length.out = 1190),
    c(seq(0.1, 0.5002, length.out = 1199), 0.50025)
  )
  expect_identical(
    optim_thresh(truth, estimate, metric = "tss_max"),
    0.5003
  )
  expect_equal(
    tss_max_vec(truth, estimate),
    1190 / 1200,
    tolerance = 1e-12
  )
  expect_gt(kap_max_vec(truth, estimate), 0.98)
  # Floating-point boundary check for sensitivity (0.14 * 100 > 14 in IEEE 754)
  truth_100 <- factor(
    c(rep("presence", 100), rep("absence", 100)),
    levels = c("presence", "absence")
  )
  est_100 <- c(
    seq(0.01, 1.0, length.out = 100),
    seq(0.0, 0.5, length.out = 100)
  )
  th_14 <- optim_thresh(truth_100, est_100, metric = c("sens", 0.14))
  expect_identical(sum(est_100[1:100] >= th_14), 14L)
})

test_that("conf_matrix_df counts each threshold, ignoring missing values", {
  presences <- c(0.9, 0.4, NA, 0.7, 0.4)
  absences <- c(0.1, NA, 0.4, 0.2)
  cm <- conf_matrix_df(presences, absences)
  # predictions at or above each threshold are classed as presences
  pres <- presences[!is.na(presences)]
  abs <- absences[!is.na(absences)]
  thresh <- sort(unique(c(pres, abs)))
  expect_identical(cm$thresh, thresh)
  expect_identical(cm$tp, vapply(thresh, function(t) sum(pres >= t), 1L))
  expect_identical(cm$fp, vapply(thresh, function(t) sum(abs >= t), 1L))
  expect_identical(cm$fn, vapply(thresh, function(t) sum(pres < t), 1L))
  expect_identical(cm$tn, vapply(thresh, function(t) sum(abs < t), 1L))
  # no values give an empty table
  empty <- conf_matrix_df(NA_real_, numeric(0))
  expect_identical(nrow(empty), 0L)
  expect_identical(names(empty), c("thresh", "tp", "fp", "fn", "tn"))
})

test_that("optim_thresh handles the second level and missing values", {
  # the second level as event is the first level of the reversed factor
  rev_truth <- factor(two_class_example$truth,
    levels = rev(levels(two_class_example$truth))
  )
  for (this_metric in list("tss_max", "kap_max", c("sens", 0.8))) {
    expect_identical(
      optim_thresh(two_class_example$truth, two_class_example$Class2,
        metric = this_metric, event_level = "second"
      ),
      optim_thresh(rev_truth, two_class_example$Class2, metric = this_metric)
    )
  }
  # missing estimates are ignored
  presences <- c(0.9, 0.8, NA, 0.3)
  absences <- c(0.1, NA, 0.95)
  expect_identical(
    optim_thresh_sens(presences, absences, 0.5),
    optim_thresh_sens(c(0.9, 0.8, 0.3), c(0.1, 0.95), 0.5)
  )
  expect_identical(optim_thresh_sens(presences, absences, 0), 0.95)
  # no presences give no threshold
  expect_identical(optim_thresh_sens(numeric(0), absences, 0.5), NA_real_)
})
