# these tests are time consuming, so skip them on CRAN
skip_on_cran()

test_that("filter collinear variables with cor_caret", {
  lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
    package = "tidysdm"
  ))
  set.seed(123)
  vars_to_keep <- filter_collinear(lacerta_thin)
  expect_true(all(c(
    "bio02", "bio13", "bio15", "altitude", "bio08",
    "bio09", "bio03"
  )
  %in% vars_to_keep))
  expect_true(all(is.numeric(filter_collinear(lacerta_thin, names = FALSE))))
  # indices should be consistent with the names
  set.seed(123)
  vars_to_keep_ids <- filter_collinear(lacerta_thin, names = FALSE)
  var_names <- lacerta_thin %>%
    sf::st_drop_geometry() %>%
    dplyr::select(dplyr::where(is.numeric)) %>%
    names()
  expect_identical(var_names[vars_to_keep_ids], as.vector(vars_to_keep))
  expect_identical(
    var_names[attr(vars_to_keep_ids, "to_remove")],
    attr(vars_to_keep, "to_remove")
  )
  verbose_test <- suppressMessages(filter_collinear(lacerta_thin,
    verbose = TRUE
  ))
  expect_error(
    filter_collinear(lacerta_thin, to_keep = "blah"),
    "to_keep includes variables that are not present in x"
  )
  # also if only some of the variables are missing
  for (this_method in c("cor_caret", "vif_step", "vif_cor")) {
    expect_error(
      filter_collinear(lacerta_thin,
        to_keep = c("bio01", "blah"),
        method = this_method
      ),
      "to_keep includes variables that are not present in x"
    )
  }
  # error if forced variables are too correlated
  expect_error(
    filter_collinear(lacerta_thin, to_keep = c("bio01", "bio06")),
    "some variables in"
  )
  # also if they are negatively correlated
  lacerta_neg <- lacerta_thin %>% dplyr::mutate(bio06 = -bio06)
  expect_error(
    filter_collinear(lacerta_neg, to_keep = c("bio01", "bio06")),
    "some variables in"
  )
  # keep variables in if they are reasonable
  set.seed(123)
  vars_kept <- filter_collinear(lacerta_thin, to_keep = c("bio01", "bio09"))
  expect_true(
    all(
      c("bio01", "bio09") %in%
        vars_kept
    )
  )
  vars_kept_cor <- cor(lacerta_thin[, vars_kept] %>% sf::st_drop_geometry())
  diag(vars_kept_cor) <- NA
  expect_true(max(abs(vars_kept_cor), na.rm = TRUE) < 0.7)
  # keep variables in if they are reasonable
  expect_true(
    all(
      c("bio01") %in%
        filter_collinear(lacerta_thin, to_keep = c("bio01"))
    )
  )
  # one dimensional dataset
  lacerta_1var <- lacerta_thin[, 1]
  expect_error(
    filter_collinear(lacerta_1var),
    "at least 2 numeric variables are needed"
  )
  # error for default object
  expect_error(
    filter_collinear("blah"),
    "no method available for this object type"
  )

  # sample from data.frame
  set.seed(123)
  expect_true(!identical(
    filter_collinear(lacerta_thin, max_cells = 100),
    vars_to_keep
  ))


  # test method on SpatRaster
  climate_present <- terra::readRDS(
    system.file("extdata/lacerta_climate_present_10m.rds",
      package = "tidysdm"
    )
  )
  cor_spatraster_ken <- filter_collinear(climate_present, cor_type = "kendall")
  cor_spatraster_ken_sub <- filter_collinear(climate_present,
    max_cells = 200,
    cor_type = "kendall"
  )
  expect_true(!identical(cor_spatraster_ken, cor_spatraster_ken_sub))

  # test method on stars
  climate_present_stars <- stars::st_as_stars(climate_present,
    as_attributes = TRUE
  )
  cor_spatraster_ken <- filter_collinear(climate_present_stars,
    cor_type = "kendall"
  )
  cor_spatraster_ken_sub <- filter_collinear(climate_present_stars,
    max_cells = 200,
    cor_type = "kendall"
  )
  expect_true(!identical(cor_spatraster_ken, cor_spatraster_ken_sub))
})


test_that("filter collinear variables with vif_step", {
  lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
    package = "tidysdm"
  ))
  set.seed(123)
  vars_to_keep <- filter_collinear(lacerta_thin, method = "vif_step")
  # we should remove two variables
  expect_true(all(!c("bio01", "bio18") %in% vars_to_keep))
  # now keep them in
  expect_true(
    all(
      c("bio01", "bio18") %in%
        filter_collinear(lacerta_thin,
          method = "vif_step",
          to_keep = c("bio01", "bio18")
        )
    )
  )
})

test_that("filter collinear variables with vif_cor", {
  lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
    package = "tidysdm"
  ))
  set.seed(123)
  vars_to_keep <- filter_collinear(lacerta_thin, method = "vif_cor")
  # we should remove two variables
  expect_true(all(!c("bio01", "bio18") %in% vars_to_keep))
  # now keep them in
  expect_true(
    all(
      c("bio01", "bio18") %in%
        filter_collinear(lacerta_thin,
          method = "vif_cor",
          to_keep = c("bio01", "bio18")
        )
    )
  )
})

test_that("filter_collinear copes with only one variable left to test", {
  set.seed(123)
  a <- stats::rnorm(100)
  x <- cbind(
    a = a,
    b = a + stats::rnorm(100, sd = 0.1),
    c = stats::rnorm(100)
  )
  # two highly collinear variables, one of which gets removed
  for (this_method in c("cor_caret", "vif_step", "vif_cor")) {
    # verbose output is printed, so we capture it
    suppressMessages(utils::capture.output(
      vars_kept <- filter_collinear(x[, c("a", "b")],
        method = this_method,
        verbose = TRUE
      )
    ))
    expect_length(vars_kept, 1)
    expect_length(attr(vars_kept, "to_remove"), 1)
  }
  # keeping one variable, removing the variable correlated with it leaves
  # a single variable to test
  for (this_method in c("cor_caret", "vif_step", "vif_cor")) {
    vars_kept <- filter_collinear(x, method = this_method, to_keep = "a")
    expect_identical(sort(as.vector(vars_kept)), c("a", "c"))
  }
  vars_kept <- filter_collinear(x[, c("a", "c")], to_keep = "a")
  expect_identical(sort(as.vector(vars_kept)), c("a", "c"))
  # keeping all variables
  for (this_method in c("cor_caret", "vif_step", "vif_cor")) {
    vars_kept <- filter_collinear(x[, c("a", "c")],
      method = this_method,
      to_keep = c("a", "c")
    )
    expect_identical(sort(as.vector(vars_kept)), c("a", "c"))
  }
})

test_that("cor_caret compares variable i against variable j, not -j", {
  # 5-variable valid correlation matrix: c, d, e have pairwise cor = 0.65
  # (< 0.7), while a and b have cor = 0.80 (> 0.7). Because cor(a, c) = 0.05
  # and cor(b, c) = 0, variable a has a higher mean absolute correlation
  # (0.2125) than b (0.2000) and must be removed.
  cm <- matrix(0, 5, 5, dimnames = list(letters[1:5], letters[1:5]))
  cm["a", "b"] <- 0.80
  cm["b", "a"] <- 0.80
  cm["a", "c"] <- 0.05
  cm["c", "a"] <- 0.05
  cm[3:5, 3:5] <- 0.65
  diag(cm) <- NA
  kept <- filter_caret_algorithm(cm, cutoff = 0.7)
  expect_true("b" %in% kept)
  expect_false("a" %in% kept)
  expect_identical(attr(kept, "to_remove"), "a")
})

test_that("vif_step handles exact linear collinearity (singular R)", {
  set.seed(10)
  a <- rnorm(50)
  b <- rnorm(50)
  d <- rnorm(50)
  mat <- cbind(a = a, b = b, c = a + 2 * b, d = d)
  kept <- filter_collinear(mat, method = "vif_step", cutoff = 5)
  # One of {a, b, c} must be removed; independent d is always kept
  expect_length(kept, 3L)
  expect_true("d" %in% kept)
  # When a non-nullspace column is correlated with the collinear subspace and
  # the collinear columns are protected via to_keep, it must still be dropped
  e <- a + b + rnorm(50, sd = 0.2)
  mat2 <- cbind(a = a, b = b, c = a + b, e = e)
  kept2 <- filter_collinear(
    mat2,
    method = "vif_step",
    cutoff = 5,
    to_keep = c("a", "b", "c")
  )
  expect_identical(as.character(kept2), c("a", "b", "c"))
})

test_that("streaming SpatRaster filter_collinear matches matrix method", {
  set.seed(20)
  r <- terra::rast(nrows = 20, ncols = 20, nlyrs = 4)
  v1 <- rnorm(400)
  v2 <- v1 * 0.95 + rnorm(400, sd = 0.2)
  v3 <- rnorm(400)
  v4 <- v3 * 0.9 + rnorm(400, sd = 0.3)
  v1[1:10] <- NA
  v3[15:25] <- NA
  terra::values(r) <- cbind(v1, v2, v3, v4)
  names(r) <- c("x1", "x2", "x3", "x4")
  m <- stats::na.omit(terra::as.matrix(r))
  for (meth in c("cor_caret", "vif_step", "vif_cor")) {
    expect_identical(
      filter_collinear(r, method = meth),
      filter_collinear(m, method = meth)
    )
  }
})

test_that("vif_from_cor gives Inf only to exactly collinear variables", {
  # a2 duplicates a; c correlates with both (r = 0.5); d is independent
  vars <- c("a", "a2", "c", "d")
  r_mat <- diag(4)
  dimnames(r_mat) <- list(vars, vars)
  r_mat["a", "a2"] <- r_mat["a2", "a"] <- 1
  r_mat[c("a", "a2"), "c"] <- r_mat["c", c("a", "a2")] <- 0.5
  expect_error(chol(r_mat))
  vifs <- vif_from_cor(r_mat)
  expect_identical(unname(vifs[c("a", "a2")]), c(Inf, Inf))
  # the others are 1 / (1 - R^2): R^2 = 0.5^2 for c, and 0 for d
  expect_equal(unname(vifs[c("c", "d")]), c(1 / (1 - 0.25), 1))
})

test_that("filter_collinear checks rasters and methods", {
  climate_present <- terra::readRDS(system.file(
    "extdata/lacerta_climate_present_10m.rds",
    package = "tidysdm"
  ))
  expect_error(
    filter_collinear(climate_present[[1]]),
    "at least 2 numeric variables are needed"
  )
  expect_error(
    filter_collinear(climate_present, to_keep = "blah"),
    "to_keep includes variables that are not present"
  )
  expect_error(
    filter_collinear(climate_present, method = "blah"),
    "the selected method is not valid"
  )
  climate_df <- as.data.frame(climate_present, na.rm = TRUE)
  expect_error(
    filter_collinear(climate_df, to_keep = "blah"),
    "to_keep includes variables that are not present"
  )
  # rank correlations are computed from all the cells of the raster
  expect_identical(
    filter_collinear(climate_present,
      method = "vif_cor", cor_type = "spearman", cutoff = 0.7
    ),
    filter_collinear(climate_df,
      method = "vif_cor", cor_type = "spearman", cutoff = 0.7
    )
  )
})
