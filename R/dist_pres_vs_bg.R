#' Distance between the distribution of climate values for presences vs
#' background
#'
#' For each environmental variable, this function computes the density functions
#' of presences and absences and returns (1-overlap), which is a measure of the
#' distance between the two distributions. Variables with a high distance are
#' good candidates for SDMs, as species occurrences are confined to a subset of
#' the available background.
#'
#' @param .data a `data.frame` (or derived object, such as `tibble`, or `sf`)
#'   with values for the bioclimate variables for presences and background
#'   (only numeric variables are used)
#' @param .col the column containing the presences; it assumes presences to be
#'   the first level of this factor
#' @returns a name vector of distances
#' @examplesIf rlang::is_installed("overlapping")
#' # This should be updated to use a dataset from tidysdm
#' data("bradypus", package = "maxnet")
#' bradypus_tb <- tibble::as_tibble(bradypus) %>%
#'   dplyr::mutate(presence = relevel(
#'     factor(
#'       dplyr::recode_values(presence, 1 ~ "presence", 0 ~ "absence")
#'     ),
#'     ref = "presence"
#'   )) %>%
#'   select(-ecoreg)
#'
#' bradypus_tb %>% dist_pres_vs_bg(presence)
#'
#' @export

dist_pres_vs_bg <- function(
  .data,
  .col
) {
  if (requireNamespace("overlapping", quietly = TRUE)) {
    .col <- rlang::enquo(.col) %>%
      rlang::quo_get_expr() %>%
      rlang::as_string()
    if (inherits(.data, "sf")) {
      .data <- .data %>% sf::st_drop_geometry()
    }
    # subset to only columns which are numeric and check for NAs without
    # allocating a full n x p logical matrix
    num_vars <- names(.data)[vapply(.data, is.numeric, logical(1))]
    num_vars <- num_vars[!num_vars %in% .col]
    if (any(vapply(.data[num_vars], anyNA, logical(1)))) {
      stop("NAs in the dataframe")
    }
    col_vec <- .data[[.col]]
    idx1 <- which(as.integer(col_vec) == 1L)
    idx2 <- which(as.integer(col_vec) == 2L)
    dist_vec <- numeric(length(num_vars))
    for (i in seq_along(num_vars)) {
      v <- .data[[num_vars[i]]]
      dist_vec[i] <- 1 - overlapping::overlap(list(v[idx1], v[idx2]))$OV
    }
    names(dist_vec) <- num_vars
    dist_vec[order(dist_vec, decreasing = TRUE)]
  } else {
    stop(
      "to use this function, first install package 'overlapping' with\n",
      "install.packages('overlapping')"
    )
  }
}
