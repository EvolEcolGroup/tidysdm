#' Multivariate environmental similarity surfaces (MESS)
#'
#' Compute multivariate environmental similarity surfaces (MESS), as described
#' by Elith et al., 2010.
#'
#' This function is a modified version of `mess` in package `predicts`, with a
#' method added to work on [`terra::SpatRasterDataset`]. Note that the method
#' for [`terra::SpatRasterDataset`] assumes that each variables is stored as a
#' [`terra::SpatRaster`] with time information within `x`. Time is also assumed
#' to be in `years`. If these conditions are not met, it is possible to manually
#' extract a [`terra::SpatRaster`] for each time step, and use `extrapol_mess`
#' on those [`terra::SpatRaster`]s
#'
#'
#' @param x [`terra::SpatRaster`], `stars`, [`terra::SpatRasterDataset`] or
#'   [`data.frame`]
#' @param training matrix or data.frame or sf object containing the reference
#'   values; each column should correspond to one layer of the
#'   [`terra::SpatRaster`] object, with the exception of the presences column
#'   defined in `.col` (optional).
#' @param ... additional arguments as for [terra::writeRaster()]
#' @return a [`terra::SpatRaster`] (data.frame) with the MESS values.
#' @author Jean-Pierre Rossi, Robert Hijmans, Paulo van Breugel, Andrea Manica
#' @references Elith J., M. Kearney M., and S. Phillips, 2010. The art of
#'   modelling range-shifting species. Methods in Ecology and Evolution
#'   1:330-342.
#' @examples
#' lacerta_thin <- readRDS(system.file("extdata/lacerta_thin_all_vars.rds",
#'   package = "tidysdm"
#' ))
#' climate_future <- terra::readRDS(
#'   system.file("extdata/lacerta_climate_future_10m.rds", package = "tidysdm")
#' )
#' # keep only the predictors in the raster
#' lacerta_train <- lacerta_thin %>%
#'   dplyr::select(dplyr::all_of(c("class", names(climate_future))))
#' mess_future <- extrapol_mess(climate_future,
#'   training = lacerta_train, .col = "class"
#' )
#' mess_future
#' @export
#' @keywords extrapolation

# author: Jean-Pierre Rossi <jean-pierre.rossi@supagro.inra.fr>
# modifications by Robert Hijmans and Paulo van Breugel
# rewritten for predicts by RH
# adapted for tidysdm by AM

extrapol_mess <- function(x, training, .col, ...) {
  UseMethod("extrapol_mess", object = x)
}

#' @rdname extrapol_mess
#' @export
extrapol_mess.default <- function(x, training, ...) {
  stop("no method available for this object type")
}


#' @rdname extrapol_mess
#' @export
extrapol_mess.stars <- function(x, ...) {
  extrapol_mess(as(x, "SpatRaster"), ...) %>%
    stars::st_as_stars(as_attributes = TRUE)
}

#' @rdname extrapol_mess
#' @param .col the column containing the presences (optional). If specified,
#' it is excluded when computing the MESS scores.
#' @param filename character. Output filename (optional)
#' @export
extrapol_mess.SpatRaster <- function(x, training, .col, filename = "", ...) {
  # remove the class column if it is present
  .col <- rlang::enquo(.col) %>%
    rlang::quo_get_expr() %>%
    rlang::as_string()
  if (.col != "") {
    training <- training %>% dplyr::select(-dplyr::one_of(.col))
  }
  # remove locations in training if they are present
  training <- training %>% sf::st_drop_geometry()
  # check that all variables are present in the raster
  if (!setequal(names(training), names(x))) {
    stop("`x` and `training` should contain the same variables")
  }
  # variables are matched by position below, so we use the order of the layers
  training <- as.data.frame(training)[, names(x), drop = FALSE]

  training <- stats::na.omit(training)
  if (nrow(training) < 2) {
    stop("insufficient number of reference points")
  }

  # Pre-sort reference columns once across all raster blocks
  refs <- prep_mess_ref(training)

  out <- terra::rast(x)
  nl <- terra::nlyr(x)
  terra::readStart(x)
  on.exit(terra::readStop(x), add = TRUE)
  if (nl == 1L) {
    names(out) <- "mess"
    b <- terra::writeStart(out, filename, ...)
    for (i in seq_len(b$n)) {
      vv <- terra::readValues(x, b$row[i], b$nrows[i])
      p <- messi_sorted(vv, refs[[1L]])
      terra::writeValues(out, p, b$row[i], b$nrows[i])
    }
  } else {
    terra::nlyr(out) <- 1L
    names(out) <- "mess"
    b <- terra::writeStart(out, filename, ...)
    for (i in seq_len(b$n)) {
      vv <- terra::readValues(x, b$row[i], b$nrows[i], mat = TRUE)
      m <- messi_sorted(vv[, 1L], refs[[1L]])
      for (k in 2L:nl) {
        m <- pmin.int(m, messi_sorted(vv[, k], refs[[k]]), na.rm = TRUE)
      }
      m[!is.finite(m)] <- NA_real_
      terra::writeValues(out, m, b$row[i], b$nrows[i])
    }
  }
  terra::writeStop(out)
  out
}


#' @rdname extrapol_mess
#' @param .col the column containing the presences (optional). If specified,
#' it is excluded when computing the MESS scores.
#' @export
extrapol_mess.data.frame <- function(x, training, .col, ...) {
  rlang::check_dots_empty()
  # remove the class column if it is present
  .col <- rlang::enquo(.col) %>%
    rlang::quo_get_expr() %>%
    rlang::as_string()
  if (.col != "") {
    training <- training %>% dplyr::select(-dplyr::one_of(.col))
  }
  # remove locations in training if they are present
  training <- training %>% sf::st_drop_geometry()
  # use plain data.frames, so that subsetting columns returns vectors
  x <- x %>%
    sf::st_drop_geometry() %>%
    as.data.frame()
  # check that all variables are present in the raster
  if (!setequal(names(training), names(x))) {
    stop("`x` and `training` should contain the same variables")
  }
  # variables are matched by position below, so we use the order of x
  training <- as.data.frame(training)[, names(x), drop = FALSE]

  training <- stats::na.omit(training)
  if (nrow(training) < 2) {
    stop("insufficient number of reference points")
  }

  refs <- prep_mess_ref(training)
  nc <- ncol(x)
  m <- messi_sorted(x[[1L]], refs[[1L]])
  if (nc > 1L) {
    for (k in 2L:nc) {
      m <- pmin.int(m, messi_sorted(x[[k]], refs[[k]]), na.rm = TRUE)
    }
    m[!is.finite(m)] <- NA_real_
  }
  data.frame(mess = m)
}


#' @rdname extrapol_mess
#' @param .col the column containing the presences (optional). If specified,
#' it is excluded when computing the MESS scores.
#' @export
extrapol_mess.SpatRasterDataset <- function(x, training, .col, ...) {
  rlang::check_dots_empty()
  # remove the class column if it is present
  .col <- rlang::enquo(.col) %>%
    rlang::quo_get_expr() %>%
    rlang::as_string()
  if (.col != "") {
    training <- training %>% dplyr::select(-dplyr::one_of(.col))
  }
  training <- training %>% sf::st_drop_geometry()

  # get times from the first dataset
  if (!terra::timeInfo(x[[1L]])$time) {
    stop(
      "The rasters in `SpatRasterDataset` 'x' have no time info; define ",
      "times with terra::time"
    )
  }
  if (terra::timeInfo(x[[1L]])$step != "years") {
    stop(
      "The time step of `x` is not `years`; you will need to extract one ",
      "time step at a time manually and compute the MESS on each SpatRaster"
    )
  }

  var_names <- names(x)
  if (!setequal(names(training), var_names)) {
    stop("`x` and `training` should contain the same variables")
  }
  training <- as.data.frame(training)[, var_names, drop = FALSE]
  training <- stats::na.omit(training)
  if (nrow(training) < 2) {
    stop("insufficient number of reference points")
  }

  refs <- prep_mess_ref(training)
  raster_times <- terra::time(x[[1L]])
  n_vars <- length(var_names)
  n_times <- length(raster_times)

  # Retain extracted SpatRaster handles once so file-backed readStart() /
  # readValues() / readStop() operate on the exact same reader objects
  rasters <- lapply(seq_len(n_vars), function(k) x[[k]])

  # Match each dataset's layer order to raster_times once
  time_orders <- vector("list", n_vars)
  for (k in seq_len(n_vars)) {
    ord_k <- match(raster_times, terra::time(rasters[[k]]))
    if (anyNA(ord_k)) {
      stop("all datasets in `x` must share the same time steps")
    }
    if (!identical(ord_k, seq_len(n_times))) {
      time_orders[[k]] <- ord_k
    }
  }

  # Process all time steps and variables in a single chunked writeStart pass
  out <- terra::rast(rasters[[1L]])
  names(out) <- paste0("mess_", raster_times)
  b <- terra::writeStart(out, "")
  n_opened <- 0L
  on.exit(
    {
      for (k in seq_len(n_opened)) {
        terra::readStop(rasters[[k]])
      }
    },
    add = TRUE
  )
  for (k in seq_len(n_vars)) {
    terra::readStart(rasters[[k]])
    n_opened <- k
  }

  for (i in seq_len(b$n)) {
    row_i <- b$row[i]
    nrows_i <- b$nrows[i]
    vk <- terra::readValues(rasters[[1L]], row_i, nrows_i, mat = TRUE)
    if (!is.null(time_orders[[1L]])) {
      vk <- vk[, time_orders[[1L]], drop = FALSE]
    }
    m <- messi_sorted(as.vector(vk), refs[[1L]])
    if (n_vars > 1L) {
      for (k in 2L:n_vars) {
        vk <- terra::readValues(rasters[[k]], row_i, nrows_i, mat = TRUE)
        if (!is.null(time_orders[[k]])) {
          vk <- vk[, time_orders[[k]], drop = FALSE]
        }
        m <- pmin.int(m, messi_sorted(as.vector(vk), refs[[k]]), na.rm = TRUE)
      }
      m[!is.finite(m)] <- NA_real_
    }
    terra::writeValues(
      out,
      matrix(m, nrow = nrow(vk), ncol = n_times),
      row_i,
      nrows_i
    )
  }

  terra::time(out) <- raster_times
  terra::writeStop(out)
  out
}

# Pre-sort training reference vectors once per predictor
prep_mess_ref <- function(training) {
  lapply(training, function(v) {
    vs <- sort(v)
    n <- length(vs)
    minv <- vs[1L]
    maxv <- vs[n]
    list(
      v = vs,
      n = n,
      minv = minv,
      maxv = maxv,
      inv_range = 100 / (maxv - minv),
      scale_f = 100 / n
    )
  })
}

# Compute univariate MESS on a numeric vector using pre-sorted reference stats,
# skipping NA cells before findInterval() and using exact integer edge checks
messi_sorted <- function(p, ref) {
  if (anyNA(p)) {
    ok <- which(!is.na(p))
    res <- rep(NA_real_, length(p))
    if (length(ok) == 0L) {
      return(res)
    }
    p_ok <- p[ok]
    idx <- findInterval(p_ok, ref$v)
    val <- 2 * idx * ref$scale_f
    hi <- 2L * idx > ref$n & idx < ref$n
    val[hi] <- 200 - val[hi]
    z0 <- idx == 0L
    if (any(z0)) {
      val[z0] <- (p_ok[z0] - ref$minv) * ref$inv_range
    }
    z1 <- idx == ref$n
    if (any(z1)) {
      val[z1] <- (ref$maxv - p_ok[z1]) * ref$inv_range
    }
    res[ok] <- val
    return(res)
  }

  idx <- findInterval(p, ref$v)
  res <- 2 * idx * ref$scale_f
  hi <- 2L * idx > ref$n & idx < ref$n
  res[hi] <- 200 - res[hi]
  z0 <- idx == 0L
  if (any(z0)) {
    res[z0] <- (p[z0] - ref$minv) * ref$inv_range
  }
  z1 <- idx == ref$n
  if (any(z1)) {
    res[z1] <- (ref$maxv - p[z1]) * ref$inv_range
  }
  res
}
