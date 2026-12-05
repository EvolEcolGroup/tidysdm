# declare S3 class for S4 dispatch
setOldClass("stars")

#' Pairwise matrix of scatterplot for stars objects
#'
#' Pairs plot of attributes for `stars` objects. This is equivalent to
#' [terra::pairs()] but works with `stars` objects.
#' @inheritParams terra::pairs
#' @returns a pairs plot of the attributes of the `stars` object.
#' @rdname pairs-stars
#' @export
#' @examples
#' r <- terra::rast(system.file("ex/elev.tif", package = "terra"))
#' s <- c(r, 1 / r, sqrt(r))
#' names(s) <- c("elevation", "inverse", "sqrt")
#' terra::pairs(s)
#' s_stars <- stars::st_as_stars(s, as_attributes = TRUE)
#' pairs(s_stars)
setMethod(
  "pairs", signature(x = "stars"),
  function(x, hist = TRUE, cor = TRUE, use = "pairwise.complete.obs",
           maxcells = 100000, ...) {
    if (length(x) < 2) {
      stop("x must have at least two layers")
    }

    panelhist <- function(x, ...) {
      usr <- graphics::par("usr")
      on.exit(graphics::par(usr = usr))
      graphics::par(usr = c(usr[1:2], 0, 1.5))
      h <- hist(x, plot = FALSE)
      breaks <- h$breaks
      n_breaks <- length(breaks)
      y <- h$counts
      y <- y / max(y)
      graphics::rect(breaks[-n_breaks], 0, breaks[-1], y, col = "green")
    }

    panelcor <- function(x, y, ...) {
      usr <- graphics::par("usr")
      on.exit(graphics::par(usr = usr))
      graphics::par(usr = c(0, 1, 0, 1))
      r <- abs(stats::cor(x, y, use = use))
      txt <- format(c(r, 0.123456789), digits = 2)[1]
      text(0.5, 0.5, txt, cex = max(0.5, r * 2))
    }

    if (hist) {
      dp <- panelhist
    } else {
      dp <- NULL
    }
    if (cor) {
      up <- panelcor
    } else {
      up <- NULL
    }

    n <- prod(dim(x))
    maxcells <- pmin(n, maxcells)
    cols <- if (maxcells >= n) {
      lapply(x, as.vector)
    } else {
      ix <- sort.int(sample.int(n, maxcells))
      lapply(x, function(arr) arr[ix])
    }
    names(cols) <- names(x)
    d <- structure(
      cols,
      class = "data.frame",
      row.names = .set_row_names(maxcells)
    )

    dots <- list(...)
    cex <- dots$cex
    main <- dots$main
    if (is.null(cex)) cex <- 0.5
    if (is.null(main)) main <- ""

    graphics::pairs(d,
      main = main, cex = cex,
      upper.panel = up, diag.panel = dp
    )
  }
)
