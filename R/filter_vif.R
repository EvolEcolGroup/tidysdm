#' @keywords internal
#' @noRd
filter_vif_step <- function(x = NULL, cutoff = 10, verbose = FALSE,
                            to_keep = NULL, size, cor_type = "pearson",
                            r_mat = NULL) {
  if (is.null(cutoff)) {
    cutoff <- 10
  }
  if (is.null(r_mat)) {
    r_mat <- stats::cor(x)
  }
  var_names <- colnames(r_mat)
  active <- seq_len(ncol(r_mat))

  # Remove the variable with the largest VIF, one at a time, using O(p^3)
  # correlation-matrix inversion instead of O(n * p^3) repeated regressions
  while (length(active) > 1L) {
    cand <- which(!var_names[active] %in% to_keep)
    if (length(cand) == 0L) {
      break
    }
    vif_vector <- vif_from_cor(
      r_mat[active, active, drop = FALSE],
      cols = cand
    )
    if (max(vif_vector) >= cutoff) {
      drop_pos <- cand[which.max(vif_vector)]
      active <- active[-drop_pos]
    } else {
      break
    }
  }
  vars_kept <- var_names[active]
  if (verbose) {
    message("vif of retained variables")
    print(vif_from_cor(r_mat[active, active, drop = FALSE]))
    message("correlation matrix of retained variables")
    if (cor_type == "pearson" || is.null(x)) {
      print(r_mat[active, active, drop = FALSE])
    } else {
      print(stats::cor(x[, active, drop = FALSE], method = cor_type))
    }
    print("----")
  }
  vars_kept
}

#' @keywords internal
#' @noRd
filter_vif_cor <- function(x = NULL, cutoff = 10, verbose = FALSE,
                           to_keep = NULL, size, cor_type = "pearson",
                           r_mat = NULL) {
  if (is.null(cutoff)) {
    cutoff <- 0.7
  }
  r_pearson <- if (!is.null(r_mat)) r_mat else stats::cor(x, method = "pearson")
  r_cor <- if (cor_type == "pearson") {
    r_pearson
  } else {
    stats::cor(x, method = cor_type)
  }
  var_names <- colnames(r_pearson)
  p <- length(var_names)

  # Extract only upper-triangle pairs with |cor| > cutoff not both in to_keep
  abs_cor <- abs(r_cor)
  pair_idx <- which(upper.tri(abs_cor) & abs_cor > cutoff, arr.ind = TRUE)
  if (nrow(pair_idx) > 0L) {
    in_keep <- var_names %in% to_keep
    keep_pair <- !(in_keep[pair_idx[, 1L]] & in_keep[pair_idx[, 2L]])
    pair_idx <- pair_idx[keep_pair, , drop = FALSE]
  }

  active <- rep(TRUE, p)
  if (nrow(pair_idx) > 0L) {
    pair_cor <- abs_cor[pair_idx]
    ord <- order(pair_cor, decreasing = TRUE)
    pair_idx <- pair_idx[ord, , drop = FALSE]

    for (k in seq_len(nrow(pair_idx))) {
      i1 <- pair_idx[k, 1L]
      i2 <- pair_idx[k, 2L]
      if (!active[i1] || !active[i2]) {
        next
      }
      n1 <- var_names[i1]
      n2 <- var_names[i2]
      if (n1 %in% to_keep) {
        active[i2] <- FALSE
      } else if (n2 %in% to_keep) {
        active[i1] <- FALSE
      } else {
        act_idx <- which(active)
        sub_cols <- match(c(i1, i2), act_idx)
        vif_pair <- vif_from_cor(
          r_pearson[act_idx, act_idx, drop = FALSE],
          cols = sub_cols
        )
        drop_i <- if (vif_pair[1L] >= vif_pair[2L]) i1 else i2
        active[drop_i] <- FALSE
      }
    }
  }

  vars_kept <- var_names[active]
  if (verbose) {
    message("vif of retained variables")
    print(vif_from_cor(r_pearson[active, active, drop = FALSE]))
    message("correlation matrix of retained variables")
    print(r_cor[active, active, drop = FALSE])
    print("----")
  }
  vars_kept
}

# Compute VIF directly from a Pearson correlation matrix: VIF_j = (R^-1)_jj.
# Falls back to eigendecomposition when R is numerically singular (exact
# collinearity), assigning Inf to columns in the nullspace.
vif_from_cor <- function(r_mat, cols = NULL) {
  p <- ncol(r_mat)
  var_names <- colnames(r_mat)
  if (is.null(cols)) {
    cols <- seq_len(p)
  }
  if (p <= 1L) {
    out <- rep(1, length(cols))
    names(out) <- var_names[cols]
    return(out)
  }
  vifs <- tryCatch(
    diag(chol2inv(chol(r_mat))),
    error = function(e) {
      eig <- eigen(r_mat, symmetric = TRUE)
      tol <- max(dim(r_mat)) * .Machine$double.eps * max(abs(eig$values), 1)
      pos <- eig$values > tol
      if (all(pos)) {
        return(diag(
          eig$vectors %*% (t(eig$vectors) / eig$values)
        ))
      }
      # Exact collinearity: columns with non-zero nullspace projection have
      # infinite VIF; for remaining columns, the exact VIF is the diagonal of
      # the Moore-Penrose pseudoinverse R^+ (captures correlations with the
      # collinear subspace as well)
      null_vecs <- eig$vectors[, !pos, drop = FALSE]
      in_null <- rowSums(null_vecs^2) > tol
      res <- rep(Inf, p)
      if (any(!in_null) && any(pos)) {
        v_pos <- eig$vectors[!in_null, pos, drop = FALSE]
        res[!in_null] <- rowSums(sweep(v_pos^2, 2L, eig$values[pos], "/"))
      }
      res
    }
  )
  out <- vifs[cols]
  names(out) <- var_names[cols]
  out
}

# estimate the variance inflation factor
# vif_fast only works with continuous variables
# note that cols are indices of the columns of interest
vif_fast <- function(data_mat, cols = NULL) {
  if (inherits(data_mat, "data.frame")) {
    data_mat <- as.matrix(data_mat)
  }
  vif_from_cor(stats::cor(data_mat), cols = cols)
}
