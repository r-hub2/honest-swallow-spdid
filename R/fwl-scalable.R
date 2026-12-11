# Internal scalable-FWL kernel (spdid 0.1.1 candidate).
# Weighted FE absorption uses fixest::demean; rank for 2 FE is computed from
# bipartite connected components and rank for 3+ FE uses a guarded sparse QR.
# This code is part of an UNPUBLISHED source candidate, not the stable release.
# No automatic row selection or dense FE expansion occurs in this backend.

.spdid_fwl_fe_rank_graph <- function(a, b, n_a, n_b) {
  # Bipartite graph for exactly two FE sets. rank(FE dummies + intercept)
  # = n_levels(a) + n_levels(b) - n_connected_components.
  k <- n_a + n_b
  parent <- seq_len(k)
  size <- rep.int(1L, k)
  find <- function(v) {
    while (parent[v] != v) {
      parent[v] <<- parent[parent[v]]
      v <- parent[v]
    }
    v
  }
  for (i in seq_along(a)) {
    ra <- find(a[i]); rb <- find(n_a + b[i])
    if (ra != rb) {
      if (size[ra] < size[rb]) {
        tmp <- ra; ra <- rb; rb <- tmp
      }
      parent[rb] <- ra
      size[ra] <- size[ra] + size[rb]
    }
  }
  roots <- vapply(seq_len(k), find, integer(1L))
  as.integer(k - length(unique(roots)))
}

.spdid_fwl_fe_rank_sparse <- function(factors, root_w, tol,
                                      max_sparse_nnz = 5e7) {
  # Reference-cell coded FE matrix: intercept + one column for each
  # level other than the first. Sparse QR (NOT a dense N x K matrix).
  n <- length(root_w)
  lens <- vapply(factors, nlevels, integer(1L))
  k <- 1 + sum(pmax(0L, lens - 1L))
  nnz <- as.double(n) + sum(vapply(factors, function(f) sum(as.integer(f) > 1L), numeric(1L)))
  if (nnz > max_sparse_nnz) {
    stop("Sparse FE rank matrix exceeds max_sparse_nnz; no unverified rank approximation.",
         call. = FALSE)
  }
  ii <- vector("list", length(factors) + 1L)
  jj <- vector("list", length(factors) + 1L)
  xx <- vector("list", length(factors) + 1L)
  ii[[1L]] <- seq_len(n)
  jj[[1L]] <- rep.int(1L, n)
  xx[[1L]] <- root_w
  offset <- 1L
  for (h in seq_along(factors)) {
    fcode <- as.integer(factors[[h]])
    keep <- which(fcode > 1L)
    ii[[h + 1L]] <- keep
    jj[[h + 1L]] <- offset + fcode[keep] - 1L
    xx[[h + 1L]] <- root_w[keep]
    offset <- offset + max(0L, lens[h] - 1L)
  }
  B <- Matrix::sparseMatrix(i = unlist(ii, use.names = FALSE),
                             j = unlist(jj, use.names = FALSE),
                             x = unlist(xx, use.names = FALSE),
                             dims = c(n, k), giveCsparse = TRUE)
  # Specifying qr.R avoids the rankMatrix default SVD/dense-coercion path.
  ans <- Matrix::rankMatrix(B, method = "qr.R", tol = tol)
  rk <- as.integer(ans[1L])
  if (!is.finite(rk) || rk < 1L || rk > min(n, k)) {
    stop("Sparse QR returned an invalid FE rank.", call. = FALSE)
  }
  rk
}

.spdid_fwl_fe_rank <- function(factors, w, tol, max_sparse_nnz) {
  k <- length(factors)
  if (k == 0L) return(list(rank = 1L, method = "intercept"))
  if (k == 1L) return(list(rank = nlevels(factors[[1L]]), method = "one_fe_levels"))
  if (k == 2L) {
    rk <- .spdid_fwl_fe_rank_graph(as.integer(factors[[1L]]),
                                   as.integer(factors[[2L]]),
                                   nlevels(factors[[1L]]),
                                   nlevels(factors[[2L]]))
    return(list(rank = rk, method = "two_fe_graph"))
  }
  list(rank = .spdid_fwl_fe_rank_sparse(factors, sqrt(w), tol, max_sparse_nnz),
       method = "sparse_qr")
}

.spdid_fwl_selected_data <- function(design, spec) {
  # Match the 0.1.0 explicit-sample and weight semantics; errors instead of
  # removing NA / singleton rows or recoding invalid weights.
  d <- design$data
  st <- design$exposure$states$data
  n <- nrow(d)
  inc <- if (is.null(spec$sample)) rep(TRUE, n) else if (
    is.character(spec$sample) && length(spec$sample) == 1L) {
      if (!(spec$sample %in% names(d)))
        stop("Unknown inclusion column in `sample`.", call. = FALSE)
      d[[spec$sample]]
    } else spec$sample
  if (!is.logical(inc) || length(inc) != n || anyNA(inc))
    stop("Sample inclusion must be a known logical vector of panel length.", call. = FALSE)
  if (!any(inc)) stop("The selected estimation sample is empty.", call. = FALSE)
  y <- d[[spec$outcome]]
  if (!is.numeric(y) || anyNA(y[inc]) || any(!is.finite(y[inc])))
    stop("Selected outcome must be numeric and finite; choose sample explicitly.", call. = FALSE)
  wt <- if (is.null(spec$weights)) rep(1, n) else if (
    is.character(spec$weights) && length(spec$weights) == 1L) {
      if (!(spec$weights %in% names(d))) stop("Unknown weights column.", call. = FALSE)
      d[[spec$weights]]
    } else spec$weights
  if (!is.numeric(wt) || length(wt) != n || anyNA(wt[inc]) ||
      any(!is.finite(wt[inc])) || any(wt[inc] <= 0))
    stop("Estimation weights must be known, finite and strictly positive in the selected sample.",
         call. = FALSE)
  for (nm in spec$fixed_effects) {
    if (anyNA(d[[nm]][inc])) stop("Missing fixed-effect ID: ", nm, call. = FALSE)
  }
  for (nm in spec$controls) {
    x <- d[[nm]][inc]
    if (!is.numeric(x) || anyNA(x) || any(!is.finite(x)))
      stop("Controls must be numeric and complete in selected sample: ", nm,
           call. = FALSE)
  }
  list(inc = inc, w = as.numeric(wt[inc]), selected_n = sum(inc),
       D = as.numeric(st$D[inc]), S = as.numeric(st$S[inc]))
}

.spdid_fwl_residualized <- function(design, specification, tol, tol_fe,
                                   iterations, rank_tol, max_sparse_nnz) {
  if (!requireNamespace("fixest", quietly = TRUE) ||
      !requireNamespace("Matrix", quietly = TRUE)) {
    stop("Scalable FWL requires suggested packages fixest and Matrix.", call. = FALSE)
  }
  spec <- .spdid_support_spec(design, specification)
  sel <- .spdid_fwl_selected_data(design, spec)
  d <- design$data
  inc <- sel$inc
  n <- sel$selected_n
  w <- sel$w
  root <- sqrt(w)
  D <- sel$D; S <- sel$S
  terms <- switch(spec$model,
                  unrestricted = cbind(D = D, DS = D * S, US = (1 - D) * S),
                  restricted = cbind(D = D, S = S),
                  no_exposure = cbind(D = D))
  ctrl <- if (length(spec$controls)) {
    as.matrix(d[inc, spec$controls, drop = FALSE])
  } else matrix(numeric(), n, 0L)
  x <- cbind(ctrl, terms)
  fe_factors <- lapply(spec$fixed_effects,
                       function(nm) factor(as.character(d[[nm]][inc])))
  names(fe_factors) <- spec$fixed_effects
  fe_rank <- .spdid_fwl_fe_rank(fe_factors, w, rank_tol, max_sparse_nnz)
  n_columns_fe <- 1L + sum(vapply(fe_factors,
                                 function(f) max(0L, nlevels(f) - 1L), integer(1L)))
  f <- if (length(fe_factors)) {
    as.data.frame(fe_factors, stringsAsFactors = TRUE)
  } else {
    data.frame(.intercept = factor(rep.int("all", n)))
  }
  # Demeaning ALL targets/controls together guarantees a common projection.
  dm <- fixest::demean(
    X = x, f = f, weights = w, na.rm = FALSE, as.matrix = TRUE,
    tol = tol_fe, iter = as.integer(iterations), nthreads = 1L,
    notes = FALSE)
  dm <- as.matrix(dm)
  if (!identical(dim(dm), dim(x)) || anyNA(dm) || any(!is.finite(dm)))
    stop("FE absorption did not preserve shape/finite observations.", call. = FALSE)
  # Diagnostic for inexact FE projection: weighted means of demeaned
  # regressors must vanish within every FE level; DO NOT silently accept
  # a solver that failed to converge.
  max_moment <- 0
  for (ff in f) {
    group_total <- as.numeric(rowsum(w, ff, reorder = TRUE)[, 1L])
    for (j in seq_len(ncol(dm))) {
      sumwx <- as.numeric(rowsum(w * dm[, j], ff, reorder = TRUE)[, 1L])
      moment <- max(abs(sumwx / group_total))
      max_moment <- max(max_moment, moment)
    }
  }
  moment_scale <- max(1, max(abs(x)))
  if (!is.finite(max_moment) || max_moment > 25 * sqrt(tol_fe) * moment_scale)
    stop("Fixed-effect demeaning failed weighted FE orthogonality check.", call. = FALSE)

  controls_n <- ncol(ctrl)
  out <- vector("list", ncol(terms))
  names(out) <- colnames(terms)
  rows <- vector("list", ncol(terms))
  for (j in seq_len(ncol(terms))) {
    z_col <- controls_n + j
    idx_other <- setdiff(seq_len(ncol(dm)), z_col)
    z <- terms[, j]
    d_z <- dm[, z_col]
    if (length(idx_other)) {
      X_other <- dm[, idx_other, drop = FALSE]
      fwl <- stats::lm.fit(x = X_other * root, y = d_z * root,
                           tol = tol, singular.ok = TRUE)
      rw <- as.numeric(fwl$residuals)
      rank_within <- as.integer(fwl$rank)
    } else {
      rw <- as.numeric(d_z * root)
      rank_within <- 0L
    }
    rk <- as.integer(fe_rank$rank + rank_within)
    nominal <- n_columns_fe + length(idx_other)
    if (rk > min(n, nominal)) stop("FWL rank exceeds matrix bounds.", call. = FALSE)
    energy <- sum(rw^2)
    base_energy <- sum((root * z)^2)
    identified <- energy > tol * max(1, base_energy)
    out[[j]] <- list(
      term = colnames(terms)[j], residuals = as.numeric(rw / root),
      weighted_residuals = rw, selected_indices = which(inc),
      rank_other = rk, n_columns_other = nominal,
      identified = identified, weighted_residual_ss = energy,
      weighted_original_ss = base_energy)
    rows[[j]] <- data.frame(
      term = colnames(terms)[j], n_observations = n,
      rank_other = rk, n_columns_other = nominal,
      other_collinear = rk < nominal,
      weighted_residual_ss = energy, identified = identified,
      stringsAsFactors = FALSE)
  }
  ident <- list(
    summary = do.call(rbind, rows), components = out,
    specification = list(
      model = spec$model, fixed_effects = spec$fixed_effects,
      controls = spec$controls, outcome = spec$outcome,
      sample = if (is.null(spec$sample)) "all rows" else
        if (is.character(spec$sample)) spec$sample else "logical vector",
      weights = if (is.null(spec$weights)) "unit" else
        if (is.character(spec$weights)) spec$weights else "numeric vector",
      selected_n = n, excluded_n = nrow(d) - n),
    note = "FWL against fixed effects, controls and every OTHER model regressor; no effect coefficient estimated.")
  list(residualized = ident,
       diagnostics = list(fe_rank = fe_rank$rank, fe_rank_method = fe_rank$method,
                          fe_columns_nominal = n_columns_fe,
                          max_fe_weighted_mean = max_moment,
                          moment_scale = moment_scale,
                          iterations_limit = iterations, fe_tol = tol_fe))
}


.spdid_fwl_would_exceed_dense <- function(design, specification,
                                          max_dense_bytes) {
  spec <- .spdid_support_spec(design, specification)
  sel <- .spdid_fwl_selected_data(design, spec)
  dat <- design$data
  n_fe_columns <- sum(vapply(spec$fixed_effects, function(nm) {
    max(0L, length(unique(as.character(dat[[nm]][sel$inc]))) - 1L)
  }, integer(1L)))
  n_terms <- switch(spec$model, unrestricted = 3L, restricted = 2L,
                    no_exposure = 1L)
  n_nominal <- 1L + n_fe_columns + length(spec$controls) + n_terms - 1L
  as.double(sel$selected_n) * as.double(n_nominal) * 8 > max_dense_bytes
}
