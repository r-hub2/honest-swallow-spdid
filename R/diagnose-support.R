# Gate I3: descriptive and identifying-support diagnostics.
# No estimator, control-group selection, significance-based threshold, or
# modification to the I1/I2 exposure design is performed here.

#' Diagnose treatment-exposure support without estimating an effect
#'
#' @description Reports raw support, the distribution of S, and, when an
#'   explicit model specification is provided, identifying support using a
#'   Frisch-Waugh-Lovell (FWL) projection. This is a diagnostic, not an
#'   identification certificate. The existing design and W remain untouched.
#' @param design An `exposure_design` with exposure already attached through
#'   `add_exposure()`.
#' @param level One of `raw`, `distribution`, `identifier`, `effective`. Higher
#'   levels include the results from earlier levels.
#' @param specification For `identifier` or `effective`, a named list with
#'   `model` (`unrestricted`, `restricted` or `no_exposure`), `fixed_effects`
#'   (explicit column names), `outcome` (a finite numeric outcome column),
#'   `controls` (numeric column names), `sample` (logical vector or the name
#'   of an explicit logical inclusion column), and `weights` (numeric column
#'   name, numeric vector, or NULL for equal weights). No row is omitted
#'   silently. All terms besides the target component are included in its
#'   FWL projection. No coefficient is estimated.
#' @param rare_n Descriptive rare-cell flag when observations or distinct
#'   physical units in a cell are fewer than this value. Never filters data.
#' @param quantile_probs Quantile probabilities for the distribution of S.
#' @param overlap_probs Central quantile range for positive-S overlap between
#'   currently treated and currently untreated observations.
#' @param tol Relative numerical threshold for zero FWL residual energy.
#' @param max_dense_bytes Maximum nominal dense design-matrix size in bytes.
#'   The dense backend errors if the limit is exceeded; the scalable backend
#'   does not build that matrix. This argument is not a peak-memory limit.
#' @param backend One of `dense` (the historical backend and default),
#'   `scalable` (weighted FE absorption and sparse/graph FE rank), or `auto`
#'   (choose scalable when the dense nominal matrix exceeds the limit).
#' @param tol_fe Iterative fixed-effect absorption tolerance (scalable only).
#' @param rank_tol Sparse QR tolerance for 3+ fixed effects (scalable only).
#' @param fe_max_iter Maximum fixed-effect absorption iterations (scalable only).
#' @param max_sparse_nnz Limit on nonzero entries of the sparse FE rank
#'   matrix for 3+ fixed effects; QR fill-in can still require more memory.

#' @return An S3 `exposure_support` with `raw`, `distribution`, `residualized`,
#'   `effective`, and provenance. Undefined quantities are NA, not zero.
#' @export
#' @examples
#' p <- data.frame(id = rep(c("A", "B"), each = 2),
#'                 t = rep(2020:2021, times = 2), D = c(0, 1, 0, 0))
#' W <- matrix(c(0, 1, 1, 0), 2, byrow = TRUE)
#' d <- exposure_design(p, "id", "t", "D")
#' m <- exposure_map(W, c("A", "B"), c("A", "B"),
#'                   mechanism = "synthetic", justification = "example")
#' x <- add_exposure(d, m)
#' diagnose_support(x, level = "raw")
diagnose_support <- function(design,
                             level = c("raw", "distribution", "identifier", "effective"),
                             specification = NULL, rare_n = 5L,
                             quantile_probs = c(0, .05, .25, .5, .75, .95, 1),
                             overlap_probs = c(.05, .95),
                             tol = 1e-10, max_dense_bytes = 512 * 1024^2,
                             backend = c("dense", "scalable", "auto"),
                             tol_fe = 1e-10, rank_tol = 1e-10,
                             fe_max_iter = 5000L, max_sparse_nnz = 5e7) {
  level <- match.arg(level)
  backend <- match.arg(backend)
  validate_exposure_design(design)
  if (is.null(design$exposure) ||
      !inherits(design$exposure$states, "exposure_states")) {
    stop("Support requires known exposure from `add_exposure()`.", call. = FALSE)
  }
  if (!is.numeric(rare_n) || length(rare_n) != 1L || is.na(rare_n) ||
      !is.finite(rare_n) || rare_n < 1 || rare_n != floor(rare_n)) {
    stop("`rare_n` must be a positive integer.", call. = FALSE)
  }
  if (!is.numeric(quantile_probs) || !length(quantile_probs) ||
      anyNA(quantile_probs) || any(!is.finite(quantile_probs)) ||
      any(quantile_probs < 0 | quantile_probs > 1) ||
      is.unsorted(quantile_probs, strictly = TRUE)) {
    stop("`quantile_probs` must be distinct, increasing values in [0,1].",
         call. = FALSE)
  }
  if (!is.numeric(overlap_probs) || length(overlap_probs) != 2L ||
      anyNA(overlap_probs) || any(!is.finite(overlap_probs)) ||
      overlap_probs[1] < 0 || overlap_probs[2] > 1 ||
      overlap_probs[1] >= overlap_probs[2]) {
    stop("`overlap_probs` must define an ordered interval in [0,1].",
         call. = FALSE)
  }
  if (!is.numeric(tol) || length(tol) != 1L || is.na(tol) ||
      !is.finite(tol) || tol <= 0) {
    stop("`tol` must be one positive finite number.", call. = FALSE)
  }
  if (!is.numeric(max_dense_bytes) || length(max_dense_bytes) != 1L ||
      is.na(max_dense_bytes) || !is.finite(max_dense_bytes) ||
      max_dense_bytes <= 0) {
    stop("`max_dense_bytes` must be positive and finite.", call. = FALSE)
  }
  d <- design$data
  f <- design$fields
  st <- design$exposure$states$data
  if (nrow(d) != nrow(st) ||
      !identical(as.character(d[[f$unit]]), as.character(st$unit_id)) ||
      !identical(as.character(d[[f$time]]), as.character(st$period)) ||
      !identical(as.integer(d[[f$treatment]]), as.integer(st$D))) {
    stop("Exposure states and design rows are not aligned; no implicit join.",
         call. = FALSE)
  }
  if (anyNA(st$S) || any(!is.finite(st$S)) ||
      any(st$S < 0) || any(!st$state %in% c("00", "01", "10", "11"))) {
    stop("Exposure data are invalid.", call. = FALSE)
  }

  raw <- .spdid_support_raw(design, st, as.integer(rare_n))
  dist <- list()
  ident <- list()
  eff <- list()
  if (level %in% c("distribution", "identifier", "effective")) {
    dist <- .spdid_support_distribution(st, quantile_probs, overlap_probs)
  }
  if (level %in% c("identifier", "effective")) {
    selected_backend <- backend
    if (backend == "auto") {
      selected_backend <- if (.spdid_fwl_would_exceed_dense(
          design, specification, max_dense_bytes)) "scalable" else "dense"
    }
    if (selected_backend == "dense") {
      ident <- .spdid_support_identifier(design, st, specification,
                                         tol, max_dense_bytes)
    } else {
      for (v in list(tol_fe, rank_tol)) {
        if (!is.numeric(v) || length(v) != 1L || is.na(v) ||
            !is.finite(v) || v <= 0)
          stop("Scalable FWL tolerances must be positive finite scalars.",
               call. = FALSE)
      }
      if (!is.numeric(fe_max_iter) || length(fe_max_iter) != 1L ||
          is.na(fe_max_iter) || !is.finite(fe_max_iter) ||
          fe_max_iter < 1 || fe_max_iter != floor(fe_max_iter))
        stop("fe_max_iter must be a positive integer.", call. = FALSE)
      if (!is.numeric(max_sparse_nnz) || length(max_sparse_nnz) != 1L ||
          is.na(max_sparse_nnz) || !is.finite(max_sparse_nnz) ||
          max_sparse_nnz < 1)
        stop("max_sparse_nnz must be positive and finite.", call. = FALSE)
      part <- .spdid_fwl_residualized(
        design, specification, tol, tol_fe, fe_max_iter,
        rank_tol, max_sparse_nnz)
      ident <- part$residualized
    }
  }
  if (level == "effective") {
    eff <- .spdid_support_effective(ident, st, as.character(d[[f$unit]]))
  }
  ans <- .new_exposure_support(
    raw = raw, distribution = dist, residualized = ident, effective = eff,
    identifying_computed = level %in% c("identifier", "effective")
  )
  ans$provenance <- list(
    gate = "I3", level = level, physical_unit = f$unit, time = f$time,
    exposure_name = design$exposure$name,
    normalized_W = design$exposure$map$normalization,
    threshold = design$exposure$exposure_threshold,
    rare_n = as.integer(rare_n), quantile_probs = quantile_probs,
    overlap_probs = overlap_probs,
    specification = if (level %in% c("identifier", "effective"))
      ident$specification else NULL,
    note = "Diagnostic only: 00 is not an automatically selected control group."
  )
  if (level %in% c("identifier", "effective") &&
      selected_backend == "scalable") {
    attr(ans, "g2_backend_diagnostics") <- part$diagnostics
  }
  ans
}

.spdid_support_cell_table <- function(st, group_value, group_label, rare_n) {
  # Include empty treatment-exposure cells for every explicit group.
  allowed <- c("00", "01", "10", "11")
  group_value <- as.character(group_value)
  levels_group <- unique(group_value)
  g <- rep(levels_group, each = length(allowed))
  s <- rep(allowed, times = length(levels_group))
  out <- data.frame(group = g, state = s,
                    observations = integer(length(g)),
                    physical_units = integer(length(g)),
                    structural_zero_observations = integer(length(g)),
                    stringsAsFactors = FALSE)
  for (k in seq_along(g)) {
    sel <- group_value == g[k] & st$state == s[k]
    out$observations[k] <- sum(sel)
    out$physical_units[k] <- length(unique(as.character(st$unit_id[sel])))
    out$structural_zero_observations[k] <-
      sum(st$structural_isolate[sel])
  }
  names(out)[1L] <- group_label
  out$empty <- out$observations == 0L
  out$rare_observations <- out$observations > 0L & out$observations < rare_n
  out$rare_physical_units <- out$physical_units > 0L &
    out$physical_units < rare_n
  out
}

.spdid_support_raw <- function(design, st, rare_n) {
  map <- design$exposure$map
  wsum <- if (inherits(map$W, "Matrix")) {
    if (!requireNamespace("Matrix", quietly = TRUE))
      stop("Matrix package required for sparse W.", call. = FALSE)
    as.numeric(Matrix::rowSums(map$W))
  } else as.numeric(base::rowSums(map$W))
  lookup <- match(as.character(st$unit_id), as.character(map$receiver_ids))
  if (anyNA(lookup)) stop("Missing receivers in exposure map.", call. = FALSE)
  st$structural_isolate <- wsum[lookup] == 0
  times <- sort(unique(st$period))
  physical <- unique(as.character(st$unit_id))
  per_cell <- .spdid_support_cell_table(st, as.character(st$period),
                                        "period", rare_n)
  # Preserve the original time type for joins/export (including Date).
  per_cell$period <- times[match(per_cell$period, as.character(times))]
  all_states <- .spdid_support_cell_table(st,
                                        rep("all", nrow(st)), "sample", rare_n)
  per_unit <- data.frame(
    unit_id = physical,
    observations = vapply(physical, function(k)
      sum(as.character(st$unit_id) == k), integer(1)),
    n_periods_observed = vapply(physical, function(k)
      length(unique(st$period[as.character(st$unit_id) == k])), integer(1)),
    structural_isolate = as.logical(wsum[match(physical,
                                        as.character(map$receiver_ids))] == 0),
    stringsAsFactors = FALSE
  )
  per_unit$missing_observed_calendar_periods <- length(times) -
    per_unit$n_periods_observed
  by_cohort <- NULL
  if (!is.null(design$fields$first_treat)) {
    col <- design$data[[design$fields$first_treat]]
    # NA means unknown cohort status, not never treated.
    cohorts <- ifelse(is.na(col), "(unknown)", as.character(col))
    by_cohort <- .spdid_support_cell_table(st, cohorts, "cohort", rare_n)
  }
  list(
    by_state = all_states, by_period_state = per_cell,
    by_cohort_state = by_cohort, by_physical_unit = per_unit,
    summary = list(
      n_observations = nrow(st), n_physical_units = length(physical),
      n_observed_periods = length(times),
      unobserved_unit_period_pairs = sum(per_unit$missing_observed_calendar_periods),
      n_structural_isolates = sum(per_unit$structural_isolate),
      n_structural_isolate_observations = sum(st$structural_isolate),
      n_missing_exposure = sum(is.na(st$S)),
      note = "Missing unit-periods are distinct from known structural zeros."
    )
  )
}

.spdid_support_distribution <- function(st, probs, overlap_probs) {
  qfun <- function(x) {
    if (!length(x)) return(rep(NA_real_, length(probs)))
    as.numeric(stats::quantile(x, probs = probs, names = FALSE, na.rm = FALSE))
  }
  states <- c("00", "01", "10", "11")
  tab <- do.call(rbind, lapply(
    c("all", "D0", "D1", states), function(g) {
      sel <- if (g == "all") rep(TRUE, nrow(st)) else if (g == "D0") {
        st$D == 0L
      } else if (g == "D1") {
        st$D == 1L
      } else st$state == g
      s <- st$S[sel]
      pos <- s[s > 0]
      rbind(
        data.frame(group = g, population = "all_S", n = length(s),
                   positive_n = length(pos), positive_share = if (length(s))
                     length(pos) / length(s) else NA_real_,
                   prob = probs, value = qfun(s), stringsAsFactors = FALSE),
        data.frame(group = g, population = "positive_S", n = length(pos),
                   positive_n = length(pos), positive_share = if (length(s))
                     length(pos) / length(s) else NA_real_,
                   prob = probs, value = qfun(pos), stringsAsFactors = FALSE)
      )
    }
  ))
  x0 <- st$S[st$D == 0L & st$S > 0]
  x1 <- st$S[st$D == 1L & st$S > 0]
  has_both <- length(x0) > 0L && length(x1) > 0L
  lo <- hi <- NA_real_
  if (has_both) {
    lo <- max(as.numeric(stats::quantile(x0, overlap_probs[1])),
              as.numeric(stats::quantile(x1, overlap_probs[1])))
    hi <- min(as.numeric(stats::quantile(x0, overlap_probs[2])),
              as.numeric(stats::quantile(x1, overlap_probs[2])))
  }
  present_overlap <- has_both && (lo <= hi)
  overlap <- data.frame(
    group_comparison = "D0_positive_vs_D1_positive",
    lower_prob = overlap_probs[1], upper_prob = overlap_probs[2],
    n_d0_positive = length(x0), n_d1_positive = length(x1),
    lower_intersection = lo, upper_intersection = hi,
    has_overlap = present_overlap,
    d0_in_intersection = if (present_overlap) sum(x0 >= lo & x0 <= hi) else NA_integer_,
    d1_in_intersection = if (present_overlap) sum(x1 >= lo & x1 <= hi) else NA_integer_,
    stringsAsFactors = FALSE
  )
  list(quantiles = tab, overlap = overlap,
       positive_exposure_note = "S>0 uses exact positivity, independent of E threshold.",
       overlap_note = "Central quantile intersection is descriptive, not a sample filter or identification test.")
}

.spdid_support_spec <- function(design, spec) {
  if (!is.list(spec) || is.null(names(spec))) {
    stop("`specification` must be an explicit named list.", call. = FALSE)
  }
  required <- c("model", "fixed_effects", "outcome")
  if (!all(required %in% names(spec))) {
    stop("`specification` needs model, fixed_effects and outcome.", call. = FALSE)
  }
  model <- spec$model
  .spdid_scalar_choice(model, c("unrestricted", "restricted", "no_exposure"), "model")
  fe <- spec$fixed_effects
  if (!is.character(fe) || anyNA(fe) || any(!nzchar(fe)) ||
      anyDuplicated(fe)) stop("`fixed_effects` must contain unique column names.", call. = FALSE)
  if (!is.character(spec$outcome) || length(spec$outcome) != 1L ||
      is.na(spec$outcome) || !nzchar(spec$outcome)) {
    stop("`outcome` must name one column; no outcome is estimated.", call. = FALSE)
  }
  ctrl <- if (is.null(spec$controls)) character() else spec$controls
  if (!is.character(ctrl) || anyNA(ctrl) || any(!nzchar(ctrl)) ||
      anyDuplicated(ctrl)) stop("`controls` must be unique column names.", call. = FALSE)
  # Controls and FE need explicit, available columns; no formula parsing.
  required_cols <- unique(c(fe, ctrl, spec$outcome))
  if (any(!required_cols %in% names(design$data))) {
    stop("Missing specification columns: ",
         paste(setdiff(required_cols, names(design$data)), collapse = ", "),
         call. = FALSE)
  }
  if (length(intersect(fe, ctrl))) {
    stop("A column cannot be both a fixed effect and control.", call. = FALSE)
  }
  list(model = model, fixed_effects = fe, controls = ctrl,
       outcome = spec$outcome, sample = spec$sample, weights = spec$weights)
}

.spdid_support_identifier <- function(design, st, specification,
                                      tol, max_dense_bytes) {
  spec <- .spdid_support_spec(design, specification)
  d <- design$data
  n <- nrow(d)
  inc <- if (is.null(spec$sample)) rep(TRUE, n) else if (
    is.character(spec$sample) && length(spec$sample) == 1L) {
      if (!(spec$sample %in% names(d)))
        stop("Unknown inclusion column in `sample`.", call. = FALSE)
      d[[spec$sample]]
    } else spec$sample
  if (!is.logical(inc) || length(inc) != n || anyNA(inc)) {
    stop("Sample inclusion must be a known logical vector of panel length.", call. = FALSE)
  }
  if (!any(inc)) stop("The selected estimation sample is empty.", call. = FALSE)
  y <- d[[spec$outcome]]
  if (!is.numeric(y) || anyNA(y[inc]) || any(!is.finite(y[inc]))) {
    stop("Selected outcome must be numeric and finite; choose sample explicitly.",
         call. = FALSE)
  }
  wt <- if (is.null(spec$weights)) rep(1, n) else if (
    is.character(spec$weights) && length(spec$weights) == 1L) {
      if (!(spec$weights %in% names(d)))
        stop("Unknown weights column.", call. = FALSE)
      d[[spec$weights]]
    } else spec$weights
  if (!is.numeric(wt) || length(wt) != n ||
      anyNA(wt[inc]) || any(!is.finite(wt[inc])) ||
      any(wt[inc] <= 0)) {
    stop("Estimation weights must be known, finite and strictly positive in the selected sample.",
         call. = FALSE)
  }
  for (nm in spec$fixed_effects) {
    if (anyNA(d[[nm]][inc])) stop("Missing fixed-effect ID: ", nm, call. = FALSE)
  }
  for (nm in spec$controls) {
    v <- d[[nm]][inc]
    if (!is.numeric(v) || anyNA(v) || any(!is.finite(v))) {
      stop("Controls must be numeric and complete in selected sample: ",
           nm, call. = FALSE)
    }
  }
  d0 <- as.numeric(st$D[inc])
  s0 <- as.numeric(st$S[inc])
  terms <- switch(spec$model,
    unrestricted = cbind(D = d0, DS = d0 * s0, US = (1 - d0) * s0),
    restricted = cbind(D = d0, S = s0),
    no_exposure = cbind(D = d0)
  )
  n_sel <- sum(inc)
  estimated_fe_columns <- sum(vapply(spec$fixed_effects, function(nm) {
    max(0L, length(unique(as.character(d[[nm]][inc]))) - 1L)
  }, integer(1)))
  estimated_cols <- 1L + estimated_fe_columns + length(spec$controls) +
    ncol(terms) - 1L
  if (as.double(n_sel) * as.double(estimated_cols) * 8 > max_dense_bytes) {
    stop("FWL dense projection exceeds max_dense_bytes; no automatic approximation.",
         call. = FALSE)
  }
  X <- matrix(1, n_sel, 1L, dimnames = list(NULL, "(Intercept)"))
  for (nm in spec$fixed_effects) {
    g <- factor(as.character(d[[nm]][inc]))
    nlevels_g <- nlevels(g)
    if (nlevels_g > 1L) {
      mm <- stats::model.matrix(~ g - 1)
      mm <- mm[, -1L, drop = FALSE]
      colnames(mm) <- paste0("FE:", nm, ":", levels(g)[-1L])
      X <- cbind(X, mm)
    }
  }
  if (length(spec$controls)) {
    for (nm in spec$controls) {
      X <- cbind(X, as.numeric(d[[nm]][inc]))
      colnames(X)[ncol(X)] <- paste0("control:", nm)
    }
  }
  n_col <- ncol(X) + ncol(terms) - 1L
  if (as.double(n_sel) * as.double(n_col) * 8 > max_dense_bytes) {
    stop("FWL dense projection exceeds max_dense_bytes; no automatic approximation.",
         call. = FALSE)
  }
  root_w <- sqrt(wt[inc])
  out <- vector("list", ncol(terms))
  names(out) <- colnames(terms)
  rows <- vector("list", ncol(terms))
  for (j in seq_len(ncol(terms))) {
    idx_other <- seq_len(ncol(terms)) != j
    X_other <- if (any(idx_other)) cbind(X, terms[, idx_other, drop = FALSE]) else X
    xw <- X_other * root_w
    z <- terms[, j]
    zw <- z * root_w
    fitted <- stats::lm.fit(x = xw, y = zw, tol = tol, singular.ok = TRUE)
    rw <- as.numeric(fitted$residuals)
    energy <- sum(rw^2)
    base_energy <- sum(zw^2)
    identified <- energy > tol * max(1, base_energy)
    out[[j]] <- list(
      term = colnames(terms)[j],
      residuals = as.numeric(rw / root_w),
      weighted_residuals = rw,
      selected_indices = which(inc),
      rank_other = fitted$rank,
      n_columns_other = ncol(X_other),
      identified = identified,
      weighted_residual_ss = energy,
      weighted_original_ss = base_energy
    )
    rows[[j]] <- data.frame(
      term = colnames(terms)[j], n_observations = n_sel,
      rank_other = fitted$rank, n_columns_other = ncol(X_other),
      other_collinear = fitted$rank < ncol(X_other),
      weighted_residual_ss = energy, identified = identified,
      stringsAsFactors = FALSE
    )
  }
  list(
    summary = do.call(rbind, rows), components = out,
    specification = list(model = spec$model, fixed_effects = spec$fixed_effects,
                         controls = spec$controls, outcome = spec$outcome,
                         sample = if (is.null(spec$sample)) "all rows" else
                           if (is.character(spec$sample)) spec$sample else "logical vector",
                         weights = if (is.null(spec$weights)) "unit" else
                           if (is.character(spec$weights)) spec$weights else "numeric vector",
                         selected_n = n_sel, excluded_n = n - n_sel),
    note = "FWL against fixed effects, controls and every OTHER model regressor; no effect coefficient estimated."
  )
}

.spdid_support_effective <- function(ident, st, physical) {
  vals <- lapply(ident$components, function(z) {
    ids <- physical[z$selected_indices]
    # Weighted residual energy is appropriate for weighted FWL; unit
    # weights reduce to the formula sum_t z_tilde_it^2.
    weighted_sq <- as.numeric(z$weighted_residuals)^2
    q_raw <- as.numeric(rowsum(weighted_sq, group = ids, reorder = TRUE)[, 1L])
    unit_ids <- rownames(rowsum(weighted_sq, group = ids, reorder = TRUE))
    if (!isTRUE(z$identified)) {
      q <- rep(NA_real_, length(unit_ids))
      n_eff <- NA_real_
      concentration_top5 <- NA_real_
      concentration_top10 <- NA_real_
    } else {
      q <- q_raw / sum(q_raw)
      n_eff <- 1 / sum(q^2)
      concentration_top5 <- sum(utils::head(sort(q, decreasing = TRUE), 5L))
      concentration_top10 <- sum(utils::head(sort(q, decreasing = TRUE), 10L))
    }
    tab <- data.frame(unit_id = unit_ids,
                      weighted_residual_ss = q_raw,
                      q = q,
                      stringsAsFactors = FALSE)
    tab <- tab[order(-tab$weighted_residual_ss, tab$unit_id), , drop = FALSE]
    rownames(tab) <- NULL
    list(table = tab, summary = data.frame(
      term = z$term, identified = isTRUE(z$identified),
      n_physical_units = length(unit_ids),
      N_eff = n_eff,
      max_q = if (isTRUE(z$identified)) max(q) else NA_real_,
      top5_share = concentration_top5, top10_share = concentration_top10,
      sum_q = if (isTRUE(z$identified)) sum(q) else NA_real_,
      stringsAsFactors = FALSE
    ))
  })
  list(summary = do.call(rbind, lapply(vals, `[[`, "summary")),
       by_component = lapply(vals, `[[`, "table"),
       note = "N_eff is descriptive concentration, not an SE adjustment or corrected cluster count.")
}
