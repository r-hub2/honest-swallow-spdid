# Gate I4: the static JRS estimators, via fixest only.
# Point estimation and sample reconciliation; I5 owns inference and contrasts.

#' Estimate a static JRS treatment and exposure specification
#'
#' @description Fits exactly one explicitly selected static model using
#'   `fixest::feols`. Does not choose models, change W, or infer controls.
#'   Coefficients and the actually used sample are returned; inference,
#'   Use `exposure_inference()`, `exposure_tests()` and `exposure_effects()` for inference and conditional effects.
#' @param design `exposure_design` with exposure attached via `add_exposure()`.
#' @param outcome Name of a finite numeric outcome column in `design$data`.
#' @param model Explicit choice: `no_exposure`, `restricted`, `unrestricted`.
#' @param fixed_effects Explicit vector of fixed-effect column names.
#'   For the canonical ULEZ model use `c("code", "month")`.
#' @param controls Explicit numeric controls, default none.
#' @param sample Optional logical vector or logical inclusion-column name.
#'   No automatic handling of missing values is permitted.
#' @param weights Optional strictly positive numeric vector or column name.
#'   Defaults to equal weights. This does not select an inference method.
#' @return S3 `exposure_fit`. `estimation$model_object` is the `fixest`
#'   object; `estimation$coefficients` is a data.frame with standardized
#'   names `D`, `S`, `DS`, `US` and `controls` as applicable. `sample_rows`
#'   are indices of `design$data`; `sample_keys` records the physical IDs
#'   and periods in their original order. `effects` and `inference` are empty
#'   until inference or conditional effects are explicitly requested.
#' @export
estimate_exposure <- function(design, outcome, model, fixed_effects,
                              controls = character(), sample = NULL,
                              weights = NULL) {
  if (!requireNamespace("fixest", quietly = TRUE)) {
    stop("`estimate_exposure()` requires the optional package `fixest`.",
         call. = FALSE)
  }
  if (missing(model)) {
    stop("Specify `model` explicitly; no automatic model selection.",
         call. = FALSE)
  }
  if (missing(fixed_effects)) {
    stop("Specify `fixed_effects` explicitly.", call. = FALSE)
  }
  validate_exposure_design(design)
  if (is.null(design$exposure) ||
      !inherits(design$exposure$states, "exposure_states")) {
    stop("Estimation requires exposure built by `add_exposure()`.", call. = FALSE)
  }
  spec <- .spdid_support_spec(design, list(
    model = model, fixed_effects = fixed_effects, outcome = outcome,
    controls = controls, sample = sample, weights = weights
  ))
  if (!length(spec$fixed_effects)) {
    stop("At least one fixed effect must be explicitly supplied.", call. = FALSE)
  }
  nm <- unique(c(spec$outcome, spec$controls, spec$fixed_effects))
  if (any(grepl("`", nm, fixed = TRUE))) {
    stop("Column names containing backticks are not supported by `estimate_exposure()`.",
         call. = FALSE)
  }
  d <- design$data
  f <- design$fields
  st <- design$exposure$states$data
  if (nrow(d) != nrow(st) ||
      !identical(as.character(d[[f$unit]]), as.character(st$unit_id)) ||
      !identical(as.character(d[[f$time]]), as.character(st$period)) ||
      !identical(as.integer(d[[f$treatment]]), as.integer(st$D))) {
    stop("Design and exposure states are not row-aligned.", call. = FALSE)
  }
  n <- nrow(d)
  inc <- if (is.null(spec$sample)) rep(TRUE, n) else if (
    is.character(spec$sample) && length(spec$sample) == 1L) {
    if (!spec$sample %in% names(d)) {
      stop("Unknown sample inclusion column.", call. = FALSE)
    }
    d[[spec$sample]]
  } else spec$sample
  if (!is.logical(inc) || length(inc) != n || anyNA(inc)) {
    stop("Sample must be a complete logical vector of panel length.",
         call. = FALSE)
  }
  if (!any(inc)) stop("Selected estimation sample is empty.", call. = FALSE)
  sel <- which(inc)
  y <- d[[spec$outcome]][sel]
  if (!is.numeric(y) || anyNA(y) || any(!is.finite(y))) {
    stop("Outcome must be numeric and finite on the selected sample; no silent omissions.",
         call. = FALSE)
  }
  for (col in spec$fixed_effects) {
    if (anyNA(d[[col]][sel])) {
      stop("Missing fixed-effect group in selected sample: ", col,
           call. = FALSE)
    }
  }
  for (col in spec$controls) {
    val <- d[[col]][sel]
    if (!is.numeric(val) || anyNA(val) || any(!is.finite(val))) {
      stop("Control must be complete and numeric: ", col, call. = FALSE)
    }
  }
  wt <- if (is.null(spec$weights)) NULL else if (
    is.character(spec$weights) && length(spec$weights) == 1L) {
    if (!spec$weights %in% names(d)) {
      stop("Unknown weight column.", call. = FALSE)
    }
    d[[spec$weights]]
  } else spec$weights
  if (!is.null(wt) && (!is.numeric(wt) || length(wt) != n ||
                         anyNA(wt[sel]) || any(!is.finite(wt[sel])) ||
                         any(wt[sel] <= 0))) {
    stop("Weights must be known, finite, strictly positive and match panel length.",
         call. = FALSE)
  }

  reserved <- c(".spdid_i4_D", ".spdid_i4_S", ".spdid_i4_DS",
                ".spdid_i4_US", ".spdid_i4_weight")
  if (any(reserved %in% names(d))) {
    stop("Reserved estimator-internal column names already exist in data: ",
         paste(intersect(reserved, names(d)), collapse = ", "), call. = FALSE)
  }
  dat <- as.data.frame(d[sel, , drop = FALSE])
  dat$.spdid_i4_D <- as.numeric(st$D[sel])
  dat$.spdid_i4_S <- as.numeric(st$S[sel])
  dat$.spdid_i4_DS <- dat$.spdid_i4_D * dat$.spdid_i4_S
  dat$.spdid_i4_US <- (1 - dat$.spdid_i4_D) * dat$.spdid_i4_S
  if (anyNA(dat$.spdid_i4_S) || any(!is.finite(dat$.spdid_i4_S))) {
    stop("Missing/non-finite exposure in selected sample.", call. = FALSE)
  }
  if (!is.null(wt)) dat$.spdid_i4_weight <- as.numeric(wt[sel])

  terms <- switch(spec$model,
    no_exposure = c(D = ".spdid_i4_D"),
    restricted = c(D = ".spdid_i4_D", S = ".spdid_i4_S"),
    unrestricted = c(D = ".spdid_i4_D", DS = ".spdid_i4_DS",
                     US = ".spdid_i4_US")
  )
  quote_name <- function(z) paste0("`", z, "`")
  rhs <- paste(c(unname(terms), vapply(spec$controls, quote_name,
                                     character(1))), collapse = " + ")
  fe <- paste(vapply(spec$fixed_effects, quote_name, character(1)),
              collapse = " + ")
  fml <- stats::as.formula(paste(quote_name(spec$outcome), "~", rhs, "|", fe))
  args <- list(fml = fml, data = dat, notes = FALSE, warn = FALSE)
  if (!is.null(wt)) {
    args$weights <- stats::as.formula("~ .spdid_i4_weight")
  }
  mod <- tryCatch(do.call(fixest::feols, args),
                  error = function(e) stop("`fixest::feols` failed: ",
                                           conditionMessage(e), call. = FALSE))
  n_fit <- stats::nobs(mod)
  if (n_fit != length(sel)) {
    stop("fixest dropped ", length(sel) - n_fit,
         " observations (e.g. singleton fixed effects); `estimate_exposure()` forbids silent sample changes.",
         call. = FALSE)
  }
  b <- stats::coef(mod)
  allowed <- c(unname(terms), spec$controls)
  missing_terms <- setdiff(allowed, names(b))
  if (length(missing_terms) || length(b) != length(allowed) ||
      length(mod$collin.var)) {
    stop("Estimator terms were omitted/collinear; the selected model is not fully identified: ",
         paste(missing_terms, collapse = ", "), call. = FALSE)
  }
  labels <- names(terms)
  names(labels) <- unname(terms)
  labels[spec$controls] <- spec$controls
  tab <- data.frame(term = unname(labels[names(b)]),
                    estimate = as.numeric(b),
                    stringsAsFactors = FALSE)
  if (anyNA(tab$term) || anyNA(tab$estimate)) {
    stop("Unexpected coefficient naming from fixest.", call. = FALSE)
  }
  keys <- data.frame(unit_id = as.character(d[[f$unit]][sel]),
                     period = d[[f$time]][sel], stringsAsFactors = FALSE)
  ss <- list(model = spec$model, outcome = spec$outcome,
             fixed_effects = spec$fixed_effects, controls = spec$controls,
             sample = if (is.null(spec$sample)) "all rows" else
               if (is.character(spec$sample)) spec$sample else "logical vector",
             weights = if (is.null(spec$weights)) "unit" else
               if (is.character(spec$weights)) spec$weights else "numeric vector",
             formula = paste(deparse(fml), collapse = ""))
  estimation <- list(model_object = mod, coefficients = tab, nobs = n_fit,
                     sample_rows = sel, sample_keys = keys,
                     regressor_names = names(terms))
  diagnostics <- list(sample_size = n_fit,
                      n_physical_units = length(unique(keys$unit_id)),
                      n_periods = length(unique(keys$period)),
                      collinear_terms = character(),
                      note = "Sample and full-rank regressors checked; use exposure_inference() for inference.")
  .new_exposure_fit(
    design = design, specification = ss, estimation = estimation,
    effects = list(), inference = list(), diagnostics = diagnostics,
    provenance = list(gate = "I4", method = "Original static JRS via fixest::feols",
                      map_name = design$exposure$name,
                      W_normalization = design$exposure$map$normalization,
                      version = "0.1.0.9010")
  )
}
