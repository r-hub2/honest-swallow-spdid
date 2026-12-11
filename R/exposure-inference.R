# Gate I5: static JRS inference. Nothing here changes the point estimator.
# Default cluster = original observed physical unit. No W-derived clustering.

.spdid_i5_valid_fit <- function(fit, require_inference = FALSE) {
  if (!inherits(fit, "exposure_fit") ||
      !inherits(fit$estimation$model_object, "fixest")) {
    stop("Supply a fitted `exposure_fit` from `estimate_exposure()`.",
         call. = FALSE)
  }
  if (!is.data.frame(fit$estimation$coefficients) ||
      !all(c("term", "estimate") %in% names(fit$estimation$coefficients)) ||
      !is.numeric(fit$estimation$coefficients$estimate) ||
      anyNA(fit$estimation$coefficients$estimate)) {
    stop("Malformed coefficient table in `exposure_fit$estimation`.", call. = FALSE)
  }
  if (require_inference &&
      (is.null(fit$inference$vcov) ||
       is.null(fit$inference$coefficients) ||
       is.null(fit$inference$df_t))) {
    stop("Call `exposure_inference()` before tests or effects.", call. = FALSE)
  }
  invisible(TRUE)
}

.spdid_i5_critical <- function(level, ci_method, df) {
  if (!is.numeric(level) || length(level) != 1L ||
      !is.finite(level) || level <= 0 || level >= 1) {
    stop("`level` must be a single probability strictly between 0 and 1.",
         call. = FALSE)
  }
  if (!is.numeric(df) || length(df) != 1L ||
      !is.finite(df) || df <= 0) {
    stop("Inference degrees of freedom must be positive and finite.",
         call. = FALSE)
  }
  if (identical(ci_method, "jrs_1.96")) {
    if (!isTRUE(all.equal(level, 0.95, tolerance = 1e-12))) {
      stop("`jrs_1.96` is defined only for the 95% benchmark interval.",
           call. = FALSE)
    }
    return(1.96)
  }
  if (identical(ci_method, "normal")) {
    return(stats::qnorm((1 + level) / 2))
  }
  stats::qt((1 + level) / 2, df = df)
}

.spdid_i5_cluster <- function(fit, cluster) {
  d <- fit$design$data
  rows <- fit$estimation$sample_rows
  if (!is.numeric(rows) || !length(rows) || anyNA(rows) ||
      any(rows < 1) || any(rows > nrow(d))) {
    stop("Estimator sample rows are missing or invalid.", call. = FALSE)
  }
  if (is.null(cluster)) cluster <- fit$design$fields$unit
  if (!is.character(cluster) || length(cluster) < 1L ||
      length(cluster) > 2L || anyNA(cluster) || any(!nzchar(cluster)) ||
      any(grepl("`", cluster, fixed = TRUE)) ||
      anyDuplicated(cluster) || any(!cluster %in% names(d))) {
    stop("`cluster` must contain one or two distinct observed column names.",
         call. = FALSE)
  }
  counts <- stats::setNames(vapply(cluster, function(nm) {
    z <- d[[nm]][rows]
    if (anyNA(z) || any(!nzchar(as.character(z)))) {
      stop("Missing cluster values for `", nm, "` in estimation sample.",
           call. = FALSE)
    }
    length(unique(z))
  }, integer(1)), cluster)
  if (any(counts < 2L)) {
    stop("Cluster inference requires at least two distinct values per dimension.",
         call. = FALSE)
  }
  list(names = cluster, counts = counts)
}

.spdid_i5_mapping <- function(fit) {
  original <- switch(fit$specification$model,
    no_exposure = c(D = ".spdid_i4_D"),
    restricted = c(D = ".spdid_i4_D", S = ".spdid_i4_S"),
    unrestricted = c(D = ".spdid_i4_D", DS = ".spdid_i4_DS",
                     US = ".spdid_i4_US"),
    stop("Unknown static exposure model specification.", call. = FALSE))
  controls <- fit$specification$controls
  if (!identical(names(original), fit$estimation$regressor_names)) {
    stop("Stored estimator regressor labels disagree with the model specification.",
         call. = FALSE)
  }
  mapping <- c(original, stats::setNames(controls, controls))
  b_raw <- stats::coef(fit$estimation$model_object)
  b_table <- fit$estimation$coefficients
  if (anyDuplicated(names(mapping)) || anyDuplicated(unname(mapping)) ||
      !identical(sort(unname(mapping)), sort(names(b_raw))) ||
      !identical(sort(names(mapping)), sort(as.character(b_table$term)))) {
    stop("Estimator regressor names are not one-to-one with `fixest` coefficients.",
         call. = FALSE)
  }
  if (any(abs(unname(b_raw[unname(mapping)]) -
              b_table$estimate[match(names(mapping), b_table$term)]) > 1e-10)) {
    stop("Stored estimator coefficients and `fixest` coefficients disagree.", call. = FALSE)
  }
  mapping
}

#' Compute cluster-robust inference for a static JRS exposure fit
#'
#' @description Uses the original fixest point model and its complete joint
#'   covariance; does not re-estimate, drop observations, or infer a cluster
#'   structure from W. The default is one-way clustering at the original
#'   physical receiver unit. Choose two-way clustering explicitly via two
#'   existing data column names. The SSC convention is pinned to fixest
#'   defaults unless a researcher-provided fixest `ssc` object is supplied.
#' @param fit Fitted `exposure_fit` returned by `estimate_exposure()`.
#' @param cluster One or two existing data column names; NULL clusters on
#'   the physical observed unit in `exposure_design`.
#' @param ssc Optional `fixest::ssc()` object; NULL uses documented default
#'   `K.adj=TRUE, K.fixef="nonnested", G.adj=TRUE, G.df="min",
#'   t.df="min", K.exact=FALSE`.
#' @param level Confidence level strictly in (0,1), default 95%.
#' @param ci_method `"t"` (default), `"normal"`, or `"jrs_1.96"`. The
#'   last option uses exactly 1.96, only at 95%, matching selected JRS plots.
#'   Coefficient p-values ALWAYS come from fixest's cluster-t convention;
#'   `ci_method` affects interval endpoints only.
#' @return A NEW `exposure_fit` with `inference$vcov` (standardized labels),
#'   `inference$coefficients`, `inference$df_t`, `inference$clusters`,
#'   `inference$ssc` and interval metadata. Input fit remains unchanged.
#' @export
exposure_inference <- function(fit, cluster = NULL, ssc = NULL,
                               level = 0.95,
                               ci_method = c("t", "normal", "jrs_1.96")) {
  .spdid_i5_valid_fit(fit)
  if (!requireNamespace("fixest", quietly = TRUE)) {
    stop("`exposure_inference()` requires the optional package `fixest`.", call. = FALSE)
  }
  ci_method <- match.arg(ci_method)
  cl <- .spdid_i5_cluster(fit, cluster)
  # Fixed and explicitly recorded default, independent of global settings.
  ssc_source <- if (is.null(ssc)) "spdid_default_fixest_ssc" else "researcher_supplied"
  if (is.null(ssc)) {
    ssc <- fixest::ssc(K.adj = TRUE, K.fixef = "nonnested", G.adj = TRUE,
                       G.df = "min", t.df = "min", K.exact = FALSE)
  }
  mod <- fit$estimation$model_object
  cl_data <- lapply(cl$names, function(nm)
    fit$design$data[[nm]][fit$estimation$sample_rows])
  names(cl_data) <- cl$names
  # For JRS (FE=station/month), use the exact canonical cluster-formula path.
  # For arbitrary non-FE clustering fields, pass explicit sample-aligned values.
  if (all(cl$names %in% fit$specification$fixed_effects)) {
    fml <- stats::as.formula(paste(
      "~", paste(paste0("`", cl$names, "`"), collapse = " + ")))
    vcov_args <- list(vcov = fml)
  } else {
    vcov_args <- list(vcov = if (length(cl$names) == 1L) "cluster" else "twoway",
                      cluster = cl_data)
  }
  summ <- tryCatch(
    do.call(summary, c(list(object = mod, ssc = ssc, vcov_fix = FALSE),
                       vcov_args)),
    error = function(e) stop("fixest cluster covariance failed: ",
                             conditionMessage(e), call. = FALSE)
  )
  df <- as.numeric(fixest::degrees_freedom(summ, type = "t"))
  crit <- .spdid_i5_critical(level, ci_method, df)
  mapping <- .spdid_i5_mapping(fit)
  raw <- unname(mapping)
  b <- stats::coef(mod)[raw]
  V0 <- as.matrix(summ$cov.scaled)
  ct0 <- as.matrix(summ$coeftable)
  if (!is.matrix(V0) || nrow(V0) != length(raw) ||
      !all(raw %in% rownames(V0)) ||
      !all(raw %in% colnames(V0)) ||
      !all(raw %in% rownames(ct0))) {
    stop("Unexpected fixest covariance/coef table coefficient names.",
         call. = FALSE)
  }
  V <- V0[raw, raw, drop = FALSE]
  if (anyNA(V) || any(!is.finite(V)) ||
      max(abs(V - t(V))) > 1e-7) {
    stop("Invalid, non-finite or asymmetric covariance matrix.", call. = FALSE)
  }
  V <- (V + t(V)) / 2
  if (any(diag(V) <= 0)) {
    stop("Non-positive covariance diagonal: inference is undefined.",
         call. = FALSE)
  }
  dimnames(V) <- list(names(mapping), names(mapping))
  tab <- data.frame(
    term = names(mapping), estimate = as.numeric(b),
    std_error = as.numeric(sqrt(diag(V))),
    statistic = as.numeric(ct0[raw, 3L]),
    p_value = as.numeric(ct0[raw, 4L]),
    stringsAsFactors = FALSE
  )
  if (anyNA(tab) || any(!is.finite(as.matrix(tab[, -1L]))) ||
      max(abs(tab$std_error - as.numeric(ct0[raw, 2L]))) > 1e-7 ||
      max(abs(tab$estimate / tab$std_error - tab$statistic)) > 1e-5) {
    stop("Covariance and fixest coefficient table are inconsistent.",
         call. = FALSE)
  }
  tab$conf_low <- tab$estimate - crit * tab$std_error
  tab$conf_high <- tab$estimate + crit * tab$std_error
  out <- fit
  out$inference <- list(vcov = V, coefficients = tab, df_t = df,
                        clusters = cl$names, cluster_counts = cl$counts,
                        ssc = ssc, ssc_source = ssc_source,
                        fixest_version = as.character(utils::packageVersion("fixest")),
                        level = level, ci_method = ci_method, critical = crit,
                        tests = list(),
                        note = "Static cluster covariance; no coefficient refit")
  out$effects <- list() # Previous effects cannot retain stale inference.
  out$provenance$inference <- list(gate = "I5",
                                   cluster = cl$names,
                                   ssc_source = ssc_source)
  out
}

#' Test equality of treated and untreated exposure slopes
#'
#' @description Wald test of H0: beta_t = beta_u in the unrestricted
#'   model. The contrast variance uses the entire joint covariance,
#'   including `-2 * Cov(DS,US)`. This is NOT an equivalence test.
#' @param fit An unrestricted `exposure_fit` after `exposure_inference()`.
#' @return A NEW `exposure_fit` with `inference$tests$equal_exposure_slopes`
#'   containing contrast, SE, t, Wald chi-square (=F with one numerator
#'   degree of freedom), df_t and a two-sided Student-t p-value.
#' @export
exposure_tests <- function(fit) {
  .spdid_i5_valid_fit(fit, require_inference = TRUE)
  if (!identical(fit$specification$model, "unrestricted")) {
    stop("Equality of beta_t and beta_u requires `unrestricted` model.",
         call. = FALSE)
  }
  btab <- fit$inference$coefficients
  b <- stats::setNames(btab$estimate, btab$term)
  V <- fit$inference$vcov
  if (!all(c("DS", "US") %in% names(b)) ||
      !all(c("DS", "US") %in% rownames(V))) {
    stop("Missing DS/US jointly identified coefficients.", call. = FALSE)
  }
  diff <- unname(b["DS"] - b["US"])
  v <- unname(V["DS", "DS"] + V["US", "US"] - 2 * V["DS", "US"])
  if (!is.finite(v) || v <= 0) {
    stop("Equality contrast has non-positive variance.", call. = FALSE)
  }
  se <- sqrt(v)
  tt <- diff / se
  df <- fit$inference$df_t
  p <- 2 * stats::pt(abs(tt), df = df, lower.tail = FALSE)
  tab <- data.frame(hypothesis = "beta_t = beta_u",
                    contrast = diff, std_error = se, statistic_t = tt,
                    wald_chisq = tt^2, wald_f = tt^2,
                    numerator_df = 1L, denominator_df = df,
                    p_value = p, stringsAsFactors = FALSE)
  out <- fit
  out$inference$tests$equal_exposure_slopes <- tab
  out
}

# Gate G3: sample-aligned descriptive overlap for a same-S D contrast.
# The common observed [min, max] interval is NECESSARY, not SUFFICIENT, for
# nonparametric support, and does not certify conditional causal identification.
.spdid_g3_delta_support <- function(fit, exposure_values, radius) {
  states <- fit$design$exposure$states$data
  dat <- fit$design$data
  fields <- fit$design$fields
  rows <- fit$estimation$sample_rows
  keys <- fit$estimation$sample_keys
  if (!is.data.frame(states) || nrow(states) != nrow(dat) ||
      !all(c("D", "S", "unit_id", "period") %in% names(states)) ||
      !is.numeric(rows) || !length(rows) || anyNA(rows) ||
      any(rows < 1) || any(rows > nrow(dat)) ||
      any(rows != as.integer(rows)) ||
      !is.data.frame(keys) || nrow(keys) != length(rows) ||
      !all(c("unit_id", "period") %in% names(keys)) ||
      !identical(as.character(dat[[fields$unit]][rows]),
                 as.character(keys$unit_id)) ||
      !identical(as.character(dat[[fields$time]][rows]),
                 as.character(keys$period)) ||
      !identical(as.character(states$unit_id[rows]),
                 as.character(keys$unit_id)) ||
      !identical(as.character(states$period[rows]),
                 as.character(keys$period)) ||
      !identical(as.integer(states$D[rows]),
                 as.integer(dat[[fields$treatment]][rows]))) {
    stop("Contrast support must match the estimation sample and exposure states.",
         call. = FALSE)
  }
  d <- states$D[rows]
  x <- states$S[rows]
  u <- as.character(keys$unit_id)
  if (!is.numeric(x) || anyNA(x) || any(!is.finite(x)) ||
      anyNA(d) || any(!d %in% c(0L, 1L))) {
    stop("Conditional treatment contrast requires complete finite exposure and binary treatment in the estimation sample.",
         call. = FALSE)
  }
  z0 <- x[d == 0L]
  z1 <- x[d == 1L]
  u0 <- u[d == 0L]
  u1 <- u[d == 1L]
  group_min <- function(z) if (length(z)) min(z) else NA_real_
  group_max <- function(z) if (length(z)) max(z) else NA_real_
  a0 <- group_min(z0); b0 <- group_max(z0)
  a1 <- group_min(z1); b1 <- group_max(z1)
  lower <- if (length(z0) && length(z1)) max(a0, a1) else NA_real_
  upper <- if (length(z0) && length(z1)) min(b0, b1) else NA_real_
  res <- lapply(seq_along(exposure_values), function(j) {
    sv <- exposure_values[j]
    # Numeric tolerance affects only comparisons with extrema, NOT locality.
    eps <- sqrt(.Machine$double.eps) * max(1, abs(sv), abs(lower), abs(upper),
                                            na.rm = TRUE)
    common <- is.finite(lower) && is.finite(upper) && lower <= upper + eps
    inside <- common && (sv >= lower - eps) && (sv <= upper + eps)
    close0 <- abs(z0 - sv) <= radius
    close1 <- abs(z1 - sv) <= radius
    n0 <- sum(close0); n1 <- sum(close1)
    flag <- if (!length(z0) || !length(z1)) "missing_treatment_group" else
      if (!common) "no_common_range" else
        if (!inside) "outside_common_range" else
          if (n0 == 0L || n1 == 0L) "within_range_no_local_match" else
            "within_range_local_match"
    data.frame(s_index = j, s = sv, status = flag,
               within_common_range = inside,
               local_both_groups = n0 > 0L && n1 > 0L,
               support_radius = radius,
               common_lower = lower, common_upper = upper,
               control_min = a0, control_max = b0,
               treated_min = a1, treated_max = b1,
               control_n_obs = length(z0), treated_n_obs = length(z1),
               control_n_units = length(unique(u0)),
               treated_n_units = length(unique(u1)),
               control_n_near = n0, treated_n_near = n1,
               control_units_near = length(unique(u0[close0])),
               treated_units_near = length(unique(u1[close1])),
               nearest_control = if (length(z0)) min(abs(z0 - sv)) else NA_real_,
               nearest_treated = if (length(z1)) min(abs(z1 - sv)) else NA_real_,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, res)
}

#' Compute researcher-specified static implicit exposure effects
#'
#' @description The unrestricted model yields tau_11(s)=beta_d+s*beta_t
#'   and tau_01(s)=s*beta_u; restricted yields
#'   tau_11_R(s)=beta_d,R+s*beta_r,R. The optional unrestricted-model
#'   treatment contrast at the SAME exposure s is
#'   delta_D(s)=beta_d+s*(beta_t-beta_u). Its variance uses the COMPLETE
#'   joint covariance, including cross-covariances between D, DS and US.
#'   These are conditional contrasts, NOT aggregate policy effects.
#' @param fit `exposure_fit` with inference from `exposure_inference()`.
#' @param s Numeric exposure levels explicitly chosen by the researcher.
#' @param population Non-empty description of population supporting these
#'   exposure values (e.g. "ULEZ treated stations with S positive").
#' @param scale `"log_points"` or `"percent_exact"`. Percent exact uses
#'   100*(exp(effect)-1) and delta-method SE; confidence intervals transform
#'   the *endpoints*, not their SEs. For percent exact, `outcome_is_log=TRUE`
#'   must be explicitly asserted, to prevent accidental conversion of an
#'   outcome measured in levels.
#' @param outcome_is_log Researcher confirmation of log outcome when converting.
#' @param include_delta_D Logical scalar, default FALSE for full backward
#'   compatibility. If TRUE, add `delta_D` for each s in the unrestricted
#'   model, preserving the original effects and original result columns.
#' @param support_radius Nonnegative finite numeric scalar in exposure units;
#'   default 0 counts only exactly observed exposure levels within each D group.
#'   A positive, researcher-chosen radius defines local descriptive counts;
#'   it does not select observations or change the fitted model.
#' @return A NEW `exposure_fit` with `effects$results`: effect, s, estimate,
#'   SE, t, p, CI, `population`, and `scale`. With `include_delta_D=TRUE`,
#'   also has `effects$delta_D_support` describing support in the actual
#'   estimation sample. Range overlap is necessary but not sufficient for
#'   comparability; no identification claim is implied.
#' @export
exposure_effects <- function(fit, s, population,
                             scale = c("log_points", "percent_exact"),
                             outcome_is_log = FALSE,
                             include_delta_D = FALSE,
                             support_radius = 0) {
  .spdid_i5_valid_fit(fit, require_inference = TRUE)
  scale <- match.arg(scale)
  if (missing(s) || !is.numeric(s) || !length(s) || anyNA(s) ||
      any(!is.finite(s)) || any(s < 0)) {
    stop("Supply finite, nonnegative, explicitly chosen exposure `s`.",
         call. = FALSE)
  }
  if (missing(population) || !is.character(population) ||
      length(population) != 1L || is.na(population) ||
      !nzchar(trimws(population))) {
    stop("Declare the reference `population` for exposure values.",
         call. = FALSE)
  }
  if (!is.logical(outcome_is_log) || length(outcome_is_log) != 1L ||
      is.na(outcome_is_log)) {
    stop("`outcome_is_log` must be TRUE or FALSE.", call. = FALSE)
  }
  if (identical(scale, "percent_exact") && !outcome_is_log) {
    stop("Percent conversion requires explicit `outcome_is_log=TRUE`.",
         call. = FALSE)
  }
  if (!is.logical(include_delta_D) || length(include_delta_D) != 1L ||
      is.na(include_delta_D)) {
    stop("`include_delta_D` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.numeric(support_radius) || length(support_radius) != 1L ||
      !is.finite(support_radius) || support_radius < 0) {
    stop("`support_radius` must be one finite nonnegative number.",
         call. = FALSE)
  }
  mod <- fit$specification$model
  if (identical(mod, "no_exposure")) {
    stop("No implicit exposure slopes are identified in `no_exposure`.",
         call. = FALSE)
  }
  if (include_delta_D && !identical(mod, "unrestricted")) {
    stop("`include_delta_D=TRUE` requires the `unrestricted` model.",
         call. = FALSE)
  }
  support_table <- if (include_delta_D) {
    .spdid_g3_delta_support(fit, s, support_radius)
  } else NULL
  V <- fit$inference$vcov
  btab <- fit$inference$coefficients
  b <- stats::setNames(btab$estimate, btab$term)
  df <- fit$inference$df_t
  crit <- fit$inference$critical
  n_types <- if (mod == "unrestricted") 2L + as.integer(include_delta_D) else 1L
  outrows <- vector("list", length(s) * n_types)
  idx <- 0L
  for (sv in s) {
    types <- if (mod == "unrestricted") {
      if (include_delta_D) c("tau_11", "tau_01", "delta_D")
      else c("tau_11", "tau_01")
    } else "tau_11_R"
    for (type in types) {
      L <- stats::setNames(rep(0, length(b)), names(b))
      if (type == "tau_11") { L["D"] <- 1; L["DS"] <- sv }
      if (type == "tau_01") { L["US"] <- sv }
      if (type == "delta_D") {
        if (!all(c("D", "DS", "US") %in% names(L)) ||
            anyDuplicated(names(L)) ||
            !all(names(L) %in% rownames(V)) ||
            !all(names(L) %in% colnames(V))) {
          stop("The same-exposure contrast requires named D, DS and US coefficients and their complete named covariance.",
               call. = FALSE)
        }
        L["D"] <- 1; L["DS"] <- sv; L["US"] <- -sv
      }
      if (type == "tau_11_R") { L["D"] <- 1; L["S"] <- sv }
      est <- sum(L * b)
      variance <- as.numeric(crossprod(L, V[names(L), names(L), drop = FALSE] %*% L))
      if (!is.finite(variance) || variance < -1e-12) {
        stop("Non-positive-definite contrast variance; inference not trustworthy.",
             call. = FALSE)
      }
      variance <- max(0, variance)
      se <- sqrt(variance)
      degenerate <- se == 0
      if (degenerate && abs(est) > 1e-10) {
        stop("Nonzero contrast with zero estimated variance.", call. = FALSE)
      }
      tt <- if (degenerate) NA_real_ else est / se
      p <- if (degenerate) NA_real_ else
        2 * stats::pt(abs(tt), df = df, lower.tail = FALSE)
      low <- est - crit * se
      high <- est + crit * se
      if (scale == "percent_exact") {
        point <- 100 * expm1(est)
        se_out <- 100 * exp(est) * se
        low <- 100 * expm1(low)
        high <- 100 * expm1(high)
      } else { point <- est; se_out <- se }
      idx <- idx + 1L
      outrows[[idx]] <- data.frame(
        effect = type, s = sv, population = population, scale = scale,
        estimate = point, std_error = se_out,
        statistic_t = tt, p_value = p,
        conf_low = low, conf_high = high,
        log_point_estimate = est, log_point_se = se,
        degenerate = degenerate, stringsAsFactors = FALSE
      )
    }
  }
  out <- fit
  out$effects <- list(results = do.call(rbind, outrows),
                      population = population, exposure_levels = as.numeric(s),
                      scale = scale, outcome_is_log = outcome_is_log,
                      level = fit$inference$level,
                      ci_method = fit$inference$ci_method,
                      note = "Static conditional effects; not aggregate policy effects")
  if (include_delta_D) {
    out$effects$delta_D_support <- support_table
    out$effects$include_delta_D <- TRUE
    out$effects$support_radius <- support_radius
    out$effects$note <- paste(
      out$effects$note,
      "Same-exposure D contrast; observed common range is necessary,",
      "not sufficient for causal comparability. Local counts use",
      "researcher-specified radius and are descriptive only.")
    bad <- support_table$status %in% c("missing_treatment_group",
                                       "no_common_range",
                                       "outside_common_range")
    if (any(bad)) {
      warning("delta_D(s): exposure outside the observed common D=0/D=1",
              " support range (or no common range) for s indices: ",
              paste(which(bad), collapse = ", "),
              ". Estimates retained; no automatic sample selection.",
              call. = FALSE)
    }
  }
  out
}
