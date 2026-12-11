# spdid 0.1.1 / G2.04 candidate QA: dense vs scalable in same candidate.
# Load the candidate package with pkgload::load_all() before this script.
# Tests original rank_other, nominal columns, residuals, energies, q_i, N_eff,
# schema and sample across adversarial FE configurations.
# The assistant has NOT executed the integrated candidate tests: source-only.

.spdid_g2_qa_panel <- function() {
  ids <- sprintf("U%02d", seq_len(18L))
  p <- expand.grid(id = ids, t = seq_len(11L), KEEP.OUT.ATTRS = FALSE,
                   stringsAsFactors = FALSE)
  i <- match(p$id, ids); t <- p$t
  p$D <- as.integer(i <= 11L & t >= (2L + (i %% 6L)))
  p$zone <- sprintf("Z%02d", ((i - 1L) %% 4L) + 1L)
  p$x1 <- sin(i * .67 + t * .39) + i / 37
  p$x2 <- cos(i * .18 + t * .77) + t / 33
  p$x1_dup <- p$x1
  p$w <- .7 + ((i + 2L * t) %% 7L) / 3
  p$constant <- "one"
  p$y <- 2 + .2 * t + .5 * p$D + .3 * p$x1
  p
}

.spdid_g2_qa_design <- function(p, all_p, W) {
  ids <- sort(unique(all_p$id))
  d <- spdid::exposure_design(p, "id", "t", "D")
  m <- spdid::exposure_map(W, ids, ids,
    mechanism = "G2 synthetic directed ring",
    justification = "Algebraic FWL diagnostic; no empirical identification claim")
  src <- data.frame(source_id = all_p$id, period = all_p$t, D = all_p$D,
                    stringsAsFactors = FALSE)
  spdid::add_exposure(d, m, source_treatment = src)
}

.spdid_g2_qa_num <- function(a, b, atol, rtol = atol) {
  if (length(a) != length(b)) return(FALSE)
  if (!identical(is.na(a), is.na(b))) return(FALSE)
  if (!length(a) || all(is.na(a))) return(TRUE)
  good <- !is.na(a)
  all(abs(a[good] - b[good]) <= atol + rtol * pmax(1, abs(a[good]), abs(b[good])))
}

.spdid_g2_qa_one <- function(d, spec, atol, tol, tol_fe, rank_tol) {
  ref <- spdid::diagnose_support(d, level = "effective", specification = spec,
                                  tol = tol, backend = "dense")
  cand <- spdid::diagnose_support(d, specification = spec, level = "effective",
                                   backend = "scalable", tol = tol,
                                   tol_fe = tol_fe, rank_tol = rank_tol)
  if (!inherits(cand, "exposure_support")) stop("S3 class changed.")
  if (!identical(names(ref), names(cand))) stop("Top-level schema changed.")
  if (!identical(ref$raw, cand$raw) ||
      !identical(ref$distribution, cand$distribution))
    stop("raw/distribution changed.")
  if (!identical(ref$residualized$specification,
                 cand$residualized$specification))
    stop("specification schema changed.")
  if (!identical(names(ref$residualized), names(cand$residualized)) ||
      !identical(names(ref$effective), names(cand$effective)))
    stop("residualized/effective schema changed.")
  sr <- ref$residualized$summary; sc <- cand$residualized$summary
  if (!identical(sr$term, sc$term) ||
      !identical(sr$rank_other, sc$rank_other) ||
      !identical(sr$n_columns_other, sc$n_columns_other) ||
      !identical(sr$other_collinear, sc$other_collinear) ||
      !identical(sr$identified, sc$identified))
    stop("Summary rank, columns, identified, or collinearity changed.")
  if (!.spdid_g2_qa_num(sr$weighted_residual_ss,
                        sc$weighted_residual_ss, atol))
    stop("Weighted residual summary energy mismatch.")
  er <- ref$effective$summary; ec <- cand$effective$summary
  if (!identical(er$term, ec$term) ||
      !identical(er$identified, ec$identified) ||
      !identical(er$n_physical_units, ec$n_physical_units))
    stop("Effective summary metadata mismatch.")
  for (nm in c("N_eff", "max_q", "top5_share", "top10_share", "sum_q")) {
    if (!.spdid_g2_qa_num(er[[nm]], ec[[nm]], 5 * atol))
      stop("Effective summary mismatch in ", nm, ".")
  }
  diffs <- matrix(NA_real_, nrow = nrow(sr), ncol = 3L,
                  dimnames = list(sr$term, c("max_r_diff", "max_rw_diff", "max_q_diff")))
  for (j in seq_along(ref$residualized$components)) {
    a <- ref$residualized$components[[j]]
    b <- cand$residualized$components[[j]]
    if (!identical(names(a), names(b)) ||
        !identical(a$selected_indices, b$selected_indices) ||
        !identical(a$rank_other, b$rank_other) ||
        !identical(a$n_columns_other, b$n_columns_other) ||
        !identical(a$identified, b$identified))
      stop("Component list structure or contract mismatch in ", a$term, ".")
    if (!.spdid_g2_qa_num(a$residuals, b$residuals, atol) ||
        !.spdid_g2_qa_num(a$weighted_residuals, b$weighted_residuals, atol) ||
        !.spdid_g2_qa_num(a$weighted_residual_ss, b$weighted_residual_ss, atol) ||
        !.spdid_g2_qa_num(a$weighted_original_ss, b$weighted_original_ss, atol))
      stop("FWL residual/energy mismatch in ", a$term, ".")
    qa <- ref$effective$by_component[[j]]
    qb <- cand$effective$by_component[[j]]
    if (!identical(qa$unit_id, qb$unit_id) ||
        !.spdid_g2_qa_num(qa$weighted_residual_ss,
                          qb$weighted_residual_ss, atol) ||
        !.spdid_g2_qa_num(qa$q, qb$q, 5 * atol))
      stop("Physical-unit q table mismatch in ", a$term, ".")
    diffs[j, ] <- c(max(abs(a$residuals - b$residuals)),
                    max(abs(a$weighted_residuals - b$weighted_residuals)),
                    if (all(is.na(qa$q))) NA_real_ else
                      max(abs(qa$q - qb$q)))
  }
  di <- attr(cand, "g2_backend_diagnostics")
  if (is.null(di) || !di$fe_rank_method %in%
      c("intercept", "one_fe_levels", "two_fe_graph", "sparse_qr"))
    stop("Backend FE rank diagnostics missing.")
  list(rank_method = di$fe_rank_method, fe_rank = di$fe_rank,
       max_r_diff = max(diffs[, 1L]),
       max_rw_diff = max(diffs[, 2L]),
       max_q_diff = if (all(is.na(diffs[, 3L]))) NA_real_ else
         max(diffs[, 3L], na.rm = TRUE),
       max_fe_weighted_mean = di$max_fe_weighted_mean,
       ranks = paste(sr$rank_other, collapse = "/"),
       nominal = paste(sr$n_columns_other, collapse = "/"))
}

#' Gate2.02 independent rank/parity test (0.1.0 vs isolated candidate).
#' @param output_dir NEW output directory; previous evidence is never overwritten.
#' @param atol Numerical tolerance for residuals/energy/q/N_eff.
#' @return list(results,summary,all_passed,output_dir).
spdid_g2_04_qa_integrated <- function(output_dir, atol = 2e-7,
                                 tol = 1e-10, tol_fe = 1e-10,
                                 rank_tol = 1e-10) {
  if (!requireNamespace("spdid", quietly = TRUE) ||
      as.character(getNamespaceVersion("spdid")) != "0.1.1") {
    stop("G2.04 QA requires the loaded candidate spdid 0.1.1.", call. = FALSE)
  }
  if (!requireNamespace("fixest", quietly = TRUE) ||
      !requireNamespace("Matrix", quietly = TRUE)) {
    stop("G2.04 QA requires fixest and Matrix.", call. = FALSE)
  }
  if (!is.character(output_dir) || length(output_dir) != 1L ||
      is.na(output_dir) || !nzchar(output_dir))
    stop("output_dir must be one valid path.", call. = FALSE)
  if (file.exists(output_dir) || dir.exists(output_dir))
    stop("Output directory already exists; choose a NEW path.", call. = FALSE)
  for (v in list(atol, tol, tol_fe, rank_tol)) {
    if (!is.numeric(v) || length(v) != 1L || !is.finite(v) || v <= 0)
      stop("All tolerances must be positive and finite.", call. = FALSE)
  }
  p <- .spdid_g2_qa_panel()
  ids <- sort(unique(p$id)); K <- length(ids)
  W <- matrix(0, K, K, dimnames = list(ids, ids))
  for (i in seq_len(K)) W[i, (i %% K) + 1L] <- 1
  cases <- list(
    one_fe = list(fe = "id", weighted = FALSE),
    two_fe_weighted = list(fe = c("id", "t"), weighted = TRUE),
    three_fe_nested = list(fe = c("id", "t", "zone"), weighted = TRUE),
    zero_fe_intercept = list(fe = character(), weighted = TRUE),
    single_level_fe = list(fe = "constant", weighted = TRUE),
    no_controls = list(fe = c("id", "t"), weighted = TRUE,
                       controls = character()),
    redundant_control = list(fe = c("id", "t"), weighted = TRUE,
                             controls = c("x1", "x1_dup", "x2")),
    unbalanced = list(fe = c("id", "t"), weighted = TRUE,
                      keep = !(p$id %in% c("U03", "U08") & p$t %in% c(3L, 6L))),
    singleton = list(fe = c("id", "t"), weighted = TRUE,
                     keep = p$id != "U18" | p$t == 5L),
    explicit_sample = list(fe = c("id", "t"), weighted = TRUE,
                           sample = "window"),
    disconnected_fe = list(fe = c("id", "t"), weighted = TRUE,
                           keep = ((match(p$id, ids) <= 9L & p$t <= 5L) |
                                   (match(p$id, ids) > 9L & p$t > 5L))),
    zero_exposure = list(fe = c("id", "t"), weighted = TRUE,
                         zero_W = TRUE),
    restricted_model = list(fe = c("id", "t"), weighted = TRUE,
                            model = "restricted"),
    no_exposure_model = list(fe = c("id", "t"), weighted = TRUE,
                             model = "no_exposure")
  )
  rows <- vector("list", length(cases))
  for (k in seq_along(cases)) {
    nm <- names(cases)[k]; config <- cases[[k]]
    ans <- tryCatch({
      d0 <- if (is.null(config$keep)) p else p[config$keep, , drop = FALSE]
      d0$window <- d0$t >= 3L & d0$t <= 9L
      W0 <- if (isTRUE(config$zero_W)) W * 0 else W
      d <- .spdid_g2_qa_design(d0, p, W0)
      sp <- list(model = if (is.null(config$model)) "unrestricted" else config$model,
                 fixed_effects = config$fe,
                 controls = if (is.null(config$controls)) c("x1", "x2") else config$controls,
                 outcome = "y", sample = config$sample,
                 weights = if (isTRUE(config$weighted)) "w" else NULL)
      x <- .spdid_g2_qa_one(d, sp, atol, tol, tol_fe, rank_tol)
      c(list(status = "PASS", detail = ""), x)
    }, error = function(e) list(status = "FAIL", detail = conditionMessage(e),
       rank_method = "", fe_rank = NA_integer_, max_r_diff = NA_real_,
       max_rw_diff = NA_real_, max_q_diff = NA_real_,
       max_fe_weighted_mean = NA_real_, ranks = "", nominal = ""))
    rows[[k]] <- data.frame(case = nm, status = ans$status, detail = ans$detail,
       rank_method = ans$rank_method, fe_rank = ans$fe_rank,
       max_r_diff = ans$max_r_diff, max_rw_diff = ans$max_rw_diff,
       max_q_diff = ans$max_q_diff,
       max_fe_weighted_mean = ans$max_fe_weighted_mean,
       ranks = ans$ranks, nominal = ans$nominal,
       stringsAsFactors = FALSE)
  }
  results <- do.call(rbind, rows)
  rownames(results) <- NULL
  summary <- data.frame(status = c("PASS", "FAIL"),
    count = c(sum(results$status == "PASS"), sum(results$status == "FAIL")))
  all_passed <- all(results$status == "PASS")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(output_dir)) stop("Cannot create output directory.", call. = FALSE)
  utils::write.csv(results, file.path(output_dir, "G2_04_results.csv"),
                   row.names = FALSE, na = "")
  utils::write.csv(summary, file.path(output_dir, "G2_04_summary.csv"),
                   row.names = FALSE)
  saveRDS(list(results = results, summary = summary, all_passed = all_passed),
          file.path(output_dir, "G2_04_full.rds"))
  capture.output(sessionInfo(), file = file.path(output_dir, "G2_04_sessionInfo.txt"))
  writeLines(c("G2.04 - integrated package v0.1.1 dense/scalable parity; UNPUBLISHED",
               paste0("all_passed=", all_passed),
               paste0("fixest=", as.character(utils::packageVersion("fixest"))),
               paste0("Matrix=", as.character(utils::packageVersion("Matrix"))),
               paste0("atol=", atol), paste0("tol=", tol),
               paste0("tol_fe=", tol_fe), paste0("rank_tol=", rank_tol),
               "Package integration candidate; no public release; no end-to-end memory benchmark performed."),
             file.path(output_dir, "G2_04_audit.log"))
  list(results = results, summary = summary, all_passed = all_passed,
       output_dir = normalizePath(output_dir, winslash = "/"))
}
