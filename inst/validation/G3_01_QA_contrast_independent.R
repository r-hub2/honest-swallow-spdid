# G3_01 QA: stand-alone, independent algebra and sample diagnostics.
# Only defines functions on source; executes when g3_01_qa_contrast() is called.
# Run after pkgload::load_all(candidate). Never mutates source/release/baseline.

.g3_01_fixture <- function() {
  ids <- sprintf("g%02d", seq_len(14))
  p <- expand.grid(id = ids, month = seq_len(9),
                   KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  ii <- match(p$id, ids)
  first <- c(2, 4, 6, 99, 3, 5, 99, 2, 7, 99, 4, 6, 99, 5)
  p$D <- as.integer(p$month >= first[ii])
  p$z <- sin(ii*.29 + p$month*.11) + .05*cos(ii*p$month)
  p$wt <- 1 + ((ii*p$month) %% 5)/10
  p$keep <- !(p$id == "g14" & p$month >= 7)
  W <- matrix(0, length(ids), length(ids), dimnames = list(ids, ids))
  for (j in seq_along(ids)) {
    W[j, (j %% length(ids)) + 1L] <- .6
    W[j, ((j + 2L) %% length(ids)) + 1L] <- .4
  }
  design <- spdid::exposure_design(p, "id", "month", "D")
  map <- spdid::exposure_map(W, ids, ids, normalization = "none",
                             mechanism = "G3 synthetic QA network",
                             justification = "No empirical interpretation")
  design <- spdid::add_exposure(design, map)
  st <- design$exposure$states$data
  design$data$y <- .16*ii + .13*design$data$month +
    .8*st$D + .38*st$D*st$S - .65*(1-st$D)*st$S +
    .3*design$data$z + .09*sin(ii*design$data$month/2) +
    .045*cos(ii*(design$data$month+1)/3)
  design
}

.g3_01_assert <- function(cond, label) {
  if (!isTRUE(cond)) stop(label, call. = FALSE)
  invisible(TRUE)
}
.g3_01_near <- function(a, b, tol = 1e-10) {
  isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol,
                   check.attributes = FALSE))
}

g3_01_qa_contrast <- function(output_dir, atol = 1e-10) {
  if (!inherits(spdid::exposure_effects, "function"))
    stop("spdid is not available.", call. = FALSE)
  if (dir.exists(output_dir) || file.exists(output_dir))
    stop("Output already exists; choose an unused directory.", call. = FALSE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  stopifnot(dir.exists(output_dir))
  results <- list()
  record <- function(name, expr) {
    begin <- proc.time()[["elapsed"]]
    x <- tryCatch({
      msg <- expr()
      list(status = "PASS", detail = as.character(msg)[1L])
    }, error = function(e) list(status = "FAIL", detail = conditionMessage(e)))
    results[[length(results) + 1L]] <<- data.frame(
      case = name, status = x$status, detail = x$detail,
      elapsed_sec = as.numeric(proc.time()[["elapsed"]] - begin),
      stringsAsFactors = FALSE)
    invisible(x$status)
  }
  d <- .g3_01_fixture()
  fit <- spdid::exposure_inference(spdid::estimate_exposure(
    d, "y", "unrestricted", c("id", "month"), "z",
    weights = "wt", sample = "keep"))
  b <- stats::setNames(fit$inference$coefficients$estimate,
                       fit$inference$coefficients$term)
  V <- fit$inference$vcov
  s_levels <- c(0, .4, 1)
  old <- spdid::exposure_effects(fit, s_levels, "G3 QA weighted selected")
  out <- spdid::exposure_effects(fit, s_levels, "G3 QA weighted selected",
                                 include_delta_D = TRUE, support_radius = 0)
  tab <- out$effects$results
  delta <- tab[tab$effect == "delta_D", , drop = FALSE]
  sup <- out$effects$delta_D_support

  record("legacy_schema_and_original_rows", function() {
    .g3_01_assert(nrow(old$effects$results) == 6L && nrow(tab) == 9L,
                  "original/default or new row count incorrect")
    a <- tab[tab$effect != "delta_D", , drop = FALSE]
    rownames(a) <- NULL
    z <- old$effects$results; rownames(z) <- NULL
    .g3_01_assert(identical(a, z), "legacy effects changed")
    .g3_01_assert(identical(names(a), names(tab)), "legacy schema changed")
    "Six legacy rows equal byte-for-byte after row-name normalization"
  })
  record("delta_estimates_independent_formula", function() {
    reference <- unname(b["D"] + s_levels * (b["DS"] - b["US"]))
    .g3_01_assert(.g3_01_near(delta$estimate, reference, atol),
                  "D+s*(DS-US) differs")
    paste("max_abs_diff=", max(abs(delta$estimate-reference)))
  })
  record("delta_joint_vcov_manual_expansion", function() {
    reference <- vapply(s_levels, function(ss) {
      val <- V["D","D"] + 2*ss*(V["D","DS"]-V["D","US"]) +
        ss^2*(V["DS","DS"]+V["US","US"]-2*V["DS","US"])
      sqrt(val)
    }, numeric(1))
    .g3_01_assert(.g3_01_near(delta$std_error, reference, atol),
                  "joint variance or covariance cross term differs")
    paste("max_abs_diff=", max(abs(delta$std_error-reference)))
  })
  record("delta_s_zero_equals_direct_D", function() {
    .g3_01_assert(.g3_01_near(delta$estimate[1], b["D"], atol),
                  "delta_D(0) mismatch")
    .g3_01_assert(.g3_01_near(delta$std_error[1], sqrt(V["D","D"]), atol),
                  "delta_D(0) SE mismatch")
    "s=0 returns b_D and sqrt(V_DD)"
  })
  record("delta_CI_and_p_t_df", function() {
    se <- delta$std_error
    p <- 2 * stats::pt(abs(delta$estimate / se),
                       df = fit$inference$df_t, lower.tail = FALSE)
    .g3_01_assert(.g3_01_near(delta$p_value, p, atol),
                  "p-value does not use stored df_t")
    .g3_01_assert(.g3_01_near(delta$conf_low,
                                delta$estimate - fit$inference$critical*se, atol),
                  "CI not based on inherited critical value")
    "t distribution, t_df and confidence critical correct"
  })
  record("percent_exact_se_and_endpoints", function() {
    pct <- spdid::exposure_effects(fit, .4, "G3 QA pct",
                                    scale = "percent_exact",
                                    outcome_is_log = TRUE,
                                    include_delta_D = TRUE)
    pr <- pct$effects$results[pct$effects$results$effect == "delta_D", ]
    lp <- delta[delta$s == .4, ]
    .g3_01_assert(.g3_01_near(pr$estimate, 100*expm1(lp$estimate), atol),
                  "percent transformed point mismatch")
    .g3_01_assert(.g3_01_near(pr$std_error,
                                100*exp(lp$estimate)*lp$std_error, atol),
                  "percent delta SE mismatch")
    .g3_01_assert(.g3_01_near(pr$conf_high, 100*expm1(lp$conf_high), atol),
                  "percent CI endpoint mismatch")
    "percent conversion and delta-method checks"
  })
  record("support_uses_actual_estimation_rows", function() {
    rows <- fit$estimation$sample_rows
    st <- fit$design$exposure$states$data[rows, , drop = FALSE]
    .g3_01_assert(all(sup$control_n_obs + sup$treated_n_obs == length(rows)),
                  "sample row count mismatch")
    for (ss in s_levels) {
      rr <- sup[sup$s == ss, ]
      .g3_01_assert(rr$control_n_near == sum(st$D == 0 & st$S == ss),
                    "control match count mismatch")
      .g3_01_assert(rr$treated_n_near == sum(st$D == 1 & st$S == ss),
                    "treated match count mismatch")
    }
    "All support calculations use selected sample and D groups"
  })
  record("outside_overlap_flag_warning_no_drop", function() {
    msg <- character()
    o <- withCallingHandlers(
      spdid::exposure_effects(fit, 2, "G3 QA beyond observed support",
                               include_delta_D = TRUE),
      warning = function(e) {
        msg <<- c(msg, conditionMessage(e))
        invokeRestart("muffleWarning")
      })
    .g3_01_assert(length(msg) == 1L && grepl("common", msg[1]),
                  "warning missing for nonoverlapping s")
    .g3_01_assert(identical(o$effects$delta_D_support$status,
                           "outside_common_range"),
                  "outside support flag missing")
    .g3_01_assert(nrow(o$effects$results) == 3L &&
                   identical(o$estimation$sample_rows, fit$estimation$sample_rows),
                  "estimation sample or results changed")
    "warning + flag retained estimates without sample selection"
  })
  record("restricted_model_rejects_same_s_D", function() {
    ff <- spdid::exposure_inference(spdid::estimate_exposure(
      d, "y", "restricted", c("id", "month"), "z"))
    e <- tryCatch({
      spdid::exposure_effects(ff, .4, "G3 QA", include_delta_D = TRUE)
      ""
    }, error = function(e) conditionMessage(e))
    .g3_01_assert(grepl("unrestricted", e), "no explicit restricted rejection")
    "restricted-model rejection preserved"
  })
  record("no_mutation_of_fit_objects", function() {
    .g3_01_assert(is.null(fit$effects$results) &&
                   identical(out$inference, fit$inference) &&
                   identical(out$estimation, fit$estimation),
                  "fit was altered by contrast computation")
    "input fit and I4/I5 results preserved"
  })
  r <- do.call(rbind, results)
  summary <- data.frame(status = c("PASS", "FAIL"),
                        count = c(sum(r$status == "PASS"),
                                  sum(r$status == "FAIL")),
                        stringsAsFactors = FALSE)
  utils::write.csv(r, file.path(output_dir, "G3_01_results.csv"), row.names = FALSE)
  utils::write.csv(summary, file.path(output_dir, "G3_01_summary.csv"),
                   row.names = FALSE)
  utils::write.csv(sup, file.path(output_dir, "G3_01_support.csv"),
                   row.names = FALSE)
  utils::write.csv(delta, file.path(output_dir, "G3_01_contrasts.csv"),
                   row.names = FALSE)
  capture.output(sessionInfo(), file = file.path(output_dir, "G3_01_sessionInfo.txt"))
  writeLines(c("ContextOps 2.0.0 — G3_01 contrast analytic QA",
               paste0("all_passed=", all(r$status == "PASS")),
               "Fixed original I4/I5 interface; no estimation refit by effects.",
               "Observed common range is necessary but insufficient for causal support.",
               "No baseline, GitHub, CRAN, manuscript or ACL changes."),
             file.path(output_dir, "G3_01_audit.log"))
  list(results = r, summary = summary, support = sup,
       contrasts = delta, all_passed = all(r$status == "PASS"))
}
