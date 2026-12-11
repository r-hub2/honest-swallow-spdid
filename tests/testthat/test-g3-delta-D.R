# Gate G3: exact same-S D contrast and descriptive overlap, independent algebra.
# Existing Gate I5 tests and Gate 2 source are preserved.

.g3_make_design <- function() {
  ids <- sprintf("g%02d", seq_len(14))
  p <- expand.grid(id = ids, month = seq_len(9),
                   KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  ii <- match(p$id, ids)
  onset <- c(2, 4, 6, 99, 3, 5, 99, 2, 7, 99, 4, 6, 99, 5)
  p$D <- as.integer(p$month >= onset[ii])
  p$z <- sin(ii * .29 + p$month * .11) + .05 * cos(ii * p$month)
  p$wt <- 1 + ((ii * p$month) %% 5) / 10
  W <- matrix(0, length(ids), length(ids), dimnames = list(ids, ids))
  for (j in seq_along(ids)) {
    W[j, (j %% length(ids)) + 1L] <- .6
    W[j, ((j + 2L) %% length(ids)) + 1L] <- .4
  }
  d <- exposure_design(p, "id", "month", "D")
  map <- exposure_map(W, ids, ids, normalization = "none",
                      mechanism = "G3 fixed synthetic network",
                      justification = "Independent numerical test only")
  d <- add_exposure(d, map)
  st <- d$exposure$states$data
  d$data$y <- .16 * ii + .13 * d$data$month +
    .8 * st$D + .38 * st$D * st$S - .65 * (1 - st$D) * st$S +
    .3 * d$data$z + .09 * sin(ii * d$data$month / 2) +
    .045 * cos(ii * (d$data$month + 1) / 3)
  d
}

.g3_fit <- function(model = "unrestricted", weighted = FALSE,
                    sample = NULL) {
  d <- .g3_make_design()
  fit <- estimate_exposure(d, "y", model, c("id", "month"), "z",
                           weights = if (weighted) "wt" else NULL,
                           sample = sample)
  exposure_inference(fit)
}

test_that("G3 is opt-in; default existing effect schema and values are unchanged", {
  skip_if_not_installed("fixest")
  fit <- .g3_fit()
  original <- exposure_effects(fit, s = c(0, .4), population = "G3 synthetic")
  explicit <- exposure_effects(fit, s = c(0, .4), population = "G3 synthetic",
                               include_delta_D = FALSE)
  expect_identical(original, explicit)
  expect_identical(original$effects$results$effect,
                   rep(c("tau_11", "tau_01"), 2L))
  expect_null(original$effects$delta_D_support)
  new <- exposure_effects(fit, s = c(0, .4), population = "G3 synthetic",
                          include_delta_D = TRUE)
  expect_identical(new$effects$results$effect,
                   rep(c("tau_11", "tau_01", "delta_D"), 2L))
  expect_identical(names(new$effects$results),
                   names(original$effects$results))
  keep <- new$effects$results$effect != "delta_D"
  kept <- new$effects$results[keep, , drop = FALSE]
  rownames(kept) <- NULL
  old <- original$effects$results
  rownames(old) <- NULL
  expect_equal(kept, old, tolerance = 1e-14)
  expect_identical(fit$effects, list())
  expect_identical(new$estimation, fit$estimation)
  expect_identical(new$inference, fit$inference)
})

test_that("G3 analytical coefficient-name contrast includes every joint covariance", {
  skip_if_not_installed("fixest")
  fit <- .g3_fit()
  coefs <- c(D = .25, DS = .60, US = -.10, z = .15)
  V <- matrix(c(
    1.0, .15, -.20, .04,
    .15, .70, .12, .02,
    -.20, .12, .90, -.03,
    .04, .02, -.03, .50
  ), 4L, 4L, byrow = TRUE, dimnames = list(names(coefs), names(coefs)))
  expect_true(min(eigen(V, symmetric = TRUE, only.values = TRUE)$values) > 0)
  shuffled <- c("US", "z", "D", "DS")
  fit$inference$coefficients <- fit$inference$coefficients[
    match(shuffled, fit$inference$coefficients$term), , drop = FALSE]
  fit$inference$coefficients$estimate <- unname(coefs[shuffled])
  fit$inference$vcov <- V[rev(shuffled), rev(shuffled), drop = FALSE]
  out <- exposure_effects(fit, s = c(0, .4, 1),
                          population = "named artificial contrast",
                          include_delta_D = TRUE)
  rows <- out$effects$results[out$effects$results$effect == "delta_D", ]
  expect_equal(rows$estimate, .25 + c(0, .4, 1) * (.60 - (-.10)),
               tolerance = 1e-12)
  for (j in seq_len(nrow(rows))) {
    ss <- rows$s[j]
    L <- c(D = 1, DS = ss, US = -ss, z = 0)
    vv <- as.numeric(t(L) %*% V %*% L)
    manual <- V["D", "D"] +
      2 * ss * (V["D", "DS"] - V["D", "US"]) +
      ss^2 * (V["DS", "DS"] + V["US", "US"] - 2 * V["DS", "US"])
    expect_equal(vv, manual, tolerance = 1e-13)
    expect_equal(rows$std_error[j], sqrt(vv), tolerance = 1e-12)
    expect_equal(rows$statistic_t[j], rows$estimate[j] / sqrt(vv),
                 tolerance = 1e-12)
    expect_equal(rows$p_value[j],
                 2 * stats::pt(abs(rows$statistic_t[j]),
                               df = fit$inference$df_t, lower.tail = FALSE),
                 tolerance = 1e-12)
    expect_equal(rows$conf_low[j],
                 rows$estimate[j] - fit$inference$critical * sqrt(vv),
                 tolerance = 1e-12)
  }
  expect_equal(rows$estimate[rows$s == 0], .25)
  expect_equal(rows$std_error[rows$s == 0], sqrt(V["D", "D"]))
})

test_that("G3 empirical fitted coefficients match manual D + s(DS-US)", {
  skip_if_not_installed("fixest")
  fit <- .g3_fit(weighted = TRUE)
  out <- exposure_effects(fit, s = c(0, .4, 1),
                          population = "weighted synthetic",
                          include_delta_D = TRUE, support_radius = .05)
  dat <- out$effects$results
  coef <- stats::setNames(fit$inference$coefficients$estimate,
                          fit$inference$coefficients$term)
  V <- fit$inference$vcov
  for (ss in c(0, .4, 1)) {
    row <- dat[dat$effect == "delta_D" & dat$s == ss, ]
    expect_equal(row$log_point_estimate,
                 unname(coef["D"] + ss * (coef["DS"] - coef["US"])))
    L <- stats::setNames(rep(0, length(coef)), names(coef))
    L["D"] <- 1; L["DS"] <- ss; L["US"] <- -ss
    vv <- as.numeric(crossprod(L, V[names(L), names(L), drop = FALSE] %*% L))
    expect_equal(row$log_point_se, sqrt(vv), tolerance = 1e-10)
  }
  expect_true(all(out$effects$delta_D_support$within_common_range))
})

test_that("G3 local support is aligned to actual estimation rows and distinct units", {
  skip_if_not_installed("fixest")
  d <- .g3_make_design()
  d$data$keep <- !(d$data$id == "g14" & d$data$month >= 7)
  fit <- exposure_inference(estimate_exposure(
    d, "y", "unrestricted", c("id", "month"), "z",
    weights = "wt", sample = "keep"))
  out <- exposure_effects(fit, s = c(0, .4, .4),
                          population = "selected weighted G3 sample",
                          include_delta_D = TRUE, support_radius = 0)
  sup <- out$effects$delta_D_support
  expect_equal(nrow(sup), 3L)
  expect_identical(sup$s_index, 1:3)
  expect_identical(sup$s, c(0, .4, .4))
  expect_true(all(sup$control_n_obs + sup$treated_n_obs ==
                  fit$estimation$nobs))
  sel <- fit$estimation$sample_rows
  st <- fit$design$exposure$states$data
  expect_equal(sup$control_n_units[1],
               length(unique(st$unit_id[sel][st$D[sel] == 0])))
  expect_equal(sup$treated_n_units[1],
               length(unique(st$unit_id[sel][st$D[sel] == 1])))
  expect_equal(sup$control_n_near[2],
               sum(st$D[sel] == 0 & abs(st$S[sel] - .4) <= 0))
  expect_equal(sup$treated_n_near[2],
               sum(st$D[sel] == 1 & abs(st$S[sel] - .4) <= 0))
  same <- transform(sup[3, ], s_index = 2L)
  rownames(same) <- rownames(sup[2, ])
  expect_identical(as.list(sup[2, ]), as.list(same))
  expect_identical(out$estimation$sample_rows, fit$estimation$sample_rows)
})

test_that("G3 outside common range is flagged and warned but not suppressed", {
  skip_if_not_installed("fixest")
  fit <- .g3_fit()
  out <- NULL
  expect_warning(
    out <- exposure_effects(fit, s = c(.4, 2),
                            population = "outside G3 synthetic support",
                            include_delta_D = TRUE),
    "outside the observed common")
  expect_equal(nrow(out$effects$results), 6L)
  expect_identical(out$effects$delta_D_support$status[2],
                   "outside_common_range")
  expect_false(out$effects$delta_D_support$within_common_range[2])
  expect_true(is.finite(out$effects$results$estimate[
    out$effects$results$effect == "delta_D" &
      out$effects$results$s == 2]))
  expect_identical(out$estimation, fit$estimation)
  expect_true(any(out$effects$delta_D_support$status %in%
                    c("within_range_local_match", "within_range_no_local_match")))
})

test_that("G3 percentage scale respects existing delta method and endpoints", {
  skip_if_not_installed("fixest")
  fit <- .g3_fit()
  logp <- exposure_effects(fit, s = .4, population = "G3 percent test",
                           include_delta_D = TRUE)
  pct <- exposure_effects(fit, s = .4, population = "G3 percent test",
                          scale = "percent_exact", outcome_is_log = TRUE,
                          include_delta_D = TRUE)
  rr <- logp$effects$results[logp$effects$results$effect == "delta_D", ]
  pp <- pct$effects$results[pct$effects$results$effect == "delta_D", ]
  expect_equal(pp$estimate, 100 * expm1(rr$estimate))
  expect_equal(pp$std_error, 100 * exp(rr$estimate) * rr$std_error)
  expect_equal(pp$conf_low, 100 * expm1(rr$conf_low))
  expect_equal(pp$conf_high, 100 * expm1(rr$conf_high))
  expect_equal(pp$log_point_estimate, rr$log_point_estimate)
  expect_equal(pp$p_value, rr$p_value)
})

test_that("G3 rejects invalid contrast configuration without changing old API", {
  skip_if_not_installed("fixest")
  fit <- .g3_fit()
  expect_error(exposure_effects(fit, .4, "G3 test", include_delta_D = NA),
               "include_delta_D")
  expect_error(exposure_effects(fit, .4, "G3 test", include_delta_D = 1),
               "include_delta_D")
  expect_error(exposure_effects(fit, .4, "G3 test", include_delta_D = TRUE,
                                support_radius = -1), "support_radius")
  expect_error(exposure_effects(fit, .4, "G3 test", include_delta_D = TRUE,
                                support_radius = Inf), "support_radius")
  restricted <- .g3_fit(model = "restricted")
  expect_error(exposure_effects(restricted, .4, "G3 test",
                                include_delta_D = TRUE), "unrestricted")
  base <- exposure_effects(restricted, .4, "G3 test")
  expect_identical(base$effects$results$effect, "tau_11_R")
})
