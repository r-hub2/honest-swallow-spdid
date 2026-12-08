# Gate I5: independent covariance algebra, convention and input tests.
# No pre-existing I1-I4 test file is modified.

make_i5_design <- function() {
  ids <- sprintf("s%02d", seq_len(14))
  p <- expand.grid(id = ids, month = seq_len(9),
                   KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  i <- match(p$id, ids)
  t0 <- c(2, 4, 6, 99, 3, 5, 99, 2, 7, 99, 4, 6, 99, 5)
  p$D <- as.integer(p$month >= t0[i])
  p$z <- sin(i * 0.29 + p$month * 0.11) + .05 * cos(i * p$month)
  p$wt <- 1 + ((i * p$month) %% 5) / 10
  W <- matrix(0, length(ids), length(ids), dimnames = list(ids, ids))
  for (j in seq_along(ids)) {
    W[j, (j %% length(ids)) + 1L] <- 0.6
    W[j, ((j + 2L) %% length(ids)) + 1L] <- 0.4
  }
  d <- exposure_design(p, "id", "month", "D")
  map <- exposure_map(W, ids, ids, normalization = "none",
                      mechanism = "controlled synthetic network",
                      justification = "I5 independent inference tests")
  d <- add_exposure(d, map)
  st <- d$exposure$states$data
  d$data$y <- 0.16 * i + .13 * d$data$month +
    .8 * st$D + .38 * st$D * st$S - .65 * (1 - st$D) * st$S +
    .3 * d$data$z + .09 * sin(i * d$data$month / 2) +
    .045 * cos(i * (d$data$month + 1) / 3)
  d
}

make_i5_independent <- function(d, model = "unrestricted", weighted = FALSE) {
  v <- d$data
  st <- d$exposure$states$data
  v$D_ref <- st$D
  v$S_ref <- st$S
  v$DS_ref <- st$D * st$S
  v$US_ref <- (1 - st$D) * st$S
  f <- switch(model,
              no_exposure = y ~ D_ref + z | id + month,
              restricted = y ~ D_ref + S_ref + z | id + month,
              unrestricted = y ~ D_ref + DS_ref + US_ref + z | id + month)
  fixest::feols(f, data = v, cluster = ~ id,
                weights = if (weighted) ~ wt else NULL,
                notes = FALSE, warn = FALSE)
}

map_i5_terms <- function(model) {
  switch(model,
         no_exposure = c(D = "D_ref", z = "z"),
         restricted = c(D = "D_ref", S = "S_ref", z = "z"),
         unrestricted = c(D = "D_ref", DS = "DS_ref", US = "US_ref", z = "z"))
}

test_that("I5 one-way covariance and t statistics match independently clustered fixest", {
  skip_if_not_installed("fixest")
  d <- make_i5_design()
  for (m in c("no_exposure", "restricted", "unrestricted")) {
    f0 <- estimate_exposure(d, "y", m, c("id", "month"), controls = "z")
    keep <- f0
    ours <- exposure_inference(f0)
    ind <- make_i5_independent(d, m)
    mapping <- map_i5_terms(m)
    V0 <- stats::vcov(ind)[unname(mapping), unname(mapping), drop = FALSE]
    dimnames(V0) <- list(names(mapping), names(mapping))
    expect_equal(ours$inference$vcov[names(mapping), names(mapping)], V0,
                 tolerance = 1e-9)
    obs <- ours$inference$coefficients
    indc <- as.data.frame(fixest::coeftable(ind))
    for (j in seq_along(mapping)) {
      term <- names(mapping)[j]
      expect_equal(obs$std_error[obs$term == term],
                   as.numeric(indc[unname(mapping)[j], 2L]), tolerance = 1e-8)
      expect_equal(obs$p_value[obs$term == term],
                   as.numeric(indc[unname(mapping)[j], 4L]), tolerance = 1e-8)
    }
    expect_equal(ours$inference$df_t, length(unique(d$data$id)) - 1L)
    expect_identical(f0, keep)
    expect_identical(f0$estimation$sample_keys, ours$estimation$sample_keys)
    expect_equal(f0$estimation$coefficients, ours$estimation$coefficients)
  }
})

test_that("I5 Wald equality uses covariance between treated and untreated slopes", {
  skip_if_not_installed("fixest")
  d <- make_i5_design()
  fit <- estimate_exposure(d, "y", "unrestricted", c("id", "month"), "z")
  fit <- exposure_inference(fit)
  fit2 <- exposure_tests(fit)
  w <- fit2$inference$tests$equal_exposure_slopes
  b <- stats::setNames(fit$inference$coefficients$estimate,
                       fit$inference$coefficients$term)
  V <- fit$inference$vcov
  z <- unname(b["DS"] - b["US"])
  vv <- unname(V["DS", "DS"] + V["US", "US"] - 2 * V["DS", "US"])
  expect_equal(w$contrast, z)
  expect_equal(w$std_error, sqrt(vv), tolerance = 1e-12)
  expect_equal(w$p_value,
               2 * stats::pt(abs(z / sqrt(vv)), df = 13, lower.tail = FALSE),
               tolerance = 1e-12)
  expect_equal(w$wald_f, w$statistic_t^2)
  expect_length(fit$inference$tests, 0)
})

test_that("I5 effects use joint delta variance, including covariance", {
  skip_if_not_installed("fixest")
  d <- make_i5_design()
  fit <- exposure_inference(estimate_exposure(
    d, "y", "unrestricted", c("id", "month"), "z"))
  eff <- exposure_effects(fit, s = c(0, .3, 1),
                          population = "selected synthetic treated units")
  tab <- eff$effects$results
  expect_equal(nrow(tab), 6)
  expect_true(all(tab$population == "selected synthetic treated units"))
  b <- stats::setNames(fit$inference$coefficients$estimate,
                       fit$inference$coefficients$term)
  V <- fit$inference$vcov
  target <- tab[tab$effect == "tau_11" & tab$s == .3, ]
  expect_equal(target$estimate, unname(b["D"] + .3 * b["DS"]))
  expected_v <- V["D", "D"] + .3^2 * V["DS", "DS"] +
    2 * .3 * V["D", "DS"]
  expect_equal(target$std_error, sqrt(expected_v), tolerance = 1e-10)
  expect_equal(tab$estimate[tab$effect == "tau_01" & tab$s == 0], 0)
  expect_true(is.na(tab$p_value[tab$effect == "tau_01" & tab$s == 0]))
  expect_true(tab$degenerate[tab$effect == "tau_01" & tab$s == 0])
})

test_that("I5 percent transformation uses exact endpoints and delta SE", {
  skip_if_not_installed("fixest")
  d <- make_i5_design()
  fit <- estimate_exposure(d, "y", "restricted", c("id", "month"), "z")
  fit <- exposure_inference(fit, ci_method = "jrs_1.96")
  pct <- exposure_effects(fit, s = .4, population = "S = 0.4 artificial",
                          scale = "percent_exact", outcome_is_log = TRUE)
  lp <- exposure_effects(fit, s = .4, population = "S = 0.4 artificial")
  p <- pct$effects$results
  l <- lp$effects$results
  expect_identical(p$effect, "tau_11_R")
  expect_equal(p$estimate, 100 * expm1(l$estimate))
  expect_equal(p$std_error, 100 * exp(l$estimate) * l$std_error)
  expect_equal(p$conf_low, 100 * expm1(l$conf_low))
  expect_equal(p$conf_high, 100 * expm1(l$conf_high))
  expect_equal(l$conf_low, l$estimate - 1.96 * l$std_error)
})

test_that("I5 explicit two-way clustering retains original coefficients", {
  skip_if_not_installed("fixest")
  d <- make_i5_design()
  fit <- estimate_exposure(d, "y", "unrestricted", c("id", "month"), "z")
  one <- exposure_inference(fit)
  two <- exposure_inference(fit, cluster = c("id", "month"))
  expect_identical(two$inference$clusters, c("id", "month"))
  expect_equal(two$inference$cluster_counts, c(id = 14L, month = 9L))
  expect_equal(one$estimation$coefficients, two$estimation$coefficients)
  expect_equal(one$estimation$sample_rows, two$estimation$sample_rows)
  ref <- make_i5_independent(d, "unrestricted")
  V <- stats::vcov(ref, vcov = ~ id + month)
  mapping <- map_i5_terms("unrestricted")
  V <- V[unname(mapping), unname(mapping), drop = FALSE]
  dimnames(V) <- list(names(mapping), names(mapping))
  expect_equal(two$inference$vcov, V, tolerance = 1e-7)
})

test_that("I5 weight and sample can be clustered without estimation changes", {
  skip_if_not_installed("fixest")
  d <- make_i5_design()
  d$data$keep <- !(d$data$id == "s14" & d$data$month >= 7)
  f <- estimate_exposure(d, "y", "unrestricted", c("id", "month"), "z",
                         weights = "wt", sample = "keep")
  new <- exposure_inference(f)
  expect_equal(new$estimation$nobs, sum(d$data$keep))
  expect_identical(new$estimation$sample_rows, f$estimation$sample_rows)
  expect_equal(new$estimation$coefficients, f$estimation$coefficients)
  expect_true(all(is.finite(new$inference$coefficients$std_error)))
})

test_that("I5 rejects invalid or causally ambiguous inference calls", {
  skip_if_not_installed("fixest")
  d <- make_i5_design()
  fit <- estimate_exposure(d, "y", "unrestricted", c("id", "month"), "z")
  expect_error(exposure_tests(fit), "exposure_inference")
  expect_error(exposure_effects(fit, s = 1, population = "test"), "exposure_inference")
  expect_error(exposure_inference(fit, cluster = "absent"), "cluster")
  expect_error(exposure_inference(fit, cluster = c("id", "id")), "cluster")
  expect_error(exposure_inference(fit, level = 1.0), "level")
  expect_error(exposure_inference(fit, level = 0.90, ci_method = "jrs_1.96"),
               "95%")
  inf <- exposure_inference(fit)
  expect_error(exposure_effects(inf, s = -1, population = "test"),
               "nonnegative")
  expect_error(exposure_effects(inf, s = 1), "population")
  expect_error(exposure_effects(inf, s = 1, population = "test",
                               scale = "percent_exact"), "outcome_is_log")
  r <- exposure_inference(estimate_exposure(d, "y", "restricted",
                                            c("id", "month"), "z"))
  expect_error(exposure_tests(r), "unrestricted")
  n <- exposure_inference(estimate_exposure(d, "y", "no_exposure",
                                            c("id", "month"), "z"))
  expect_error(exposure_effects(n, s = 1, population = "test"), "No implicit")
})
