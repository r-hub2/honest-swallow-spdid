make_i3_design <- function(remove_gap = FALSE, weights = FALSE) {
  ids <- c("A", "B", "C", "D", "E")
  p <- expand.grid(id = ids, t = 1:6, KEEP.OUT.ATTRS = FALSE,
                   stringsAsFactors = FALSE)
  p$D <- as.integer((p$id == "A" & p$t >= 2) |
                    (p$id == "B" & p$t >= 3) |
                    (p$id == "C" & p$t >= 5))
  p$y <- seq_len(nrow(p)) / 10
  p$weights <- 1 + (seq_len(nrow(p)) %% 3)
  w <- matrix(c(
    0, 1, 1, 0, 0,
    1, 0, 1, 0, 0,
    1, 1, 0, 0, 0,
    0, 1, 0, 0, 1,
    0, 0, 0, 1, 0
  ), 5, byrow = TRUE, dimnames = list(ids, ids))
  cal <- data.frame(source_id = p$id, period = p$t, D = p$D)
  if (remove_gap) p <- p[!(p$id == "C" & p$t == 4), , drop = FALSE]
  d <- exposure_design(p, "id", "t", "D")
  m <- exposure_map(w, ids, ids, mechanism = "synthetic adjacency",
                    justification = "I3 independent test")
  add_exposure(d, m, source_treatment = cal)
}

test_that("I3.01 reports physical unit counts, zero cells and unbalanced panel", {
  x <- make_i3_design(remove_gap = TRUE)
  old <- x
  z <- diagnose_support(x, level = "raw", rare_n = 3)
  expect_s3_class(z, "exposure_support")
  expect_false(z$identifying_computed)
  expect_identical(x, old)
  expect_equal(z$raw$summary$n_observations, 29)
  expect_equal(z$raw$summary$n_physical_units, 5)
  expect_equal(z$raw$summary$n_observed_periods, 6)
  expect_equal(z$raw$summary$unobserved_unit_period_pairs, 1)
  expect_equal(nrow(z$raw$by_period_state), 6 * 4)
  expect_equal(sum(z$raw$by_period_state$observations), 29)
  expect_true(any(z$raw$by_period_state$empty))
  expect_identical(z$raw$by_state$state, c("00", "01", "10", "11"))
  expect_equal(sum(z$raw$by_state$observations), 29)
  expect_equal(sum(z$raw$by_physical_unit$observations), 29)
  expect_true(any(z$raw$by_period_state$rare_physical_units))
})

test_that("I3.02 separates positive S from zeros and reports descriptive overlap", {
  x <- make_i3_design()
  out <- diagnose_support(x, level = "distribution")
  tab <- out$distribution$quantiles
  expect_true(all(c("all_S", "positive_S") %in% tab$population))
  expect_true(all(c("all", "D0", "D1", "00", "01", "10", "11") %in% tab$group))
  q_pos <- subset(tab, group == "all" & population == "positive_S")
  expect_true(all(q_pos$value >= 0))
  expect_true(all(q_pos$n == sum(x$exposure$states$data$S > 0)))
  expect_equal(nrow(out$distribution$overlap), 1)
  expect_true(is.logical(out$distribution$overlap$has_overlap))
  expect_false(out$identifying_computed)
  expect_length(out$residualized, 0)
})

test_that("I3.03 matches independent FWL projection with all OTHER components", {
  x <- make_i3_design()
  spec <- list(model = "unrestricted", fixed_effects = c("id", "t"),
               outcome = "y")
  result <- diagnose_support(x, level = "identifier", specification = spec)
  expect_true(result$identifying_computed)
  st <- x$exposure$states$data
  dat <- x$data
  zD <- as.numeric(st$D)
  zDS <- zD * st$S
  zUS <- (1 - zD) * st$S
  # Completely independent projection from stats::model.matrix and lm.fit.
  X_ref <- stats::model.matrix(~ factor(dat$id) + factor(dat$t) +
                                zD + zUS)
  r_ref <- stats::lm.fit(X_ref, zDS)$residuals
  r_pkg <- result$residualized$components$DS$residuals
  expect_equal(r_pkg, as.numeric(r_ref), tolerance = 1e-9)
  expect_equal(sum(X_ref[, 1] * r_pkg), 0, tolerance = 1e-8)
  expect_equal(result$residualized$specification$selected_n, 30)
  expect_length(result$effective, 0)
})

test_that("I3.04 weighted FWL q uses physical units, not observation count", {
  x <- make_i3_design()
  spec <- list(model = "unrestricted", fixed_effects = c("id", "t"),
               outcome = "y", weights = "weights")
  result <- diagnose_support(x, level = "effective", specification = spec)
  e <- result$effective
  expect_true(all(c("D", "DS", "US") %in% e$summary$term))
  for (component in names(result$residualized$components)) {
    diag <- result$residualized$components[[component]]
    tab <- e$by_component[[component]]
    expect_equal(nrow(tab), 5)
    if (isTRUE(diag$identified)) {
      expect_equal(sum(tab$q), 1, tolerance = 1e-12)
      expect_equal(e$summary$N_eff[e$summary$term == component],
                   1 / sum(tab$q^2), tolerance = 1e-12)
      expect_gte(e$summary$N_eff[e$summary$term == component], 1)
      expect_lte(e$summary$N_eff[e$summary$term == component], 5 + 1e-8)
      # Recalculate q independently from rowsum of weighted residual squares.
      q_ref <- rowsum(diag$weighted_residuals^2,
                      group = x$data$id[diag$selected_indices])
      q_ref <- as.numeric(q_ref[, 1]) / sum(q_ref[, 1])
      expect_equal(sort(tab$q), sort(q_ref), tolerance = 1e-12)
    } else {
      expect_true(all(is.na(tab$q)))
      expect_true(is.na(e$summary$N_eff[e$summary$term == component]))
    }
  }
})

test_that("explicit sample and complete positive weights are enforced", {
  x <- make_i3_design()
  x$data$keep <- x$data$t >= 2
  x$data$y[x$data$t == 1] <- NA_real_
  spec <- list(model = "restricted", fixed_effects = c("id", "t"),
               outcome = "y", sample = "keep", weights = "weights")
  z <- diagnose_support(x, level = "identifier", specification = spec)
  expect_equal(z$residualized$specification$selected_n, 25)
  spec$sample <- NULL
  expect_error(diagnose_support(x, level = "identifier", specification = spec),
               "Selected outcome")
  spec$sample <- "keep"
  x$data$weights[which(x$data$keep)[1]] <- 0
  expect_error(diagnose_support(x, level = "effective", specification = spec),
               "strictly positive")
})

test_that("nonidentified component has undefined N_eff and never fabricated zero", {
  x <- make_i3_design()
  ids <- c("A", "B", "C", "D", "E")
  W_zero <- matrix(0, 5, 5, dimnames = list(ids, ids))
  m_zero <- exposure_map(W_zero, ids, ids, mechanism = "zero network",
                         justification = "Explicit structural zeros")
  d0 <- exposure_design(x$data, "id", "t", "D")
  x <- add_exposure(d0, m_zero)
  sp <- list(model = "unrestricted", fixed_effects = c("id", "t"),
             outcome = "y")
  z <- diagnose_support(x, level = "effective", specification = sp)
  expect_false(z$residualized$components$DS$identified)
  expect_false(z$residualized$components$US$identified)
  expect_true(is.na(z$effective$summary$N_eff[z$effective$summary$term == "DS"]))
  expect_true(is.na(z$effective$summary$N_eff[z$effective$summary$term == "US"]))
})

test_that("invalid specification does not lead to implicit model selection", {
  x <- make_i3_design()
  expect_error(diagnose_support(x, level = "effective"), "specification")
  expect_error(diagnose_support(x, level = "identifier",
                               specification = list(model = "unrestricted")),
               "fixed_effects")
  expect_error(diagnose_support(x, level = "raw", rare_n = 0), "rare_n")
  expect_error(diagnose_support(x, level = "distribution",
                               quantile_probs = c(0.5, 0.5)), "quantile_probs")
})
