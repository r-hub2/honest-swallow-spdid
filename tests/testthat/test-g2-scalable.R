# G2.04 regression tests for optional scalable-FWL backend.
# All previous 0.1.0 tests remain unchanged.
make_g2_04_fixture <- function(zero_w = FALSE) {
  ids <- sprintf("U%02d", seq_len(12L))
  p <- expand.grid(id = ids, t = 1:8, KEEP.OUT.ATTRS = FALSE,
                   stringsAsFactors = FALSE)
  ii <- match(p$id, ids); tt <- p$t
  p$D <- as.integer(ii <= 8L & tt >= 2L + (ii %% 4L))
  p$zone <- paste0("Z", ((ii - 1L) %% 3L) + 1L)
  p$x <- sin(ii + tt / 3)
  p$xdup <- p$x
  p$w <- 1 + ((ii + tt) %% 3L)
  p$y <- 1 + .5 * p$D + .3 * p$x + .1 * tt
  W <- matrix(0, length(ids), length(ids), dimnames = list(ids, ids))
  if (!zero_w) for (k in seq_along(ids)) W[k, (k %% length(ids)) + 1L] <- 1
  d <- exposure_design(p, "id", "t", "D")
  m <- exposure_map(W, ids, ids,
                    mechanism = "synthetic directed ring",
                    justification = "G2.04 package regression test")
  add_exposure(d, m)
}

.g2_04_compare <- function(design, spec, tol = 1e-7) {
  a <- diagnose_support(design, level = "effective", specification = spec,
                        backend = "dense")
  b <- diagnose_support(design, level = "effective", specification = spec,
                        backend = "scalable")
  expect_identical(names(a), names(b))
  expect_identical(a$raw, b$raw)
  expect_identical(a$distribution, b$distribution)
  expect_identical(a$residualized$specification,
                   b$residualized$specification)
  expect_identical(a$residualized$summary$rank_other,
                   b$residualized$summary$rank_other)
  expect_identical(a$residualized$summary$n_columns_other,
                   b$residualized$summary$n_columns_other)
  expect_identical(a$residualized$summary$identified,
                   b$residualized$summary$identified)
  for (nm in names(a$residualized$components)) {
    x <- a$residualized$components[[nm]]
    y <- b$residualized$components[[nm]]
    expect_identical(names(x), names(y))
    expect_identical(x$selected_indices, y$selected_indices)
    expect_equal(x$residuals, y$residuals, tolerance = tol)
    expect_equal(x$weighted_residuals, y$weighted_residuals,
                 tolerance = tol)
    expect_equal(x$weighted_residual_ss, y$weighted_residual_ss,
                 tolerance = tol)
  }
  expect_equal(a$effective$summary$N_eff,
               b$effective$summary$N_eff, tolerance = tol)
  for (nm in names(a$effective$by_component)) {
    x <- a$effective$by_component[[nm]]
    y <- b$effective$by_component[[nm]]
    expect_identical(x$unit_id, y$unit_id)
    expect_equal(x$q, y$q, tolerance = tol)
  }
  invisible(b)
}

test_that("G2.04: historic dense default and explicit dense are identical", {
  x <- make_g2_04_fixture()
  s <- list(model = "unrestricted", fixed_effects = c("id", "t"),
            outcome = "y")
  expect_identical(diagnose_support(x, "effective", specification = s),
                   diagnose_support(x, "effective", specification = s,
                                    backend = "dense"))
})

test_that("G2.04: weighted 2-FE and nested 3-FE full contracts agree", {
  skip_if_not_installed("fixest")
  skip_if_not_installed("Matrix")
  x <- make_g2_04_fixture()
  s <- list(model = "unrestricted", fixed_effects = c("id", "t"),
            outcome = "y", controls = c("x"), weights = "w")
  .g2_04_compare(x, s)
  s$fixed_effects <- c("id", "t", "zone")
  .g2_04_compare(x, s)
  s$controls <- c("x", "xdup")
  .g2_04_compare(x, s)
})

test_that("G2.04: models and zero exposure preserve undefined N_eff", {
  skip_if_not_installed("fixest")
  skip_if_not_installed("Matrix")
  x <- make_g2_04_fixture(zero_w = TRUE)
  s <- list(model = "unrestricted", fixed_effects = c("id", "t"),
            outcome = "y", controls = "x", weights = "w")
  b <- .g2_04_compare(x, s)
  expect_true(is.na(b$effective$summary$N_eff[
    b$effective$summary$term == "DS"]))
  s$model <- "restricted"
  .g2_04_compare(x, s)
  s$model <- "no_exposure"
  .g2_04_compare(x, s)
})

test_that("G2.04: auto selects appropriate backend without silent drops", {
  skip_if_not_installed("fixest")
  skip_if_not_installed("Matrix")
  x <- make_g2_04_fixture()
  s <- list(model = "unrestricted", fixed_effects = c("id", "t"),
            outcome = "y", controls = "x", weights = "w")
  a <- diagnose_support(x, "effective", specification = s, backend = "auto")
  expect_null(attr(a, "g2_backend_diagnostics"))
  b <- diagnose_support(x, "effective", specification = s,
                        backend = "auto", max_dense_bytes = 1)
  expect_true(is.list(attr(b, "g2_backend_diagnostics")))
  expect_error(diagnose_support(x, "effective", specification = s,
                                backend = "dense", max_dense_bytes = 1),
               "max_dense_bytes")
  expect_error(diagnose_support(x, "effective", specification = s,
                                backend = "unknown"), "arg")
})
