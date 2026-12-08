# Gate I4 synthetic tests: deterministic exact-parameter recovery and
# direct comparison against separately specified fixest regressions.

make_i4_design <- function() {
  ids <- sprintf("u%02d", seq_len(12))
  p <- expand.grid(id = ids, t = seq_len(8), KEEP.OUT.ATTRS = FALSE,
                   stringsAsFactors = FALSE)
  p$id <- as.character(p$id)
  t0 <- c(3, 5, 4, 99, 6, 99, 3, 5, 7, 99, 4, 99)
  p$D <- as.integer(p$t >= t0[match(p$id, ids)])
  p$x <- sin(match(p$id, ids) * p$t / 3) +
    .05 * cos((match(p$id, ids) + 1) * (p$t - 1) / 2)
  p$w <- 1 + ((match(p$id, ids) * p$t) %% 7) / 10
  W <- matrix(0, length(ids), length(ids),
              dimnames = list(ids, ids))
  for (i in seq_along(ids)) {
    W[i, (i %% length(ids)) + 1L] <- .65
    W[i, ((i + 1L) %% length(ids)) + 1L] <- .35
  }
  d <- exposure_design(p, "id", "t", "D")
  mp <- exposure_map(W, ids, ids, normalization = "none",
                     mechanism = "directed synthetic network",
                     justification = "I4 exact parameter test")
  d <- add_exposure(d, mp)
  s <- d$exposure$states$data$S
  D <- d$data$D
  i <- match(d$data$id, ids)
  d$data$y <- (0.15 * i + 0.05 * sin(i)) + .02 * d$data$t +
    2 * D + 3 * D * s - 4 * (1 - D) * s + .7 * d$data$x
  d
}

test_that("I4 recovers all three structural slopes in unrestricted model", {
  skip_if_not_installed("fixest")
  d <- make_i4_design()
  before <- d
  mod <- estimate_exposure(d, "y", "unrestricted", c("id", "t"), "x")
  expect_s3_class(mod, "exposure_fit")
  expect_identical(d, before)
  expect_equal(mod$estimation$nobs, nrow(d$data))
  expect_identical(mod$specification$model, "unrestricted")
  b <- stats::setNames(mod$estimation$coefficients$estimate,
                       mod$estimation$coefficients$term)
  expect_equal(unname(b[c("D", "DS", "US", "x")]),
               c(2, 3, -4, .7), tolerance = 1e-7)
  expect_length(mod$effects, 0)
  expect_length(mod$inference, 0)
  expect_length(mod$estimation$sample_rows, nrow(d$data))
  expect_equal(nrow(mod$estimation$sample_keys), nrow(d$data))
})

test_that("all three I4 specifications agree with independent fixest", {
  skip_if_not_installed("fixest")
  d <- make_i4_design()
  st <- d$exposure$states$data
  df <- d$data
  df$D_jrs <- st$D
  df$S_jrs <- st$S
  df$DS_jrs <- st$D * st$S
  df$US_jrs <- (1 - st$D) * st$S
  specs <- list(
    no_exposure = list(fml = y ~ D_jrs + x | id + t,
                       label = c(D = "D_jrs", x = "x")),
    restricted = list(fml = y ~ D_jrs + S_jrs + x | id + t,
                      label = c(D = "D_jrs", S = "S_jrs", x = "x")),
    unrestricted = list(fml = y ~ D_jrs + DS_jrs + US_jrs + x | id + t,
                        label = c(D = "D_jrs", DS = "DS_jrs", US = "US_jrs", x = "x"))
  )
  for (m in names(specs)) {
    ours <- estimate_exposure(d, "y", m, c("id", "t"), "x")
    ref <- fixest::feols(specs[[m]]$fml, data = df, notes = FALSE, warn = FALSE)
    ob <- stats::setNames(ours$estimation$coefficients$estimate,
                          ours$estimation$coefficients$term)
    rb <- stats::coef(ref)
    expect_equal(as.numeric(ob[names(specs[[m]]$label)]),
                 as.numeric(rb[unname(specs[[m]]$label)]), tolerance = 1e-10)
    expect_equal(ours$estimation$nobs, stats::nobs(ref))
  }
})

test_that("I4 honors weights and explicit sample, without hidden dropping", {
  skip_if_not_installed("fixest")
  d <- make_i4_design()
  d$data$keep <- !(d$data$id == "u12" & d$data$t >= 6)
  d$data$y[!d$data$keep] <- NA_real_
  fits <- estimate_exposure(d, "y", "unrestricted", c("id", "t"), "x",
                            sample = "keep", weights = "w")
  st <- d$exposure$states$data
  df <- d$data[d$data$keep, , drop = FALSE]
  df$D_ref <- st$D[d$data$keep]
  df$DS_ref <- st$D[d$data$keep] * st$S[d$data$keep]
  df$US_ref <- (1 - st$D[d$data$keep]) * st$S[d$data$keep]
  independent <- fixest::feols(y ~ D_ref + DS_ref + US_ref + x | id + t,
                                data = df, weights = ~ w,
                                notes = FALSE, warn = FALSE)
  a <- stats::setNames(fits$estimation$coefficients$estimate,
                        fits$estimation$coefficients$term)
  b <- stats::coef(independent)
  expect_equal(unname(a[c("D", "DS", "US", "x")]),
               unname(b[c("D_ref", "DS_ref", "US_ref", "x")]),
               tolerance = 1e-10)
  expect_equal(fits$estimation$nobs, sum(d$data$keep))
  expect_equal(fits$estimation$sample_rows, which(d$data$keep))
  expect_error(estimate_exposure(d, "y", "unrestricted", c("id", "t"), "x"),
               "Outcome must be")
  d$data$w[which(d$data$keep)[1]] <- 0
  expect_error(estimate_exposure(d, "y", "unrestricted", c("id", "t"), "x",
                                 sample = "keep", weights = "w"),
               "strictly positive")
})

test_that("I4 errors on missing choices, unknown models or collinear exposure", {
  skip_if_not_installed("fixest")
  d <- make_i4_design()
  expect_error(estimate_exposure(d, "y", fixed_effects = c("id", "t")),
               "model.*explicitly")
  expect_error(estimate_exposure(d, "y", "unrestricted"),
               "fixed_effects.*explicitly")
  expect_error(estimate_exposure(d, "y", "other", c("id", "t")),
               "model")
  expect_error(estimate_exposure(d, "y", "unrestricted", c("id", "t"),
                                 controls = "absent"), "Missing specification columns")
  expect_error(estimate_exposure(exposure_design(d$data, "id", "t", "D"),
                                 "y", "unrestricted", c("id", "t")),
               "requires exposure")
  ids <- unique(d$data$id)
  Wzero <- matrix(0, length(ids), length(ids), dimnames = list(ids, ids))
  dz <- exposure_design(d$data, "id", "t", "D")
  dz <- add_exposure(dz, exposure_map(Wzero, ids, ids,
                                    mechanism = "isolated", justification = "test"))
  expect_error(estimate_exposure(dz, "y", "unrestricted", c("id", "t")),
               "collinear|not fully identified")
})
