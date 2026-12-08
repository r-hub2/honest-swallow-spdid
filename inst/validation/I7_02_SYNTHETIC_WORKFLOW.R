# Stand-alone static workflow. This file defines a function only; source() is
# harmless. All observations and weights below are synthetic and deterministic.
# No external ULEZ data, JRS scripts or files are accessed.

spdid_i7_synthetic_workflow <- function() {
  if (!requireNamespace("fixest", quietly = TRUE)) {
    stop("Install the optional `fixest` package before estimating models.",
         call. = FALSE)
  }
  ids <- sprintf("u%02d", seq_len(12L))
  panel <- expand.grid(id = ids, t = seq_len(8L),
                       KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  panel$id <- as.character(panel$id)
  starts <- c(3, 5, 4, 99, 6, 99, 3, 5, 7, 99, 4, 99)
  ii <- match(panel$id, ids)
  panel$D <- as.integer(panel$t >= starts[ii])
  panel$x <- sin(ii * panel$t / 3) +
    0.05 * cos((ii + 1) * (panel$t - 1) / 2)
  W <- matrix(0, length(ids), length(ids),
              dimnames = list(ids, ids))
  for (j in seq_along(ids)) {
    W[j, (j %% length(ids)) + 1L] <- 0.65
    W[j, ((j + 1L) %% length(ids)) + 1L] <- 0.35
  }
  design <- spdid::exposure_design(panel, "id", "t", "D")
  map <- spdid::exposure_map(
    W = W, receiver_ids = ids, source_ids = ids,
    mechanism = "Synthetic directed neighbor network",
    justification = "Deterministic validation example; not a causal claim",
    normalization = "none"
  )
  design <- spdid::add_exposure(design, map)
  state <- design$exposure$states$data
  # Orthogonal deterministic disturbance: nonzero residual variance is needed
  # for meaningful cluster covariance, while known slopes remain exact.
  Z <- cbind(stats::model.matrix(~ id + factor(t), data = design$data),
             D = state$D, DS = state$D * state$S,
             US = (1 - state$D) * state$S, x = design$data$x)
  e0 <- sin(seq_len(nrow(panel)) * 1.37) +
        cos(seq_len(nrow(panel)) * 0.71)
  e <- base::qr.resid(base::qr(Z), e0)
  stopifnot(sum(e^2) > 1e-8)
  design$data$y <- 0.15 * ii + 0.05 * sin(ii) +
    0.02 * design$data$t + 2 * state$D +
    3 * state$D * state$S - 4 * (1 - state$D) * state$S +
    0.7 * design$data$x + 0.03 * e
  support <- spdid::diagnose_support(
    design, level = "effective",
    specification = list(model = "unrestricted", fixed_effects = c("id", "t"),
                         outcome = "y", controls = "x")
  )
  fit <- spdid::estimate_exposure(
    design, outcome = "y", model = "unrestricted",
    fixed_effects = c("id", "t"), controls = "x"
  )
  fit <- spdid::exposure_inference(fit, cluster = "id")
  fit <- spdid::exposure_tests(fit)
  fit <- spdid::exposure_effects(
    fit, s = c(0.5, 1),
    population = "Synthetic receivers, explicitly selected exposure levels",
    scale = "log_points", outcome_is_log = FALSE
  )
  stopifnot(fit$estimation$nobs == nrow(panel),
            all(c("D", "DS", "US", "x") %in%
                  fit$inference$coefficients$term))
  list(design = design, support = support, fit = fit,
       coefficient_table = fit$inference$coefficients,
       wald = fit$inference$tests$equal_exposure_slopes,
       conditional_effects = fit$effects$results)
}
