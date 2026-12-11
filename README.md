# `spdid` — spatial treatment and exposure designs

**Private release candidate 0.1.1 (G6.02; not published on GitHub or CRAN).** `spdid` supports researcher-declared spatial exposure designs for static difference-in-differences specifications. The conceptual reference is Chagas (2026), [*Journal of Regional Science*](https://doi.org/10.1111/jors.70105). The software does **not** identify causal effects merely by constructing a mapping, estimating a model or finding FWL variation.

## Workflow and public API

| Step | Function | Output / invariant |
| --- | --- | --- |
| Declare panel | `exposure_design()` | `exposure_design` with explicit unit, time and treatment |
| Declare spatial links | `exposure_map()` | `exposure_map`; imported `W` is authoritative, rows receive from columns |
| Compute exposure | `add_exposure()` | Copy of design with `S = W D` and `00/01/10/11` states |
| Diagnose support | `diagnose_support()` | `exposure_support`; never trims rare cells automatically |
| Fit one static model | `estimate_exposure()` | `exposure_fit`; `fixest::feols` with explicit sample and FE |
| Clustered uncertainty | `exposure_inference()` | New fit with complete named covariance and original sample |
| Test slope equality | `exposure_tests()` | Wald test `beta_t = beta_u`; non-rejection is **not** equivalence |
| Conditional effects | `exposure_effects()` | `tau_11(s)`, `tau_01(s)`, `tau_11,R(s)`; optional `delta_D(s)` |

The `no_exposure`, `restricted` and `unrestricted` model choices are explicit. Fixed effects, controls, weights, reference population, exposure levels and clustering are analyst-declared. No automatic comparison-group selection is performed. `plot_exposure_map()` requires geographic inputs for mapping and never redefines `W`.

### Reproducible synthetic example

Requires the suggested package `fixest`; this example uses **no ULEZ data** and no author-specific paths. On an installed package:

```r
library(spdid)
stopifnot(requireNamespace("fixest", quietly = TRUE))
script <- system.file("validation", "I7_02_SYNTHETIC_WORKFLOW.R",
                      package = "spdid", mustWork = TRUE)
env <- new.env(parent = baseenv())
sys.source(script, envir = env)
syn <- env$spdid_i7_synthetic_workflow()
print(syn$coefficient_table)
print(syn$wald)

# Added in 0.1.1: same-exposure treated-minus-untreated contrast.
with_contrast <- exposure_effects(
  syn$fit, s = c(0, 0.5),
  population = "Synthetic receivers on the model estimation sample",
  scale = "log_points", outcome_is_log = FALSE,
  include_delta_D = TRUE, support_radius = 0
)
subset(with_contrast$effects$results, effect == "delta_D")
with_contrast$effects$delta_D_support
```

The example's outcome is in *levels*, so the legacy argument name `scale = "log_points"` denotes the untransformed linear-effect scale in this call; **do not interpret those estimates as log effects**. For a genuinely log-transformed outcome, exact percent effects require `scale = "percent_exact", outcome_is_log = TRUE`.

## New in version 0.1.1

### Scalable identifying-support diagnostics

The original `diagnose_support()` default remains **`backend = "dense"`**. For `level = "identifier"` or `"effective"`, one may choose `backend = "scalable"` for weighted fixed-effect absorption and sparse/graph FE rank diagnostics (suggested packages `fixest`, `Matrix`), or `backend = "auto"` to choose the scalable backend when the *nominal* dense design matrix exceeds `max_dense_bytes` (default 512 MiB). This guard is **not** observed peak RAM. Sparse QR for three or more FE dimensions can still experience fill-in; no unlimited scaling guarantee is made.

```r
spec <- list(model = "unrestricted", fixed_effects = c("id", "t"),
             outcome = "y", controls = "x")
sup <- diagnose_support(syn$design, level = "effective",
                        specification = spec, backend = "scalable")
print(sup)
```

`raw` and `distribution` are descriptive; `identifier` residualizes each target regressor against FE, controls and **all other** included regressors; `effective` summarizes physical-unit shares `q_i` from squared weighted residuals and `N_eff = 1 / sum(q_i^2)`. These are diagnostics of algebraic identifying variation and concentration, **not** a causal-support certificate, a count of independent clusters or an adjustment to uncertainty.

### Same-exposure contrast

For the unrestricted model, `include_delta_D = TRUE` adds

`delta_D(s) = beta_d + s (beta_t - beta_u)`

using the **full** named covariance and the inference convention previously set by `exposure_inference()`. The default `FALSE` preserves original effect rows and schema. The optional `effects$delta_D_support` reports common observed exposure ranges and counts of observations and **distinct physical units** from the actual estimation sample, with an exact-match radius of zero by default. A positive `support_radius` is an explicit descriptive neighborhood; it does not trim observations. An outside-common-range warning retains the estimate. Overlapping ranges or nearby observations alone do not establish conditional causal comparability, especially at sparse exposure values.

## Scope, object types and limitations

The registered S3 print methods for `exposure_aggregate` and `exposure_stress` are **reserved structural containers** from prior versions; version 0.1.1 does not export an aggregation estimator or a mapping-robustness engine. They remain registered to preserve compatibility and avoid prematurely removing historical object types.

The package has **no** dynamic/stacked estimators, Conley/spatial HAC, spatial bootstrap, automatic `W` selection, policy-total aggregation or causal-identification certification. The London ULEZ illustration relies on **external** data and cannot be reproduced by installing the package alone. Set `SPDID_ULEZ_DATA_DIR` only if the canonical inputs are separately available and permitted; otherwise the two external-data tests remain documented skips.

**Validation at the G5 technical gate (11 December 2026; frozen G4.01 source):** Windows 11 / R 4.5.1 completed the full `testthat` suite without failures (two external ULEZ-data `SKIP`s); independent FWL QA 14/14, contrast QA 10/10, QR comparison 10/10, baseline 0.1.0 parity 122/122 and five synthetic benchmark configurations 5/5. `R CMD build` regenerated the vignette, and `R CMD check --as-cran` reported 0 ERROR, 0 WARNING and 2 NOTE (`New submission`; `unable to verify current time`). These numbers apply to the **previous G4.01 source bytes**, not to this documentary successor. **G6.02 must pass a fresh test suite, build and CRAN check before distribution.** All runs reported here used Windows; no Linux/macOS validation for 0.1.1 is claimed. Synthetic diagnostics do not prove causal identification or general memory savings. The 0.1.0 CRAN submission was pending manual review at the latest status check on 11 December 2026; do not infer acceptance. No 0.1.1 push, tag, GitHub release or CRAN submission is authorized.

See `vignette("spdid-static-workflow", package = "spdid")`, `NEWS.md`, and `inst/validation/G6_02_RELEASE_READINESS.md` for the current validation and release process. Earlier I6/I7 scripts under `inst/validation/` are retained as **historical** checks pinned to earlier versions and must not be run as 0.1.1 release gates.
