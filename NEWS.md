# spdid 0.1.0 — stable release candidate (2026-12-07)

- First stable *candidate* for the static treatment-exposure workflow.
- Includes researcher-declared W, D/S exposure states, raw and identifying support,
  three static models, clustered inference, Wald contrasts, and conditional effects.
- Adds a full synthetic-workflow package vignette (external ULEZ data never bundled).
- Prior core R code and original I1-I6 validation tests preserved byte-for-byte.
- GitHub tagging, CRAN submission and CRAN acceptance remain pending.
- This release candidate must pass new R CMD check --as-cran and platform checks.

# spdid 0.1.0.9014 - GitHub publication metadata candidate (2026-12-07)

- GPL-3 expressly approved and verbatim license text supplied in LICENSE.
- Maintainer email set to achagas@usp.br; planned repository a-chagas/spdid.
- Software CITATION added; release blockers and README updated.
- Core R methods, prior tests (I1-I6), NAMESPACE and manuals remain unchanged.
- GitHub publication is NOT yet confirmed; rerun testthat and R CMD check.

# spdid 0.1.0.9013 - Gate I7 pre-release packaging candidate (2026-12-07)

- I1-I6 validated baseline: 0.1.0.9012 PATCH01 (288 PASS, 0 FAIL/WARN/SKIP;
  R CMD check 0/0/0; independent I6.05 ULEZ audit 23/23). This historical
  validation **does not** validate this new version without new user-side R runs.
- Refresh README and DESCRIPTION to describe the implemented static MVP,
  preserving explicit scientific and release limitations.
- Add a stand-alone, dependency-conscious synthetic workflow and a separate
  read-only ULEZ static workflow. Both are under `inst/validation/`, with
  explicit handling of missing external ULEZ inputs and no on-load work.
- Add software/data attribution, release blockers, documented provenance,
  version-portability and frozen-code regression checks.
- Preserve **every prior R module**, public export, .Rd manual page, previous
  test and I6.05 audit script byte-for-byte from the 0.1.0.9012 PATCH01 ZIP.
- GPL-3, the `.invalid` maintainer email and the missing repository URL are
  unresolved **administrative blockers**. No public 0.1.0 release authorized.
- The candidate requires fresh testthat, R CMD check, release audit and
  independently declared metadata decisions. No dynamic or Conley methods.

# spdid 0.1.0.9012 - Gate I6 static ULEZ validation candidate (2026-12-07)

- Adds a reproducibility workflow for the static, fixed 3-km London ULEZ
  benchmark: original-artifact inventory, no/restricted/unrestricted table,
  FE-only displayed diagnostics, full-FWL identification diagnostics, and
  figures based on independently reconstructed plotting data.
- Validates samples, exposure, coefficient/SE/p, within-R2, BIC, Wald,
  published rounded LaTeX rows, benchmark cell support and underlying
  event-time plotting data against the read-only canonical JRS results.
- Distinguishes FE-only correlations/VIF in the paper from full conditional
  FWL residualization and N_eff validated in Gate I3.
- Does NOT estimate alternative W mappings, dynamic estimators, or spatial
  covariance/bootstraps; plots are validated by numeric data, not pixels.
- All R source modules, NAMESPACE, Rd files, and prior test files remain
  byte-for-byte identical to validated spdid 0.1.0.9011.
- Candidate ONLY: must pass R 4.5.1 testthat/R CMD check and I6.05 user-side
  canonical reconciliation before Gate I6 can be homologated.

# spdid 0.1.0.9011 — Gate I5 static inference candidate (2026-12-07)

- Added `exposure_inference()`: explicit one-/two-way clustered `fixest`
  covariance with documented small-sample correction and degrees of freedom;
  default cluster is the original physical receiving unit. Coefficient table
  includes cluster-based SE, p-values, and confidence intervals.
- Added `exposure_tests()`: one-df joint-covariance Wald contrast
  H0: beta_t = beta_u, with the exact covariance cross-term and explicitly
  reported Student t denominator degrees of freedom.
- Added `exposure_effects()`: tau_11(s), tau_01(s), tau_11,R(s),
  joint-covariance delta SE and CIs for user-declared exposure values and
  reference population; optional log-outcome-to-percent transformation.
- CI conventions explicitly separated: Student t, normal quantile, and
  JRS display convention of 1.96 for 95% CIs. No automatic model selection,
  aggregation, spatial HAC, or spatial bootstrap.
- I1-I4 R files, tests and estimators are unchanged; the I5 candidate
  requires user-side R tests, R CMD check and independent empirical JRS audit.

# spdid 0.1.0.9010 — Gate I4 static estimator candidate (2026-12-07)

- Added `estimate_exposure()` for explicit no_exposure, restricted and unrestricted
  static models, using only fixest::feols. No model selection, automatic sample
  cleaning, W changes, or inference/contrasts are implemented.
- Checks full sample membership, outcome and controls completeness, weights,
  rank and included regressors; returns model object, point estimates,
  physical sample keys and a provenance record.
- Added independent synthetic tests and an opt-in reconciliation script against
  canonical JRS `static_results.rds`.
- I1-I3 code is byte-for-byte unchanged from v0.1.0.9009.
- Requires user-side R 4.5.1 tests, R CMD check and numerical JRS audit.

# spdid 0.1.0.9009 — Gate I3 candidate (2026-12-07)

- Adds `diagnose_support()` with raw treatment/exposure support, distribution
  and positive-S overlap, independent FWL identifying-support projections,
  unit-level q contributions, and effective N for model-specific regressors.
- FWL conditions on explicit fixed effects, all OTHER model regressors,
  optional numeric controls and weights, without estimating causal effects.
  Undefined/collinear identifying support is reported as NA, not zero.
- Adds synthetic tests including unbalanced panels, sparse support, weighted
  FWL, omitted data, physical-unit concentration, and zero variation.
- Adds an independent ULEZ/JRS validation script, distributed separately.
- No changes to frozen I1/I2 R implementation files or original tests.
- Candidate is NOT homologated: R 4.5.1 testthat, R CMD check and I3.05
  empirical audit must be executed by the researcher before I3 closure.

# spdid 0.1.0.9008 — ULEZ test units patch (2026-12-07)

- Fixed only the independent ULEZ 3-km reference-matrix test:
  projected distances returned by `sf::st_distance()` carry a `units`
  class, so comparing them directly with bare numeric 0 or 3000 fails.
  Convert the distances to a numeric metre matrix, preserving order and
  dimensions, before comparing to 0 and 3000.
- No modifications to `exposure_map()`, geographic W construction,
  normalization, or exposure-state logic.
- The ULEZ reproduction inputs are maintained in a separate Drive folder
  beside the `spdid` package, to avoid inclusion in `R CMD build`.
- This candidate still requires user-side testthat and R CMD check.

# spdid 0.1.0.9007 — Gate I2-02 portability patch (2026-12-07)

- User validation of v0.1.0.9006 on R 4.5.1 / Windows: 108 PASS,
  0 failures, 0 test warnings, 2 skipped ULEZ external-data tests.
  R CMD check: 0 errors, 1 warning, 0 notes.
- Removed the sole non-ASCII character in `R/plot-exposure-map.R`,
  changing the static-map legend separator from an en dash to ASCII hyphen.
- No changes to the geographic W construction, matrix normalization,
  exposure calculations, map joins, or econometric semantics.
- R CMD check and automated tests for v0.1.0.9007 must be rerun by user.
- ULEZ empirical verification remains gated on SPDID_ULEZ_DATA_DIR.

# spdid 0.1.0.9006 — Gate I2-02 candidate (2026-12-07)

- I2-01 v0.1.0.9005 user-validated: 72 PASS, 1 external ULEZ SKIP,
  R CMD check: 0 errors / 0 warnings / 0 notes on Windows R 4.5.1.
- Optional researcher-provided sf or SHP/GPKG/GeoJSON/KML/KMZ/ZIP geography
  in `exposure_map()`. An existing W remains authoritative.
- Optional W construction by queen/rook contiguity, radius, distance band,
  k-nearest or distance decay; all choices and parameters are explicit.
- Validate geography ID matching, empty/invalid geometries, projected metre CRS
  for distances, source/receiver correspondence, and zero self-exposure.
- `plot_exposure_map()` draws static treatment/exposure/state/connectivity maps
  or returns joined sf; support maps accept researcher-supplied named values.
- New synthetic geospatial tests and opt-in ULEZ station 3-km W check.
- This package has NOT been executed in R by the assistant's environment.
  User validation via testthat and R CMD check is necessary before homologation.
- Spatial networks, interactive plotting and identifying support remain later gates.

# spdid 0.1.0.9005 — Gate I2-01 validation patch (2026-12-07)

- Use `utils::head()` explicitly in both `add_exposure()` error paths;
  resolves the R CMD check NOTE about an undeclared function.
- No changes to matrix construction, exposure calculations, or estimands.
- User validation of v0.1.0.9004: 72 passing expectations,
  0 failures, 0 warnings, 1 skipped external ULEZ test;
  R CMD check: 0 errors, 0 warnings, 1 NOTE (addressed here).
- v0.1.0.9005 requires renewed execution of tests and R CMD check.

# spdid 0.1.0.9004 — Gate I2-01 candidate (2026-12-07)

- Homologated I1: 43 successful tests and clean R CMD check on R 4.5.1.
- Public `exposure_map()` imports known fixed W; preserves original and
  normalized matrices; sparse row scaling preserves zero rows.
- Public `add_exposure()` computes known S, E and four exposure states
  with explicit ID joins and no silent zero-treatment imputations.
- Optional `source_treatment` provides a complete treatment calendar when
  source nodes lack outcome observations in an unbalanced panel.
- Added independent synthetic regression tests for sparse matrices,
  rectangular mappings, row normalization, ID ordering, isolation,
  four states, missing calendar entries, and replacement policy.
- Geographic mapping and cartography remain Gate I2-02, not silently activated.
