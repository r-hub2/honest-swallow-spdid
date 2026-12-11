# ARCHIVED historical I6.05 procedure — not a spdid 0.1.1 release check

**Status:** historical development-only procedure pinned to `0.1.0.9012`.
The private paths in the preserved instructions below are archival examples,
not supported defaults or installation instructions. **Do not run this script
on the installed 0.1.1 package.** Use `README_I7_WORKFLOWS.md` for the portable
current workflow and `G6_02_RELEASE_READINESS.md` for the distribution gate.
External ULEZ datasets must be provided with appropriate access rights.

---

# I6 - Static ULEZ validation (external benchmark, read-only)

**Version:** `spdid 0.1.0.9012` candidate; no I6 approval is presumed.
**Scientific benchmark:** Chagas (2026), JRS DOI 10.1111/jors.70105.
**Canonical repository:** `G:/Meu Drive/Trabalhos academicos/spdid_reproducao_ULEZ_JRS`.

Run **only after** testthat and R CMD check. The audit script is bundled under
`inst/validation/` but may also be downloaded separately. For Windows use:

```r
Sys.setenv(SPDID_ULEZ_DATA_DIR = paste0(
 "G:/Meu Drive/Trabalhos academicos/",
 "spdid_reproducao_ULEZ_JRS/data/processed/london_ulez_air"))
pacote <- "G:/Meu Drive/Trabalhos academicos/spdid"
pkgload::load_all(pacote, reset = TRUE)
stopifnot(as.character(packageVersion("spdid")) == "0.1.0.9012")
testthat::test_local(pacote)
check <- rcmdcheck::rcmdcheck(pacote, args = "--no-manual", error_on = "never")
stopifnot(!length(check$errors), !length(check$warnings), !length(check$notes))
source(file.choose(), encoding = "UTF-8") # select I6_05_..._v01.R
```

## Scope and decision boundaries

- **I6.01:** inventory the original 18 tables + 6 figures without requiring
  replication of all outputs. The policy-implementation protocol table is
  inventoried as a narrative artifact, not semantically regenerated.
- **I6.02:** three benchmark static models: coefficient/SE/p (log points),
  exact percent transform, delta SE, significance stars, within-R2, BIC,
  N, joint-covariance Wald, and rendered LaTeX rows of the canonical table.
- **I6.03:** only the 3-km row of the 3-mapping support table; FE-only
  residual correlations/VIF from the published table; full-FWL I3 N_eff
  reported SEPARATELY and never compared as FE-only quantities.
- **I6.04:** station future-cell grouping (27/18/17/67), independent event-time
  means and sample sizes versus the canonical RDS; benchmark effect plot,
  pretrends and faceted supplement. No pixel-exact comparison is claimed.
- **I6.05:** integrated read-only audit of the static JRS benchmark,
  with prespecified numerical tolerances, a provenance manifest,
  discrepancy tables, and an explicit I6 OPEN decision upon failure.
- **Excluded:** comparison across alternative spatial matrices, across-matrix
  figure, dynamic effects, spatial HAC, bootstrap, policy aggregation.

The audit reports `I6_05_CHECKS.csv`, `I6_05_MANIFESTO.csv`, R environment,
MD5 of referenced canonical sources and discrepancy tables. Numerical checks:
S <=1e-12; coefficients/SE/p/within-R2/BIC/Wald <=1e-8; event means <=1e-10.
Discrete counts and printed LaTeX rows must be exact. Failure means **I6 OPEN**;
fixes must be documented and must not alter original JRS files.

The audit writes outputs only to:
`G:/Meu Drive/Trabalhos academicos/spdid_auditorias/I6_20261207_v01`

No JRS scripts are sourced or executed; their RDS/TEX/CSV are read-only.
