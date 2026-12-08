# Gate I7 — static reproducible workflows (source distribution)

This release candidate deliberately supplies **standalone R workflows** instead
of a formal `knitr`/LaTeX vignette. This avoids adding document-builder
packages or a PDF toolchain as mandatory test dependencies while preserving
explicitly runnable examples. Conversion to a standard R-package vignette is
a separately documented post-gate publication decision.

Both files define functions **only** when sourced; no code runs on package
load or on `source()`. They do not modify any original JRS input.

## A. Fully synthetic example (no external files)

```r
pacote <- "G:/Meu Drive/Trabalhos academicos/spdid"
pkgload::load_all(pacote, reset = TRUE)
source(file.path(pacote, "inst/validation/I7_02_SYNTHETIC_WORKFLOW.R"),
       encoding = "UTF-8")
syn <- spdid_i7_synthetic_workflow()
print(syn$coefficient_table)
print(syn$wald)
print(syn$conditional_effects)
print(syn$support$effective$summary)
```

The example uses a fixed directed 12-node network, staggered own treatment,
a numeric control, unit/time effects, and a known deterministic response. It
verifies the core API but is **not** independent scientific identification.

## B. London ULEZ static demonstration (external data required)

```r
pacote <- "G:/Meu Drive/Trabalhos academicos/spdid"
raiz_ulez <- paste0("G:/Meu Drive/Trabalhos academicos/",
  "spdid_reproducao_ULEZ_JRS/data/processed/london_ulez_air")
Sys.setenv(SPDID_ULEZ_DATA_DIR = raiz_ulez)
pkgload::load_all(pacote, reset = TRUE)
source(file.path(pacote,
  "inst/validation/I7_03_WORKFLOW_ULEZ_ESTATICA.R"),
  encoding = "UTF-8")
res <- spdid_i7_ulez_workflow()
stopifnot(isTRUE(res$approved))
print(res$diagnostics)
print(res$coefficients)
print(res$wald)
```

If `SPDID_ULEZ_DATA_DIR` is unset, the ULEZ workflow explicitly returns
`status="SKIPPED_EXTERNAL_DATA"` and does not access data. An **incomplete**
external repository is an error, not a silent skip. The supplied path must
end at `data/processed/london_ulez_air` in a replica with `data/derived`.

The workflow reconstructs the treatment calendar from the assignment file,
imports the single predeclared 3-km matrix, computes `S = W D`, and estimates
all three fixed-effect models with station-cluster inference. It exports a
separate independent result manifest under `spdid_auditorias` by default.
It never sources original JRS scripts and refuses to write outputs into the
original replication root. I6.05, pinned to the **0.1.0.9012** baseline,
remains the empirical acceptance oracle and is **not rerun** by the I7 script.

### Scope of comparison

This I7 demonstration checks sample size, observations, the benchmark W
exposure, cell support and model sample preservation. It does not claim a
new 23/23 I6 audit, plot-pixel equality, alternative mapping identification,
dynamic estimation, or spatial HAC/Conley inference.

Files must stay outside the published software source distribution unless
permissions for third-party ULEZ data have been reviewed. This package only
ships **code** and an input inventory, not the input datasets.
