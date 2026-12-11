# G6.02 — spdid 0.1.1 private release-candidate readiness

**Scope:** private documentary successor of the validated G4.01 candidate,
11 December 2026. Not a publication authorization and not a certificate of
CRAN acceptance. The original G4/G5 source ZIP, built tarball, test logs and
frozen 0.1.0 baseline stay unchanged.

## What is proved and what is not

- **G5 on source G4.01:** full testthat suite 0 FAIL and 2 SKIP (external ULEZ),
  G2 FWL QA 14/14, G3 contrast QA 10/10, independent QR 10/10,
  v0.1.0 historical parity 122/122, controlled benchmarks 5/5, and
  local `R CMD check --as-cran` 0 ERROR / 0 WARNING / 2 NOTE
  (`New submission`, `unable to verify current time`), on Windows 11 R 4.5.1.
- **G6.02:** only documentation, comments, manifests and their source tests
  have changed; after creating this successor, the G5 PASS status is
  historical evidence only, **not a substitute for checks on G6.02 bytes**.
- No full Linux/macOS 0.1.1 run or empirical ULEZ/LAQN validation is claimed.
  A process-lifetime peak working set is not a backend-specific RAM saving.

## Portable source validation, run from an independent checkout

The following commands illustrate the workflow; provide the path to the
**extracted G6.02 source** rather than a personal path. The validated source
ZIP and its SHA-256 are recorded in the G6.02 project manifest.

```r
pkg_dir <- normalizePath("/path/to/extracted/spdid", mustWork = TRUE)
stopifnot(file.exists(file.path(pkg_dir, "DESCRIPTION")))
stopifnot(identical(unname(read.dcf(file.path(pkg_dir, "DESCRIPTION"),
                                    fields = "Version")), "0.1.1"))
stopifnot(requireNamespace("testthat", quietly = TRUE))
# In a clean R session:
# testthat::test_local(pkg_dir, reporter = "summary")
```

Check every test failure, warning and skip; do not count absent external
ULEZ inputs as passes. For a distribution tarball use the official R CMD
commands from the terminal with a clean temporary library:

```
R CMD build /path/to/extracted/spdid
R CMD check --as-cran spdid_0.1.1.tar.gz
```

Review `00check.log`, generated HTML/PDF help, installed namespace/S3
registration, and the checksum of the **built tarball**. Prefer an independent
Linux/R-devel check and macOS check **of that exact final tarball**.
The `License: GPL-3` declaration in DESCRIPTION is valid without a physical
LICENSE file. Do not alter the library, defaults or estimators to silence an
environmental NOTE. External ULEZ data are not included; specify the data
folder by `SPDID_ULEZ_DATA_DIR` only when rights permit.

## Release decision and external gate

The 0.1.0 CRAN submission was awaiting manual inspection at the last
verified status (11 December 2026); status must be rechecked before any
subsequent submission. **No 0.1.1 CRAN submission while 0.1.0 is pending.**
GitHub push/tag/release and any CRAN submission require separate explicit
authorization. A published GitHub tag, a CRAN submission and CRAN acceptance
are distinct events. No JSS manuscript edits are part of G6.02.

**Historical-only scripts:** I6.05 (0.1.0.9012), I7.05 (0.1.0.9013) and
I7.06 (0.1.0), with former machine paths and fixed version requirements.
They are archived for reproducibility and **not** runnable acceptance gates
for version 0.1.1.
