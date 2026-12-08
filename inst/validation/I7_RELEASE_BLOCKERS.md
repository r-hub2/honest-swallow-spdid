# Release and submission status (2026-12-07)

- **APPROVED:** license GPL-3, maintainer Andre Luis Squarize Chagas
  (`achagas@usp.br`), GitHub repository <https://github.com/a-chagas/spdid>.
- **VERIFIED FROM USER LOG:** development `0.1.0.9014` passed 317 testthat
  expectations and R CMD check `--no-manual` 0/0/0 (Windows R 4.5.1).
  GitHub `main` was pushed at commit `85c2320`.
- **PENDING:** independent testing of the stable source `0.1.0`, including
  rebuilt vignettes and `R CMD check --as-cran`, preferably on R-devel,
  and supplementary Windows/Linux/macOS checks.
- **PENDING:** GitHub tag/release `v0.1.0`; no tag was created in this kit.
- **PENDING:** CRAN submission, maintainer email confirmation, CRAN acceptance.
- **PENDING:** R Journal article: this journal requires CRAN/Bioconductor
  availability and evidence of package maturity and comparative software value.
- **DATA:** original JRS/ULEZ data remain external and may not be bundled
  without a separate data-license review.
- **GOVERNANCE:** the I1–I6 core is frozen. Historical I7.05 scripts are
  pinned to development versions; do not reuse them as stable-release checks.
