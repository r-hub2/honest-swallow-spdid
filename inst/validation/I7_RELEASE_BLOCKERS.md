# ARCHIVED release blockers for I7/0.1.0 development (historical, not G6.02)

**0.1.1 current release procedure:** `G6_02_RELEASE_READINESS.md` is authoritative for the G6.02 documentary successor. The PENDING assertions below refer to the I7 development snapshot, not to the G5 technical validation already completed. Do not run I7.05/I7.06 on 0.1.1.

- **APPROVED:** license GPL-3, maintainer Andre Luis Squarize Chagas
  (`achagas@usp.br`), GitHub repository <https://github.com/a-chagas/spdid>.
- **VERIFIED FROM USER LOG:** development `0.1.0.9014` passed 317 testthat
  expectations and R CMD check `--no-manual` 0/0/0 (Windows R 4.5.1).
  GitHub `main` was pushed at commit `85c2320`.
- **PENDING FOR DISTRIBUTION:** independent testing of the stable source `0.1.0`, including
  rebuilt vignettes and `R CMD check --as-cran`, preferably on R-devel,
  and supplementary Windows/Linux/macOS checks.
- **PENDING/NOT REVALIDATED HERE:** GitHub tag/release `v0.1.0`; no tag was created in this kit.
- **PENDING/NOT REVALIDATED HERE:** CRAN submission state, maintainer email confirmation and CRAN acceptance. An earlier project note records submission of 0.1.0 on 2026-12-08, but this manifest does not independently verify its current CRAN status; submission and acceptance are different events.
- **PENDING:** R Journal article: this journal requires CRAN/Bioconductor
  availability and evidence of package maturity and comparative software value.
- **DATA:** original JRS/ULEZ data remain external and may not be bundled
  without a separate data-license review.
- **GOVERNANCE:** the I1–I6 core is frozen. Historical I7.05 scripts are
  pinned to development versions; do not reuse them as stable-release checks.
