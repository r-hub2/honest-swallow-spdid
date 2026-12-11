# LEGACY ONLY: pinned to spdid 0.1.0; not a 0.1.1 release gate.
# Retained verbatim below for historical provenance; do not invoke on 0.1.1.
# I7.06: verify release metadata + locked core. Does NOT create/publish a repo.
spdid_i7_publication_readiness <- function(
    package_dir = "G:/Meu Drive/Trabalhos academicos/spdid",
    run_tests = TRUE, run_check = TRUE) {
  package_dir <- normalizePath(package_dir, mustWork = TRUE)
  d <- read.dcf(file.path(package_dir, "DESCRIPTION"))
  get <- function(k) if (k %in% colnames(d)) unname(d[1L,k]) else NA_character_
  checks <- c(
    version = identical(get("Version"), "0.1.0"),
    license = identical(get("License"), "GPL-3"),
    maintainer = grepl("achagas@usp.br", get("Authors@R"), fixed = TRUE),
    url = identical(get("URL"), "https://github.com/a-chagas/spdid"),
    bugreports = identical(get("BugReports"), "https://github.com/a-chagas/spdid/issues"),
    license_text = file.exists(file.path(package_dir,"LICENSE")),
    citation = file.exists(file.path(package_dir,"inst","CITATION"))
  )
  f <- utils::read.csv(file.path(package_dir,"inst/validation/I7_FROZEN_CODE_HASHES.csv"),
                       stringsAsFactors = FALSE)
  paths <- file.path(package_dir, f$relative_path)
  checks <- c(checks, frozen_core = all(file.exists(paths)) &&
    identical(unname(tools::md5sum(paths)), unname(f$md5_baseline)))
  forbidden <- c("laqn_full_monthly_no2_2016_2024.csv", "static_results.rds",
    "static_W_matrices.rds", "analysis_panel_full_with_exposures.csv")
  checks <- c(checks, no_external_ulez = !any(basename(list.files(package_dir,
    recursive = TRUE, all.files = TRUE)) %in% forbidden))
  if (run_tests) {
    stopifnot(requireNamespace("testthat", quietly = TRUE))
    err <- tryCatch({ testthat::test_local(package_dir); NULL }, error = identity)
    checks <- c(checks, testthat = is.null(err))
    if (!is.null(err)) message("testthat error: ", conditionMessage(err))
  }
  if (run_check) {
    stopifnot(requireNamespace("rcmdcheck", quietly = TRUE))
    res <- tryCatch(rcmdcheck::rcmdcheck(package_dir,
      args = "--as-cran", error_on = "never"), error = identity)
    checks <- c(checks, rcmdcheck = !inherits(res, "error") &&
      length(res$errors) == 0L && length(res$warnings) == 0L &&
      length(res$notes) == 0L)
    if (inherits(res,"error")) message("R CMD check error: ",conditionMessage(res))
  }
  print(data.frame(check = names(checks), passed = unname(checks)), row.names = FALSE)
  passed <- all(checks)
  cat("[I7.06] ", if (passed) "TECHNICAL_PASS" else "REVIEW_REQUIRED", "\n", sep="")
  invisible(list(technical_pass = passed, checks = checks,
    public_repo_verified = FALSE))
}
