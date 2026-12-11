# Gate I7: documentation, frozen-code invariants and standalone workflows.
# No original JRS source, raw ULEZ data or internet access is required.

test_that("G3 successor source preserves frozen 0.1.0 except declared changes", {
  # The baseline 0.1.0 manifest is immutable and still checks all 36 core paths.
  p <- system.file("validation", "I7_FROZEN_CODE_HASHES.csv",
                   package = "spdid", mustWork = TRUE)
  manifest <- utils::read.csv(p, stringsAsFactors = FALSE)
  expect_true(all(c("relative_path", "md5_baseline", "sha256_baseline") %in%
                  names(manifest)))
  expect_equal(nrow(manifest), 36L)
  expect_identical(unname(tools::md5sum(p)),
                   "5e2fbf0184a4d125c9f5fe5e9dc531ca")

  d <- system.file("validation", "G3_01_AUTHORIZED_DIFFS_011_v01.csv",
                   package = "spdid", mustWork = TRUE)
  changes <- utils::read.csv(d, stringsAsFactors = FALSE)
  expect_true(all(c("relative_path", "status", "md5_010",
                    "md5_011", "sha256_011") %in% names(changes)))
  modified <- c("DESCRIPTION", "NEWS.md", "R/diagnose-support.R",
                "R/exposure-inference.R", "man/diagnose_support.Rd",
                "man/exposure_effects.Rd", "tests/testthat/test-i7-release.R")
  added <- c("R/fwl-scalable.R",
             "inst/validation/G2_04_AUTHORIZED_DIFFS_011_v02.csv",
             "inst/validation/G2_04_QA_integrado.R",
             "inst/validation/G3_01_QA_contrast_independent.R",
             "tests/testthat/test-g2-scalable.R",
             "tests/testthat/test-g3-delta-D.R")
  expect_equal(nrow(changes), length(modified) + length(added))
  expect_equal(anyDuplicated(changes$relative_path), 0L)
  expect_setequal(changes$relative_path, c(modified, added))
  expect_setequal(changes$relative_path[changes$status == "MODIFIED"], modified)
  expect_setequal(changes$relative_path[changes$status == "NEW"], added)
  frozen_modified <- intersect(modified, manifest$relative_path)
  expect_identical(
    manifest$md5_baseline[match(frozen_modified, manifest$relative_path)],
    changes$md5_010[match(frozen_modified, changes$relative_path)])
  expect_true(all(nzchar(changes$md5_011) & nzchar(changes$sha256_011)))
  expect_true(all(nzchar(changes$md5_010[changes$status == "MODIFIED"])))
  expect_true(all(is.na(changes$md5_010[changes$status == "NEW"]) |
                    changes$md5_010[changes$status == "NEW"] == ""))

  roots <- c(file.path(dirname(p), "..", ".."),
             file.path(getwd(), "..", ".."),
             file.path(getwd(), "..", "..", ".."))
  sources <- roots[vapply(roots, function(z)
    file.exists(file.path(z, "R", "exposure-design.R")) &&
      file.exists(file.path(z, "DESCRIPTION")), logical(1))]
  # Gate 4 may amend presentation/help and selected user-facing messages.
  # Gate 3 manifest is a historic, immutable reference. Gate 4 changes are
  # recorded separately, never by rewriting prior expected hashes.
  g4_p <- system.file("validation", "G4_01_AUTHORIZED_DIFFS_011_v01.csv",
                      package = "spdid", mustWork = TRUE)
  g4 <- utils::read.csv(g4_p, stringsAsFactors = FALSE)
  expect_true(all(c("relative_path", "status", "md5_g3", "md5_g4",
                    "sha256_g4") %in% names(g4)))
  expect_equal(anyDuplicated(g4$relative_path), 0L)
  g4_added <- c("README.md", "tests/testthat/test-g4-api-contracts.R")
  g4_changed <- c(
    "DESCRIPTION", "NEWS.md", "R/add-exposure.R",
    "R/estimate-exposure.R", "R/exposure-inference.R",
    "R/exposure-map-class.R", "R/exposure-map.R",
    "R/internal-classes.R", "R/plot-exposure-map.R",
    "man/diagnose_support.Rd", "man/estimate_exposure.Rd",
    "man/exposure_effects.Rd", "man/exposure_inference.Rd",
    "man/exposure_tests.Rd", "man/plot_exposure_map.Rd",
    "man/spdid-package.Rd", "man/validate_exposure_map.Rd",
    "inst/validation/I7_RELEASE_BLOCKERS.md",
    "inst/validation/README_I7_WORKFLOWS.md",
    "vignettes/spdid-static-workflow.Rmd",
    "inst/doc/spdid-static-workflow.Rmd",
    "tests/testthat/test-i7-release.R")
  expect_setequal(g4$relative_path[g4$status == "NEW"], g4_added)
  expect_setequal(g4$relative_path[g4$status == "MODIFIED"], g4_changed)
  expect_setequal(g4$relative_path, c(g4_added, g4_changed))
  expect_true(all(nzchar(g4$md5_g4) & nzchar(g4$sha256_g4)))
  expect_true(all(nzchar(g4$md5_g3[g4$status == "MODIFIED"])))
  expect_true(all(is.na(g4$md5_g3[g4$status == "NEW"]) |
                    g4$md5_g3[g4$status == "NEW"] == ""))
  # A changed G3 path must link to the exact prior, validated G3 hash.
  both <- intersect(changes$relative_path, g4_changed)
  expect_identical(unname(g4$md5_g3[match(both, g4$relative_path)]),
                   unname(changes$md5_011[match(both, changes$relative_path)]))

  # Gate 6 is a documentary successor; historical manifests stay immutable.
  g6_p <- system.file("validation", "G6_02_AUTHORIZED_DIFFS_011_v01.csv",
                      package = "spdid", mustWork = TRUE)
  g6 <- utils::read.csv(g6_p, stringsAsFactors = FALSE)
  expect_true(all(c("relative_path", "status", "md5_g4", "md5_g6",
                    "sha256_g6") %in% names(g6)))
  expect_equal(anyDuplicated(g6$relative_path), 0L)
  g6_added <- c("inst/validation/G6_02_RELEASE_READINESS.md",
                "tests/testthat/test-g6-docs.R")
  g6_changed <- c(
    "README.md", "NEWS.md", "NAMESPACE", "man/exposure_design.Rd",
    "vignettes/spdid-static-workflow.Rmd",
    "inst/doc/spdid-static-workflow.Rmd",
    "inst/validation/README_I6_STATIC_ULEZ.md",
    "inst/validation/README_I7_WORKFLOWS.md",
    "inst/validation/I7_RELEASE_BLOCKERS.md",
    "inst/validation/I7_05_RELEASE_AUDIT_v01.R",
    "inst/validation/I7_06_PUBLICATION_READINESS_v01.R",
    "tests/testthat/test-i7-release.R")
  expect_setequal(g6$relative_path[g6$status == "NEW"], g6_added)
  expect_setequal(g6$relative_path[g6$status == "MODIFIED"], g6_changed)
  expect_true(all(nzchar(g6$md5_g6) & nzchar(g6$sha256_g6)))
  expect_true(all(nzchar(g6$md5_g4[g6$status == "MODIFIED"])))
  expect_true(all(is.na(g6$md5_g4[g6$status == "NEW"]) |
                    g6$md5_g4[g6$status == "NEW"] == ""))
  changed_g4_g6 <- intersect(g4$relative_path, g6_changed)
  expect_identical(unname(g6$md5_g4[match(changed_g4_g6, g6$relative_path)]),
                   unname(g4$md5_g4[match(changed_g4_g6, g4$relative_path)]))

  if (length(sources)) {
    root <- sources[1L]
    unmodified <- !manifest$relative_path %in%
      union(union(modified, g4_changed), g6_changed)
    frozen_paths <- file.path(root, manifest$relative_path[unmodified])
    frozen_hashes <- manifest$md5_baseline[unmodified]
    expect_true(all(file.exists(frozen_paths)))
    expect_identical(unname(tools::md5sum(frozen_paths)),
                     unname(frozen_hashes))
    g3_untouched <- !changes$relative_path %in% union(g4_changed, g6_changed)
    approved_paths <- file.path(root, changes$relative_path[g3_untouched])
    expect_true(all(file.exists(approved_paths)))
    expect_identical(unname(tools::md5sum(approved_paths)),
                     unname(changes$md5_011[g3_untouched]))
    g4_untouched <- !g4$relative_path %in% g6_changed
    g4_paths <- file.path(root, g4$relative_path[g4_untouched])
    expect_true(all(file.exists(g4_paths)))
    expect_identical(unname(tools::md5sum(g4_paths)),
                     unname(g4$md5_g4[g4_untouched]))
    g6_paths <- file.path(root, g6$relative_path)
    expect_true(all(file.exists(g6_paths)))
    expect_identical(unname(tools::md5sum(g6_paths)), unname(g6$md5_g6))
  } else {
    # Installed packages omit source-only files such as README.md; source
    # integrity is required under test_local() before any release.
    expect_true(all(nzchar(manifest$md5_baseline)))
  }
})

test_that("release candidate declares approved metadata and publication gate", {
  p <- system.file("validation", "I7_RELEASE_BLOCKERS.md",
                   package = "spdid", mustWork = TRUE)
  txt <- paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_true(grepl("GPL-3", txt, fixed = TRUE))
  expect_true(grepl("achagas@usp.br", txt, fixed = TRUE))
  expect_true(grepl("repository", txt, fixed = TRUE))
  expect_true(grepl("PENDING", txt, fixed = TRUE))
  r <- system.file("validation", "README_I7_WORKFLOWS.md",
                   package = "spdid", mustWork = TRUE)
  expect_true(file.exists(r))
  expect_true(file.exists(system.file("validation",
    "I7_ATTRIBUTION_AND_PROVENANCE.md", package = "spdid")))
})

test_that("I7 standalone workflows are parseable and do not run on source", {
  env <- new.env(parent = baseenv())
  for (nm in c("I7_02_SYNTHETIC_WORKFLOW.R",
               "I7_03_WORKFLOW_ULEZ_ESTATICA.R")) {
    p <- system.file("validation", nm, package = "spdid", mustWork = TRUE)
    expect_silent(parse(file = p, encoding = "UTF-8"))
    expect_silent(sys.source(p, envir = env, keep.source = FALSE))
  }
  expect_true(is.function(env$spdid_i7_synthetic_workflow))
  expect_true(is.function(env$spdid_i7_ulez_workflow))
  expect_message({
    x <- env$spdid_i7_ulez_workflow(data_dir = "", write_files = FALSE)
    expect_identical(x$status, "SKIPPED_EXTERNAL_DATA")
  }, "SKIPPED")
})

test_that("I7 synthetic estimation reproduces known conditional coefficients", {
  skip_if_not_installed("fixest")
  env <- new.env(parent = baseenv())
  p <- system.file("validation", "I7_02_SYNTHETIC_WORKFLOW.R",
                   package = "spdid", mustWork = TRUE)
  sys.source(p, envir = env, keep.source = FALSE)
  ans <- env$spdid_i7_synthetic_workflow()
  expect_true(inherits(ans$fit, "exposure_fit"))
  expect_equal(ans$fit$estimation$nobs, 96L)
  tab <- ans$coefficient_table
  b <- stats::setNames(tab$estimate, tab$term)
  expect_equal(unname(b[c("D", "DS", "US", "x")]),
               c(2, 3, -4, 0.7), tolerance = 1e-7)
  expect_equal(nrow(ans$wald), 1L)
  expect_equal(nrow(ans$conditional_effects), 4L)
})
