# Gate I7: documentation, frozen-code invariants and standalone workflows.
# No original JRS source, raw ULEZ data or internet access is required.

test_that("all I1-I6 modules, tests, NAMESPACE and Rd remain unchanged", {
  p <- system.file("validation", "I7_FROZEN_CODE_HASHES.csv",
                   package = "spdid", mustWork = TRUE)
  manifest <- utils::read.csv(p, stringsAsFactors = FALSE)
  expect_true(all(c("relative_path", "md5_baseline",
                    "sha256_baseline") %in% names(manifest)))
  expect_true(nrow(manifest) >= 35L)
  roots <- c(file.path(dirname(p), "..", ".."),
             file.path(getwd(), "..", ".."),
             file.path(getwd(), "..", "..", ".."))
  sources <- roots[vapply(roots, function(z)
    file.exists(file.path(z, "R", "exposure-design.R")) &&
    file.exists(file.path(z, "DESCRIPTION")), logical(1))]
  if (length(sources)) {
    path <- file.path(sources[1L], manifest$relative_path)
    expect_true(all(file.exists(path)))
    expect_identical(unname(tools::md5sum(path)),
                     unname(manifest$md5_baseline))
  } else {
    # R CMD check installs compiled/lazyload R code without source .R files;
    # the external I7.05 audit always enforces source-tree hashes.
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
