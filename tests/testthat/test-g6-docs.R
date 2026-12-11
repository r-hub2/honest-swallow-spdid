# G6.02: documentary successor gate, without estimator/API modifications.
# The gate's hash layer is validated by test-i7-release.R under test_local().

test_that("G6.02 includes current portable release instructions", {
  guide <- system.file("validation", "G6_02_RELEASE_READINESS.md",
                       package = "spdid", mustWork = TRUE)
  text <- paste(readLines(guide, warn = FALSE, encoding = "UTF-8"),
                collapse = "\n")
  expect_match(text, "0.1.1", fixed = TRUE)
  expect_match(text, "R CMD check --as-cran", fixed = TRUE)
  expect_match(text, "No 0.1.1 CRAN submission while 0.1.0 is pending",
               fixed = TRUE)
  workflow <- system.file("validation", "README_I7_WORKFLOWS.md",
                          package = "spdid", mustWork = TRUE)
  w <- paste(readLines(workflow, warn = FALSE, encoding = "UTF-8"),
             collapse = "\n")
  expect_match(w, "system.file", fixed = TRUE)
  expect_match(w, "SPDID_ULEZ_DATA_DIR", fixed = TRUE)
  expect_false(grepl("G:/Meu Drive", w, fixed = TRUE))
})

test_that("G6.02 preserved baseline API and legacy checks are marked historical", {
  expect_identical(eval(formals(spdid::diagnose_support)$backend),
                   c("dense", "scalable", "auto"))
  expect_identical(formals(spdid::exposure_effects)$include_delta_D, FALSE)
  for (x in c("I7_05_RELEASE_AUDIT_v01.R",
              "I7_06_PUBLICATION_READINESS_v01.R")) {
    p <- system.file("validation", x, package = "spdid", mustWork = TRUE)
    first <- readLines(p, n = 1L, warn = FALSE)
    expect_match(first, "LEGACY ONLY", fixed = TRUE)
    expect_silent(parse(file = p, encoding = "UTF-8"))
  }
})
