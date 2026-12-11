# Gate 4 — source-level API invariants, documentation and legacy S3 methods.
# No estimator re-fit, sample selection or new statistical estimand.

test_that("G4 retains opt-in contrast and the legacy FWL default", {
  expect_identical(formals(spdid::exposure_effects)$include_delta_D, FALSE)
  expect_identical(formals(spdid::exposure_effects)$support_radius, 0)
  expect_identical(eval(formals(spdid::diagnose_support)$backend),
                   c("dense", "scalable", "auto"))
  expect_identical(formals(spdid::diagnose_support)$max_dense_bytes,
                   quote(512 * 1024^2))
})

test_that("G4 retains historical structural S3 print methods", {
  ns <- asNamespace("spdid")
  for (type in c("exposure_aggregate", "exposure_stress")) {
    expect_true(exists(paste0("print.", type), envir = ns,
                       inherits = FALSE))
    expect_true(is.function(get(paste0("print.", type), envir = ns)))
  }
})

test_that("G4 documentation is present and labeled as unreleased", {
  v <- system.file("validation", "I7_RELEASE_BLOCKERS.md",
                   package = "spdid", mustWork = TRUE)
  txt <- paste(readLines(v, warn = FALSE), collapse = "\n")
  expect_match(txt, "PENDING", fixed = TRUE)
  g4_manifest <- system.file("validation",
                  "G4_01_AUTHORIZED_DIFFS_011_v01.csv",
                  package = "spdid", mustWork = TRUE)
  expect_true(file.exists(g4_manifest))
})
