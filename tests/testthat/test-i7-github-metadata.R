# Metadata checks for GitHub publication candidate. No network access required.
test_that("approved release metadata is internally consistent", {
  d <- utils::packageDescription("spdid")
  expect_identical(d$License, "GPL-3")
  expect_true(grepl("achagas@usp.br", d$`Authors@R`, fixed = TRUE))
  expect_identical(d$URL, "https://github.com/a-chagas/spdid")
  expect_identical(d$BugReports, "https://github.com/a-chagas/spdid/issues")
  ## The repository-root LICENSE is checked by I7_06 and excluded from R CMD build.
  ## Installed packages rely on the standard GPL-3 declaration in DESCRIPTION.
  expect_identical(d$License, "GPL-3")
  expect_true(file.exists(system.file("CITATION", package = "spdid")))
})
