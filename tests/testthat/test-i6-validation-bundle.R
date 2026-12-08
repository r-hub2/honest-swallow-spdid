test_that("I6 bundle preserves an explicit and parseable audit", {
  p <- system.file("validation",
    "I6_05_AUDITAR_REPRODUCAO_ESTATICA_ULEZ_JRS_v01.R",
    package = "spdid", mustWork = TRUE)
  expect_true(file.exists(p))
  expect_silent(parse(file = p, encoding = "UTF-8"))
  txt <- readLines(p, warn = FALSE, encoding = "UTF-8")
  expect_true(any(grepl("bench_0_3km", txt, fixed = TRUE)))
  expect_true(any(grepl("I6_05_CHECKS.csv", txt, fixed = TRUE)))
  expect_true(any(grepl("canonical$event_means", txt, fixed = TRUE)))
  expect_true(any(grepl("FE-ONLY", txt, fixed = TRUE)))
  expect_true(any(grepl("TOL <- list", txt, fixed = TRUE)))
  expect_true(any(grepl("source(file.choose()", txt, fixed = TRUE)) == FALSE)
})

test_that("I6 audit documentation is self-contained and uses external inputs", {
  p <- system.file("validation", "README_I6_STATIC_ULEZ.md",
                   package = "spdid", mustWork = TRUE)
  expect_true(file.exists(p))
  doc <- paste(readLines(p, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  expect_true(grepl("I6.01", doc, fixed = TRUE))
  expect_true(grepl("I6.05", doc, fixed = TRUE))
  expect_true(grepl("read-only", doc, fixed = TRUE))
  expect_true(grepl("I6 OPEN", doc, fixed = TRUE))
})
