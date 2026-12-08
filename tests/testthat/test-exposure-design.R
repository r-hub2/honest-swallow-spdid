test_that("a valid panel is retained without modification", {
  d <- data.frame(code = rep(c("A", "B"), each = 3),
                  month = rep(as.Date(c("2020-01-01", "2020-02-01", "2020-03-01")), 2),
                  treated = c(0, 1, 1, 0, 0, 0), stringsAsFactors = FALSE)
  orig <- d
  x <- exposure_design(d, "code", "month", "treated")
  expect_s3_class(x, "exposure_design")
  expect_identical(x$data, orig)
  expect_identical(d, orig)
  expect_true(validate_exposure_design(x))
  expect_null(x$exposure)
  expect_null(x$fields$first_treat)
  expect_identical(summary(x)$n_units, 2L)
})

test_that("unbalanced panels and gaps are accepted", {
  d <- data.frame(id = c("A", "A", "B"), year = c(2000, 2004, 2001), D = c(0, 1, 0))
  expect_s3_class(exposure_design(d, "id", "year", "D"), "exposure_design")
})

test_that("duplicate unit period is refused", {
  d <- data.frame(id = c("A", "A"), year = c(2020, 2020), D = c(0, 1))
  expect_error(exposure_design(d, "id", "year", "D"), "Duplicate unit-period")
})

test_that("missing, nonbinary or invalid values are refused", {
  d <- data.frame(id = c("A", "A"), year = c(2020, 2021), D = c(0, 2))
  expect_error(exposure_design(d, "id", "year", "D"), "binary")
  d$D <- c(0, NA)
  expect_error(exposure_design(d, "id", "year", "D"), "binary")
  d$D <- c(0, 1)
  d$year <- c("2020", "2021")
  expect_error(exposure_design(d, "id", "year", "D"), "convert character dates")
})

test_that("absorbing and reversible treatment are distinguished", {
  d <- data.frame(id = rep("A", 3), year = 2020:2022, D = c(0, 1, 0))
  expect_error(exposure_design(d, "id", "year", "D"), "cannot switch")
  expect_s3_class(exposure_design(d, "id", "year", "D", treatment_path = "reversible"),
                  "exposure_design")
})

test_that("assignment-unit contradictions are detected", {
  d <- data.frame(station = c("A", "B"), authority = c("Z", "Z"),
                  year = c(2021, 2021), D = c(0, 1))
  expect_error(exposure_design(d, "station", "year", "D", treatment_unit = "authority"),
               "Conflicting treatment")
})

test_that("first treatment metadata is checked without inventing never-treated status", {
  d <- data.frame(id = rep(c("A", "B"), each = 2),
                  year = rep(2020:2021, 2),
                  D = c(0, 1, 0, 0),
                  cohort = c(2021, 2021, NA, NA))
  x <- exposure_design(d, "id", "year", "D", first_treat = "cohort")
  expect_true(summary(x)$first_treat_available)
  d$cohort[1:2] <- 2022
  expect_error(exposure_design(d, "id", "year", "D", first_treat = "cohort"),
               "before the declared")
})


test_that("changing assignment crosswalks are retained, not silently rewritten", {
  d <- data.frame(station = c("A", "A"), authority = c("X", "Y"),
                  year = c(2020L, 2021L), D = c(0L, 0L))
  x <- exposure_design(d, "station", "year", "D", treatment_unit = "authority")
  expect_identical(x$data$authority, c("X", "Y"))
})
