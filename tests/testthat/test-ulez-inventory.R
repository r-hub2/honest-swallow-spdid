test_that("ULEZ manifest names the canonical five public input files", {
  file <- system.file("validation", "ulez_inputs.csv", package = "spdid")
  expect_true(nzchar(file))
  inv <- utils::read.csv(file, stringsAsFactors = FALSE)
  expect_equal(nrow(inv), 5L)
  expect_true(all(c("filename", "role", "stage") %in% names(inv)))
  expect_true(all(c("laqn_full_monthly_no2_2016_2024.csv",
                    "laqn_station_ulez_assignment.csv",
                    "ulez_2019.gpkg", "ulez_2021.gpkg", "ulez_2023.gpkg") %in% inv$filename))
})

test_that("canonical ULEZ panel conforms to documented dimensions if data are supplied", {
  root <- Sys.getenv("SPDID_ULEZ_DATA_DIR", unset = "")
  skip_if(root == "", "Set SPDID_ULEZ_DATA_DIR to run external-data checks")
  f <- file.path(root, "laqn_full_monthly_no2_2016_2024.csv")
  skip_if(!file.exists(f), "ULEZ panel not mounted")
  d <- utils::read.csv(f, stringsAsFactors = FALSE)
  names(d) <- tolower(names(d))
  expect_true(all(c("code", "month", "no2") %in% names(d)))
  expect_equal(nrow(d), 10138L)
  expect_equal(length(unique(d$code)), 129L)
  expect_equal(length(unique(d$month)), 108L)
  expect_false(anyNA(d$code))
  expect_false(anyDuplicated(d[c("code", "month")]) > 0)
})
