test_that("public exposure_map preserves raw weights and normalizes known links", {
  ids <- c("A", "B", "C")
  w <- matrix(c(0, 2, 1,
                0, 0, 1,
                1, 0, 0), nrow = 3, byrow = TRUE,
              dimnames = list(ids, ids))
  original <- w
  m <- exposure_map(w, ids, ids, mechanism = "known transport ties",
                    justification = "Synthetic benchmark")
  expect_s3_class(m, "exposure_map")
  expect_identical(m$W_raw, original)
  expect_identical(w, original)
  expect_equal(as.numeric(rowSums(m$W)), rep(1, 3))
  expect_equal(as.numeric(m$W[1, ]), c(0, 2/3, 1/3))
  expect_true(validate_exposure_map(m))
})

test_that("sparse weights and isolated rows are preserved", {
  skip_if_not_installed("Matrix")
  ids <- c("A", "B", "C")
  w <- Matrix::sparseMatrix(i = c(1L, 3L), j = c(2L, 1L),
                            x = c(3, 5), dims = c(3L, 3L))
  m <- exposure_map(w, ids, ids, mechanism = "known links",
                    justification = "One isolated station")
  expect_s4_class(m$W, "sparseMatrix")
  expect_equal(as.numeric(Matrix::rowSums(m$W)), c(1, 0, 1))
  expect_identical(m$W_raw, w)
  expect_true(validate_exposure_map(m))
})

test_that("added exposure uses source IDs and retains input design", {
  ids <- c("A", "B", "C")
  w <- matrix(c(0, 2, 1,
                0, 0, 1,
                1, 0, 0), nrow = 3, byrow = TRUE,
              dimnames = list(ids, ids))
  m <- exposure_map(w, ids, ids, mechanism = "synthetic network",
                    justification = "Tests matrix-vector alignment")
  d <- data.frame(
    id = c("C", "A", "B", "B", "C", "A"),
    year = c(2021, 2020, 2021, 2020, 2020, 2021),
    D = c(1, 0, 1, 1, 0, 1)
  )
  original <- exposure_design(d, "id", "year", "D")
  built <- add_exposure(original, m)
  expect_null(original$exposure)
  expect_s3_class(built$exposure$states, "exposure_states")
  result <- built$exposure$states$data
  # Check identity irrespective of row ordering.
  i_A0 <- which(result$unit_id == "A" & result$period == 2020)
  i_A1 <- which(result$unit_id == "A" & result$period == 2021)
  i_B0 <- which(result$unit_id == "B" & result$period == 2020)
  i_C0 <- which(result$unit_id == "C" & result$period == 2020)
  expect_equal(result$S[i_A0], 2/3)
  expect_equal(result$S[i_A1], 1)
  expect_equal(result$S[i_B0], 0)
  expect_equal(result$S[i_C0], 0)
  expect_identical(result$state[i_A0], "01")
  expect_identical(result$state[i_A1], "11")
  expect_identical(result$state[i_B0], "10")
  expect_identical(result$state[i_C0], "00")
  expect_error(add_exposure(built, m), "already attached")
  expect_s3_class(add_exposure(built, m, replace = TRUE), "exposure_design")
})

test_that("rectangular exposure uses assignment-unit treatment IDs", {
  d <- data.frame(station = c("A", "B"), source = c("X", "Y"),
                  year = c(2020L, 2020L), D = c(1L, 0L))
  design <- exposure_design(d, "station", "year", "D", treatment_unit = "source")
  w <- matrix(c(0, 1, 1, 0), 2, byrow = TRUE,
              dimnames = list(c("A", "B"), c("X", "Y")))
  map <- exposure_map(w, c("A", "B"), c("X", "Y"),
                      mechanism = "supplier links", justification = "Rectangular matrix")
  out <- add_exposure(design, map)
  expect_equal(out$exposure$states$data$S, c(0, 1))
})

test_that("unknown source-period treatment is not silently coded zero", {
  d <- data.frame(station = c("A", "B", "A"),
                  year = c(2020, 2020, 2021), D = c(1, 0, 1))
  design <- exposure_design(d, "station", "year", "D")
  w <- matrix(c(0, 1, 1, 0), 2, byrow = TRUE)
  map <- exposure_map(w, c("A", "B"), c("A", "B"),
                      mechanism = "network", justification = "Missing B in 2021")
  expect_error(add_exposure(design, map), "Unknown treatment is not set to zero")
})

test_that("invalid self-links are rejected before normalization", {
  ids <- c("A", "B")
  w <- matrix(c(1, 1, 1, 0), 2)
  expect_error(exposure_map(w, ids, ids, mechanism = "links",
                            justification = "Invalid diagonal"), "Self-exposure")
})

test_that("custom positive threshold remains internally consistent", {
  d <- data.frame(id = c("A", "B"), t = c(2020, 2020), D = c(1, 0))
  design <- exposure_design(d, "id", "t", "D")
  w <- matrix(c(0, 0.2, 1, 0), 2, byrow = TRUE)
  map <- exposure_map(w, c("A", "B"), c("A", "B"),
                      mechanism = "weighted connections", normalization = "none",
                      justification = "Threshold test")
  out <- add_exposure(design, map, exposure_threshold = 0.5)
  expect_identical(out$exposure$states$data$E, c(0L, 1L))
  expect_identical(out$exposure$states$data$state, c("10", "01"))
})

test_that("separate source-treatment calendar supports unbalanced outcome panels", {
  d <- data.frame(id = c("A", "B", "A"),
                  year = c(2020, 2020, 2021), D = c(0, 1, 1))
  design <- exposure_design(d, "id", "year", "D")
  w <- matrix(c(0, 1, 1, 0), 2, byrow = TRUE)
  map <- exposure_map(w, c("A", "B"), c("A", "B"),
                      mechanism = "distance", justification = "Source calendar")
  calendar <- data.frame(source_id = rep(c("A", "B"), each = 2),
                         period = rep(2020:2021, 2), D = c(0, 1, 1, 1))
  out <- add_exposure(design, map, source_treatment = calendar)
  expect_equal(out$exposure$states$data$S, c(1, 0, 1))
  calendar$D[2] <- 0
  expect_error(add_exposure(design, map, source_treatment = calendar),
               "conflicts with treatment")
})
