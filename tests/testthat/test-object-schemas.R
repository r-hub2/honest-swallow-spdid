test_that("validated mapping containers preserve raw and final W", {
  w_raw <- matrix(c(0, 2, 1, 0), 2, 2,
                  dimnames = list(c("A", "B"), c("A", "B")))
  w <- matrix(c(0, 1, 1, 0), 2, 2,
              dimnames = list(c("A", "B"), c("A", "B")))
  x <- spdid:::.new_exposure_map(w, c("A", "B"), c("A", "B"),
                               mechanism = "example", normalization = "row",
                               W_raw = w_raw, justification = "Declared by user")
  expect_s3_class(x, "exposure_map")
  expect_identical(x$W_raw, w_raw)
  expect_identical(x$W, w)
  expect_true(validate_exposure_map(x))
})

test_that("rectangular mappings and structural zeros are valid", {
  w <- matrix(c(0, 0, 0, 1, 0, 0), nrow = 3, ncol = 2)
  x <- spdid:::.new_exposure_map(w, c("R1", "R2", "R3"), c("S1", "S2"),
                               mechanism = "supply network", justification = "User defined")
  expect_s3_class(x, "exposure_map")
  expect_true(any(rowSums(x$W) == 0))
})

test_that("self exposure, NA and invalid normalization are rejected", {
  ids <- c("A", "B")
  m <- matrix(c(1, 0, 0, 1), 2)
  expect_error(spdid:::.new_exposure_map(m, ids, ids, "example", justification = "Test"), "Self-exposure")
  m <- matrix(c(0, NA, 1, 0), 2)
  expect_error(spdid:::.new_exposure_map(m, ids, ids, "example", justification = "Test"), "nonfinite")
  m <- matrix(c(0, 2, 2, 0), 2)
  expect_error(spdid:::.new_exposure_map(m, ids, ids, "example", normalization = "row", justification = "Test"),
               "must sum")
})

test_that("states reject inconsistent classifications", {
  d <- data.frame(id = c("A", "B"), t = c(2020, 2020),
                  D = c(0, 1), S = c(0, 0.3), E = c(0, 1), state = c("00", "11"))
  x <- spdid:::.new_exposure_states(d, "id", "t")
  expect_s3_class(x, "exposure_states")
  d$state[2] <- "10"
  expect_error(spdid:::.new_exposure_states(d, "id", "t"), "do not agree")
})

test_that("optional stress module cannot invent mappings", {
  d <- data.frame(id = "A", year = 2020L, D = 0)
  design <- exposure_design(d, "id", "year", "D")
  fit <- spdid:::.new_exposure_fit(design, list(), list(), list(),
                                  list(), list(), list())
  expect_error(spdid:::.new_exposure_stress(fit, list(), list()), "explicitly supplied")
})


test_that("sparse Matrix input can be validated without dense coercion", {
  skip_if_not_installed("Matrix")
  m <- Matrix::Matrix(matrix(c(0, 1, 1, 0), 2), sparse = TRUE)
  x <- spdid:::.new_exposure_map(m, c("A", "B"), c("A", "B"),
                               mechanism = "distance", normalization = "row",
                               justification = "Known distance relationship")
  expect_s3_class(x, "exposure_map")
  expect_s4_class(x$W, "CsparseMatrix")
  expect_identical(x$W, m)
})

test_that("matrix ID order must be explicit and consistent", {
  m <- matrix(c(0, 1, 1, 0), 2,
              dimnames = list(c("B", "A"), c("A", "B")))
  expect_error(spdid:::.new_exposure_map(m, c("A", "B"), c("A", "B"),
                                       mechanism = "distance", justification = "Test"),
               "Row names")
})


test_that("row-normalized sparse W preserves isolated rows and sparse storage", {
  skip_if_not_installed("Matrix")
  ids <- c("A", "B", "C")
  m <- Matrix::sparseMatrix(i = c(1L, 3L), j = c(2L, 1L),
                            x = c(1, 1), dims = c(3L, 3L))
  x <- spdid:::.new_exposure_map(
    m, ids, ids, mechanism = "distance", normalization = "row",
    justification = "Known synthetic distance relationship"
  )
  expect_true(validate_exposure_map(x))
  expect_identical(as.numeric(Matrix::rowSums(x$W)), c(1, 0, 1))
  expect_s4_class(x$W, "CsparseMatrix")
  expect_identical(x$W, m)
})

test_that("row-normalization errors are detected on sparse W", {
  skip_if_not_installed("Matrix")
  ids <- c("A", "B", "C")
  m <- Matrix::sparseMatrix(i = c(1L, 3L), j = c(2L, 1L),
                            x = c(2, 1), dims = c(3L, 3L))
  expect_error(
    spdid:::.new_exposure_map(
      m, ids, ids, mechanism = "distance", normalization = "row",
      justification = "Synthetic matrix with invalid row sum"
    ),
    "must sum to one or zero"
  )
})
