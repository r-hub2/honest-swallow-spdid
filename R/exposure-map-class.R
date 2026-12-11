# Gate I1: internal class constructor and validation ONLY.
# Public exposure_map() and matrix computation are Gate I2 deliverables.

.new_exposure_map <- function(W, receiver_ids, source_ids, mechanism,
                              normalization = "none", W_raw = W,
                              justification = "", direction = "receiver_from_source",
                              provenance = list(), time = NULL,
                              self_exposure = "forbid") {
  x <- structure(list(
    W = W, W_raw = W_raw, receiver_ids = receiver_ids, source_ids = source_ids,
    mechanism = mechanism, justification = justification,
    normalization = normalization, direction = direction, provenance = provenance,
    time = time, self_exposure = self_exposure,
    schema_version = "I1-1"
  ), class = "exposure_map")
  validate_exposure_map(x)
  x
}

#' Validate an exposure-map structure
#'
#' @param object A previously constructed S3 `exposure_map` object.
#' @return Invisibly TRUE; errors for malformed matrices, IDs, or metadata.
#' @details Validates structural properties of a user-supplied or constructed
#'    spatial mapping, including dimensions, identifiers and normalization.
#' @export
validate_exposure_map <- function(object) {
  if (!inherits(object, "exposure_map")) {
    stop("`object` must inherit from `exposure_map`.", call. = FALSE)
  }
  .spdid_named_list(object,
    c("W", "W_raw", "receiver_ids", "source_ids", "mechanism", "normalization",
      "justification", "direction", "provenance", "self_exposure"), "object")
  .spdid_scalar_string(object$mechanism, "mechanism")
  .spdid_scalar_string(object$justification, "justification")
  .spdid_scalar_choice(object$normalization, c("row", "none"), "normalization")
  .spdid_scalar_choice(object$direction, c("receiver_from_source"), "direction")
  .spdid_scalar_choice(object$self_exposure, c("forbid"), "self_exposure")
  .spdid_validate_provenance(object$provenance)
  .spdid_valid_ids(object$receiver_ids, "receiver_ids")
  .spdid_valid_ids(object$source_ids, "source_ids")

  for (which_matrix in c("W", "W_raw")) {
    mat <- object[[which_matrix]]
    if (!(is.matrix(mat) || inherits(mat, "Matrix")) || length(dim(mat)) != 2L) {
      stop("`", which_matrix, "` must be a two-dimensional matrix or Matrix sparse object.", call. = FALSE)
    }
    numeric_matrix <- if (inherits(mat, "Matrix")) {
      inherits(mat, "dMatrix") || inherits(mat, "iMatrix")
    } else {
      is.numeric(mat)
    }
    if (!numeric_matrix) stop("`", which_matrix, "` must be numeric.", call. = FALSE)
    if (!identical(as.integer(dim(mat)), c(length(object$receiver_ids), length(object$source_ids)))) {
      stop("Dimensions of `", which_matrix, "` do not agree with receiver/source IDs.", call. = FALSE)
    }
    # Sparse Matrix objects store only nonzero slots. all(is.finite()) works for Matrix.
    if (anyNA(mat) || any(!is.finite(mat)) || any(mat < 0)) {
      stop("`", which_matrix, "` contains NA, nonfinite or negative weights; unknown links cannot be treated as zero.", call. = FALSE)
    }
    dim_names <- dimnames(mat)
    if (!is.null(dim_names[[1L]]) && !identical(as.character(dim_names[[1L]]), as.character(object$receiver_ids))) {
      stop("Row names of `", which_matrix, "` disagree with receiver IDs.", call. = FALSE)
    }
    if (!is.null(dim_names[[2L]]) && !identical(as.character(dim_names[[2L]]), as.character(object$source_ids))) {
      stop("Column names of `", which_matrix, "` disagree with source IDs.", call. = FALSE)
    }
    same_ids <- intersect(as.character(object$receiver_ids), as.character(object$source_ids))
    if (length(same_ids)) {
      ri <- match(same_ids, as.character(object$receiver_ids))
      sj <- match(same_ids, as.character(object$source_ids))
      if (any(vapply(seq_along(ri), function(k) as.numeric(mat[ri[k], sj[k]]) != 0, logical(1)))) {
        stop("Self-exposure weights must equal zero; no automatic diagonal correction.", call. = FALSE)
      }
    }
    if (which_matrix == "W" && object$normalization == "row") {
      # base::rowSums() does not dispatch to Matrix's S4 methods when the
      # Matrix namespace is loaded but not attached. Use the namespace
      # explicitly, preserving the sparse representation throughout.
      if (inherits(mat, "Matrix")) {
        if (!requireNamespace("Matrix", quietly = TRUE)) {
          stop("Package `Matrix` is required to validate a Matrix object.", call. = FALSE)
        }
        sums <- as.numeric(Matrix::rowSums(mat))
      } else {
        sums <- as.numeric(base::rowSums(mat))
      }
      if (any(sums > 0 & abs(sums - 1) > 1e-8)) {
        stop("Rows of a row-normalized `W` must sum to one or zero.", call. = FALSE)
      }
    }
  }
  if (!is.null(object$parameters) && !is.list(object$parameters)) {
    stop("`parameters` must be a list.", call. = FALSE)
  }
  if (!is.null(object$geometry)) {
    if (!requireNamespace("sf", quietly = TRUE)) {
      stop("Package `sf` is necessary for map objects with attached geometry.", call. = FALSE)
    }
    if (!is.list(object$geometry) ||
        !inherits(object$geometry$receivers, "sf") ||
        !is.character(object$geometry$receiver_id) ||
        length(object$geometry$receiver_id) != 1L) {
      stop("Attached receiver geography has an invalid schema.", call. = FALSE)
    }
    g <- object$geometry$receivers
    id_name <- object$geometry$receiver_id
    if (!(id_name %in% names(g)) ||
        !identical(as.character(g[[id_name]]),
                   as.character(object$receiver_ids))) {
      stop("Attached receiver geography does not match W receiver IDs.",
           call. = FALSE)
    }
    if (!is.null(object$geometry$sources)) {
      g <- object$geometry$sources
      id_name <- object$geometry$source_id
      if (!inherits(g, "sf") || !is.character(id_name) || length(id_name) != 1L ||
          !(id_name %in% names(g)) ||
          !identical(as.character(g[[id_name]]),
                     as.character(object$source_ids))) {
        stop("Attached source geography does not match W source IDs.",
             call. = FALSE)
      }
    }
  }
  invisible(TRUE)
}

#' @export
print.exposure_map <- function(x, ...) {
  cat("<exposure_map>\n")
  cat("  Matrix: ", nrow(x$W), " receivers x ", ncol(x$W), " sources\n", sep = "")
  cat("  Mechanism: ", x$mechanism, "\n", sep = "")
  cat("  Normalization: ", x$normalization, "\n", sep = "")
  invisible(x)
}
