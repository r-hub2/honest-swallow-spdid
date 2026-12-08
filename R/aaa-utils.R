# Small internal helpers; keep inputs unmodified and fail with informative errors.

.spdid_scalar_string <- function(x, label) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(trimws(x))) {
    stop("`", label, "` must be one nonempty string.", call. = FALSE)
  }
  invisible(TRUE)
}

.spdid_column <- function(data, column, label) {
  .spdid_scalar_string(column, label)
  if (!(column %in% names(data))) {
    stop("Column `", column, "` supplied as `", label, "` is missing.", call. = FALSE)
  }
  invisible(TRUE)
}

.spdid_scalar_choice <- function(x, choices, label) {
  .spdid_scalar_string(x, label)
  if (!(x %in% choices)) {
    stop("`", label, "` must be one of: ", paste(choices, collapse = ", "), ".", call. = FALSE)
  }
  invisible(TRUE)
}

.spdid_time_type <- function(x) {
  if (inherits(x, "Date")) return("Date")
  if (inherits(x, "POSIXt")) return("POSIXt")
  if (is.integer(x) || is.numeric(x)) return("numeric")
  NA_character_
}

.spdid_valid_time <- function(x, label = "time") {
  typ <- .spdid_time_type(x)
  if (is.na(typ) || is.factor(x)) {
    stop("`", label, "` must be Date, POSIXct/POSIXlt or numeric/integer; convert character dates explicitly.", call. = FALSE)
  }
  if (anyNA(x) || (is.numeric(x) && any(!is.finite(x)))) {
    stop("`", label, "` contains missing or non-finite values.", call. = FALSE)
  }
  invisible(typ)
}

.spdid_key <- function(a, b) {
  # A data frame avoids string concatenation ambiguities (e.g., IDs containing separators).
  duplicated(data.frame(a = a, b = b, stringsAsFactors = FALSE))
}

.spdid_validate_binary <- function(x, label) {
  if (!(is.logical(x) || is.integer(x) || is.numeric(x)) ||
      anyNA(x) || any(!(x %in% c(0, 1)))) {
    stop("`", label, "` must contain known binary values 0/1 (or TRUE/FALSE); missing values are not silently recoded.", call. = FALSE)
  }
  invisible(TRUE)
}

.spdid_validate_provenance <- function(provenance) {
  if (!is.list(provenance)) {
    stop("`provenance` must be a list (possibly empty).", call. = FALSE)
  }
  invisible(TRUE)
}

.spdid_valid_ids <- function(ids, label) {
  if (is.factor(ids) ||
      !(is.character(ids) || is.numeric(ids) || is.integer(ids)) ||
      anyNA(ids) || any(!nzchar(trimws(as.character(ids))))) {
    stop("`", label, "` must be a nonmissing vector of nonblank IDs.", call. = FALSE)
  }
  if (anyDuplicated(ids)) {
    stop("`", label, "` contains duplicate IDs.", call. = FALSE)
  }
  invisible(TRUE)
}

.spdid_named_list <- function(x, fields, label) {
  if (!is.list(x) || !all(fields %in% names(x))) {
    stop("`", label, "` must be a list containing: ", paste(fields, collapse = ", "), ".", call. = FALSE)
  }
  invisible(TRUE)
}
