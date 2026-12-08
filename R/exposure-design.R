#' Create a validated spatial exposure research design
#'
#' @description This Gate I1 constructor validates panel structure, treatment
#'   assignments and observation calendars. It does not build exposure,
#'   construct matrices or estimate a model.
#'
#' @param data A data.frame containing the panel.
#' @param unit,time,treatment Names of unit, period and binary treatment columns.
#' @param first_treat Optional name of a cohort/first-treatment column. If NULL,
#'   it is *not* inferred that observed untreated units were never treated.
#' @param treatment_unit Optional assignment-unit column; defaults to `unit`.
#' @param treatment_path `"absorbing"` (default) or `"reversible"`.
#' @param time_frequency Optional descriptive frequency string. A NULL value
#'   explicitly retains an unknown frequency if panel gaps are possible.
#' @param provenance Optional user-supplied metadata list.
#' @return An S3 object of class `exposure_design`.
#' @export
exposure_design <- function(data, unit, time, treatment,
                            first_treat = NULL, treatment_unit = unit,
                            treatment_path = "absorbing",
                            time_frequency = NULL, provenance = list()) {
  .spdid_scalar_choice(treatment_path, c("absorbing", "reversible"), "treatment_path")
  .spdid_validate_provenance(provenance)
  if (!is.null(time_frequency)) .spdid_scalar_string(time_frequency, "time_frequency")
  if (!is.data.frame(data)) stop("`data` must be a data.frame.", call. = FALSE)
  if (!nrow(data)) stop("`data` must contain at least one row.", call. = FALSE)
  .spdid_column(data, unit, "unit")
  .spdid_column(data, time, "time")
  .spdid_column(data, treatment, "treatment")
  .spdid_column(data, treatment_unit, "treatment_unit")
  if (!is.null(first_treat)) .spdid_column(data, first_treat, "first_treat")

  x <- structure(
    list(
      data = data,
      fields = list(unit = unit, time = time, treatment = treatment,
                    treatment_unit = treatment_unit, first_treat = first_treat),
      treatment_path = treatment_path,
      time_frequency = time_frequency,
      provenance = provenance,
      exposure = NULL,
      schema_version = "I1-1"
    ),
    class = "exposure_design"
  )
  validate_exposure_design(x)
  x
}

#' Validate an exposure design
#'
#' @param object An `exposure_design` object.
#' @return Invisibly returns TRUE, or raises an informative error.
#' @export
validate_exposure_design <- function(object) {
  if (!inherits(object, "exposure_design")) {
    stop("`object` must inherit from `exposure_design`.", call. = FALSE)
  }
  .spdid_named_list(object,
                    c("data", "fields", "treatment_path", "time_frequency", "provenance"),
                    "object")
  d <- object$data
  f <- object$fields
  if (!is.data.frame(d) || !nrow(d)) {
    stop("An exposure design requires a nonempty data.frame.", call. = FALSE)
  }
  .spdid_named_list(f, c("unit", "time", "treatment", "treatment_unit", "first_treat"), "fields")
  for (k in c("unit", "time", "treatment", "treatment_unit")) {
    .spdid_column(d, f[[k]], k)
  }
  if (!is.null(f$first_treat)) .spdid_column(d, f$first_treat, "first_treat")
  .spdid_scalar_choice(object$treatment_path, c("absorbing", "reversible"), "treatment_path")
  .spdid_validate_provenance(object$provenance)

  ids <- d[[f$unit]]
  asg <- d[[f$treatment_unit]]
  tt <- d[[f$time]]
  dd <- d[[f$treatment]]
  if (is.factor(ids) || is.factor(asg) ||
      !(is.character(ids) || is.integer(ids) || is.numeric(ids)) ||
      !(is.character(asg) || is.integer(asg) || is.numeric(asg)) ||
      anyNA(ids) || anyNA(asg) ||
      any(!nzchar(trimws(as.character(ids)))) ||
      any(!nzchar(trimws(as.character(asg))))) {
    stop("Unit and assignment IDs must be known, nonblank character or numeric values.", call. = FALSE)
  }
  .spdid_valid_time(tt, "time")
  .spdid_validate_binary(dd, "treatment")
  if (any(.spdid_key(ids, tt))) {
    stop("Duplicate unit-period observations are not permitted.", call. = FALSE)
  }

  # An assignment crosswalk may change over time; enforce treatment
  # consistency within assignment-unit/period, not fixed membership by fiat.

  # One treatment assignment must have a single treatment value at each time.
  k <- data.frame(asg = as.character(asg), tt = tt, dd = as.integer(dd),
                  stringsAsFactors = FALSE)
  by_asg_time <- split(k$dd, interaction(k$asg, k$tt, drop = TRUE, lex.order = TRUE))
  if (any(vapply(by_asg_time, function(z) length(unique(z)) != 1L, logical(1)))) {
    stop("Conflicting treatment values within one assignment-unit and period.", call. = FALSE)
  }

  if (object$treatment_path == "absorbing") {
    ord <- order(k$asg, k$tt)
    kk <- unique(k[ord, , drop = FALSE])
    by_asg <- split(kk$dd, kk$asg)
    if (any(vapply(by_asg, function(z) any(diff(z) < 0L), logical(1)))) {
      stop("An absorbing treatment cannot switch from 1 back to 0; set `treatment_path = 'reversible'` if appropriate.", call. = FALSE)
    }
  }

  if (!is.null(f$first_treat)) {
    g <- d[[f$first_treat]]
    same_type <- identical(.spdid_time_type(g), .spdid_time_type(tt)) &&
      !is.na(.spdid_time_type(g))
    if (!same_type) {
      stop("`first_treat` and `time` must have compatible types.", call. = FALSE)
    }
    gv <- split(g, as.character(asg))
    if (any(vapply(gv, function(z) length(unique(as.character(z))) > 1L, logical(1)))) {
      stop("`first_treat` must be constant within each treatment-assignment unit.", call. = FALSE)
    }
    # Nonmissing first-treatment dates are claims about the treatment history.
    known <- !is.na(g)
    if (any(known & dd == 1L & tt < g)) {
      stop("Treatment observed before the declared `first_treat` date.", call. = FALSE)
    }
    if (object$treatment_path == "absorbing" && any(known & dd == 0L & tt >= g)) {
      stop("Untreated period at/after `first_treat` in an absorbing design.", call. = FALSE)
    }
  }
  invisible(TRUE)
}

#' @export
print.exposure_design <- function(x, ...) {
  f <- x$fields
  cat("<exposure_design>\n")
  cat("  Observations: ", nrow(x$data), "\n", sep = "")
  cat("  Units: ", length(unique(x$data[[f$unit]])), "\n", sep = "")
  cat("  Assignment units: ", length(unique(x$data[[f$treatment_unit]])), "\n", sep = "")
  cat("  Periods: ", length(unique(x$data[[f$time]])), "\n", sep = "")
  cat("  Treatment: ", x$treatment_path, "\n", sep = "")
  cat("  Exposure: ", if (is.null(x$exposure)) "not constructed" else "attached", "\n", sep = "")
  invisible(x)
}

#' @export
summary.exposure_design <- function(object, ...) {
  validate_exposure_design(object)
  f <- object$fields
  ans <- list(
    n_observations = nrow(object$data),
    n_units = length(unique(object$data[[f$unit]])),
    n_assignment_units = length(unique(object$data[[f$treatment_unit]])),
    n_periods = length(unique(object$data[[f$time]])),
    treatment_path = object$treatment_path,
    time_frequency = object$time_frequency,
    first_treat_available = !is.null(f$first_treat),
    exposure_attached = !is.null(object$exposure)
  )
  class(ans) <- c("summary_exposure_design", "list")
  ans
}
