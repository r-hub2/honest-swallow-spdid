# Internal, validated structural containers. This gate never fabricates
# coefficient estimates, diagnostics, or effects.

.new_exposure_states <- function(data, unit, time, threshold = 0) {
  if (!is.data.frame(data) || !nrow(data)) {
    stop("`data` must be a nonempty data.frame.", call. = FALSE)
  }
  for (nm in c(unit, time, "D", "S", "E", "state")) {
    .spdid_column(data, nm, "states")
  }
  .spdid_validate_binary(data$D, "D")
  .spdid_validate_binary(data$E, "E")
  if (!is.numeric(data$S) || anyNA(data$S) || any(!is.finite(data$S)) || any(data$S < 0)) {
    stop("`S` must be known, finite and nonnegative in the exposure-state object.", call. = FALSE)
  }
  if (!is.numeric(threshold) || length(threshold) != 1L || !is.finite(threshold) || threshold < 0) {
    stop("`threshold` must be one finite nonnegative number.", call. = FALSE)
  }
  if (any(data$E != as.integer(data$S > threshold))) {
    stop("`E` must agree with the supplied positive-exposure indicator.", call. = FALSE)
  }
  if (anyNA(data$state) || any(!(as.character(data$state) %in% c("00", "01", "10", "11")))) {
    stop("States must be one of '00', '01', '10', '11'.", call. = FALSE)
  }
  expected <- paste0(as.integer(data$D), as.integer(data$E))
  if (any(as.character(data$state) != expected)) {
    stop("Exposure states do not agree with D and E.", call. = FALSE)
  }
  if (any(.spdid_key(data[[unit]], data[[time]]))) {
    stop("Duplicate unit-period observations in exposure states.", call. = FALSE)
  }
  structure(list(data = data, fields = list(unit = unit, time = time),
                 threshold = threshold, schema_version = "I2-01"),
            class = "exposure_states")
}

.new_exposure_map_diagnostics <- function(summary, receivers, sources, weights,
                                           network, temporal, validation) {
  args <- as.list(environment())[c("summary", "receivers", "sources", "weights",
                                   "network", "temporal", "validation")]
  if (!all(vapply(args, is.list, logical(1)))) {
    stop("All exposure_map_diagnostics components must be lists.", call. = FALSE)
  }
  structure(args, class = "exposure_map_diagnostics")
}

.new_exposure_support <- function(raw, distribution, residualized, effective,
                                   identifying_computed = FALSE) {
  blocks <- list(raw = raw, distribution = distribution,
                 residualized = residualized, effective = effective)
  if (!all(vapply(blocks, is.list, logical(1)))) {
    stop("All exposure_support components must be lists (empty if not computed).", call. = FALSE)
  }
  if (!is.logical(identifying_computed) || length(identifying_computed) != 1L || is.na(identifying_computed)) {
    stop("`identifying_computed` must be TRUE or FALSE.", call. = FALSE)
  }
  structure(c(blocks, list(identifying_computed = identifying_computed)), class = "exposure_support")
}

.new_exposure_fit <- function(design, specification, estimation, effects,
                              inference, diagnostics, provenance) {
  if (!inherits(design, "exposure_design")) {
    stop("`design` must be an exposure_design.", call. = FALSE)
  }
  if (!all(vapply(list(specification, estimation, effects, inference,
                        diagnostics, provenance), is.list, logical(1)))) {
    stop("Fit components must be lists; an empty list represents an uncomputed block.", call. = FALSE)
  }
  structure(list(design = design, specification = specification,
                 estimation = estimation, effects = effects, inference = inference,
                 diagnostics = diagnostics, provenance = provenance),
            class = "exposure_fit")
}

.new_exposure_aggregate <- function(fit, target, weights, results, provenance = list()) {
  if (!inherits(fit, "exposure_fit")) stop("An aggregate requires an exposure_fit.", call. = FALSE)
  .spdid_scalar_string(target, "target")
  if (!is.list(results)) stop("`results` must be a list.", call. = FALSE)
  .spdid_validate_provenance(provenance)
  structure(list(fit = fit, target = target, weights = weights,
                 results = results, provenance = provenance), class = "exposure_aggregate")
}

.new_exposure_stress <- function(benchmark, alternatives, results, provenance = list()) {
  if (!inherits(benchmark, "exposure_fit")) stop("The benchmark requires an exposure_fit.", call. = FALSE)
  if (!is.list(alternatives) || !length(alternatives) || is.null(names(alternatives)) ||
      anyNA(names(alternatives)) || any(!nzchar(names(alternatives))) ||
      anyDuplicated(names(alternatives))) {
    stop("Alternative mappings must be an explicitly supplied, uniquely named nonempty list.", call. = FALSE)
  }
  if (!all(vapply(alternatives, inherits, logical(1), "exposure_map"))) {
    stop("Every mapping alternative must be an exposure_map.", call. = FALSE)
  }
  if (!is.list(results)) stop("`results` must be a list.", call. = FALSE)
  .spdid_validate_provenance(provenance)
  structure(list(benchmark = benchmark, alternatives = alternatives,
                 results = results, provenance = provenance), class = "exposure_stress")
}

# These simple methods do not imply any gate I2-I7 calculations took place.
print.exposure_map_diagnostics <- function(x, ...) {
  cat("<exposure_map_diagnostics>: structural container\n")
  invisible(x)
}
print.exposure_support <- function(x, ...) {
  cat("<exposure_support>: identifying diagnostics ",
      if (isTRUE(x$identifying_computed)) "present" else "not computed", "\n", sep = "")
  invisible(x)
}
print.exposure_fit <- function(x, ...) {
  cat("<exposure_fit>: ", if (length(x$estimation)) "estimation attached" else "no estimate", "\n", sep = "")
  invisible(x)
}
print.exposure_aggregate <- function(x, ...) {
  cat("<exposure_aggregate>: ", x$target, "\n", sep = "")
  invisible(x)
}
print.exposure_stress <- function(x, ...) {
  cat("<exposure_stress>: ", length(x$alternatives), " explicit alternatives\n", sep = "")
  invisible(x)
}
