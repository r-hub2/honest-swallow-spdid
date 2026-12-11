# Gate I2-01: known-treatment exposure for a fixed, imported W.

#' Attach treatment exposure and four treatment-exposure states
#'
#' @description Computes S_it = sum_j W_ij D_jt, using unit and source IDs
#'   rather than row order. Missing source-period assignments are an error,
#'   never silently interpreted as untreated sources. No controls are chosen.
#' @param design An `exposure_design`.
#' @param map An `exposure_map` with a fixed spatial weight matrix.
#' @param name Mapping name, default `"benchmark"`.
#' @param exposure_threshold Nonnegative threshold for binary exposed status.
#' @param replace Allow explicitly replacing a prior exposure in the returned
#'   copy of the design; default FALSE.
#' @param source_treatment Optional externally known source-period treatment
#'   data.frame with columns `source_id`, `period`, `D`. Essential when source
#'   treatment is known even though the outcome panel is unbalanced; entries
#'   must be consistent with treatment observations present in the panel.
#' @return A new `exposure_design` with `exposure$states` of class
#'   `exposure_states`. Does not mutate the input design.
#' @export
add_exposure <- function(design, map, name = "benchmark",
                         exposure_threshold = 0, replace = FALSE,
                         source_treatment = NULL) {
  validate_exposure_design(design)
  validate_exposure_map(map)
  .spdid_scalar_string(name, "name")
  if (!is.numeric(exposure_threshold) || length(exposure_threshold) != 1L ||
      is.na(exposure_threshold) || !is.finite(exposure_threshold) ||
      exposure_threshold < 0) {
    stop("`exposure_threshold` must be one finite nonnegative number.", call. = FALSE)
  }
  if (!is.logical(replace) || length(replace) != 1L || is.na(replace)) {
    stop("`replace` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(design$exposure) && !replace) {
    stop("An exposure is already attached; use `replace = TRUE` explicitly.", call. = FALSE)
  }
  if (!is.null(map$time)) {
    stop("Time-varying spatial weight matrices are not supported; supply a fixed W.", call. = FALSE)
  }

  f <- design$fields
  data <- design$data
  observed_units <- as.character(data[[f$unit]])
  assignment <- as.character(data[[f$treatment_unit]])
  source_ids <- as.character(map$source_ids)
  receiver_ids <- as.character(map$receiver_ids)
  times <- data[[f$time]]
  treatment <- as.integer(data[[f$treatment]])
  if (!is.null(source_treatment)) {
    if (!is.data.frame(source_treatment) ||
        !all(c("source_id", "period", "D") %in% names(source_treatment))) {
      stop("`source_treatment` must be a data.frame with source_id, period and D.", call. = FALSE)
    }
    id <- source_treatment$source_id
    if (!(is.character(id) || is.numeric(id) || is.integer(id)) ||
        is.factor(id) || anyNA(id) ||
        any(!nzchar(trimws(as.character(id))))) {
      stop("`source_treatment$source_id` contains invalid IDs.", call. = FALSE)
    }
    .spdid_valid_time(source_treatment$period, "source_treatment$period")
    if (!identical(.spdid_time_type(times),
                   .spdid_time_type(source_treatment$period))) {
      stop("Source treatment periods and panel time must have the same type.", call. = FALSE)
    }
    .spdid_validate_binary(source_treatment$D, "source_treatment$D")
    if (any(.spdid_key(as.character(id), source_treatment$period))) {
      stop("Duplicate source-period rows in `source_treatment`.", call. = FALSE)
    }
  }

  # Every physical observation must be a represented receiver.
  missing_receivers <- setdiff(unique(observed_units), receiver_ids)
  if (length(missing_receivers)) {
    stop("Observed receiver IDs absent from W: ",
         paste(utils::head(missing_receivers, 8L), collapse = ", "), ".", call. = FALSE)
  }

  # A missing source at any observed period is unknown treatment, not zero.
  distinct_time <- unique(times)
  S <- rep(NA_real_, nrow(data))
  for (period in distinct_time) {
    sel <- which(times == period)
    current_ids <- assignment[sel]
    current_treatment <- treatment[sel]
    if (is.null(source_treatment)) {
      distinct_assignment <- !duplicated(current_ids)
      known_ids <- current_ids[distinct_assignment]
      known_D <- current_treatment[distinct_assignment]
    } else {
      from_source <- which(source_treatment$period == period)
      known_ids <- as.character(source_treatment$source_id[from_source])
      known_D <- as.integer(source_treatment$D[from_source])
      # A source calendar cannot contradict own treatment observed in the
      # estimation panel. The intersection is checked by assignment ID.
      on_calendar <- match(current_ids, known_ids)
      comparable <- !is.na(on_calendar)
      if (any(current_treatment[comparable] != known_D[on_calendar[comparable]])) {
        stop("`source_treatment` conflicts with treatment in the panel.", call. = FALSE)
      }
    }
    lookup <- match(source_ids, known_ids)
    if (anyNA(lookup)) {
      missing_sources <- source_ids[is.na(lookup)]
      stop("Source IDs lack treatment status at period ", as.character(period),
           ": ", paste(utils::head(missing_sources, 8L), collapse = ", "),
           ". Unknown treatment is not set to zero.", call. = FALSE)
    }
    D_sources <- known_D[lookup]
    exposure_by_receiver <- as.numeric(map$W %*% D_sources)
    S[sel] <- exposure_by_receiver[match(observed_units[sel], receiver_ids)]
  }
  if (anyNA(S) || any(!is.finite(S))) {
    stop("Exposure calculation produced unknown/nonfinite values.", call. = FALSE)
  }
  if (any(S < -1e-12)) stop("Exposure cannot be negative.", call. = FALSE)
  S <- pmax(S, 0)
  E <- as.integer(S > exposure_threshold)
  states_data <- data.frame(
    unit_id = data[[f$unit]], period = times, D = treatment,
    S = S, E = E, state = paste0(treatment, E),
    stringsAsFactors = FALSE
  )
  states <- .new_exposure_states(states_data, "unit_id", "period",
                                 threshold = exposure_threshold)
  out <- design
  out$exposure <- list(name = name, map = map, states = states,
                       exposure_threshold = exposure_threshold,
                       schema_version = "I2-01")
  out$schema_version <- "I2-01"
  out
}

#' @export
print.exposure_states <- function(x, ...) {
  cat("<exposure_states>: ", nrow(x$data), " unit-period rows\n", sep = "")
  cat("  00/01/10/11: ",
      paste(as.integer(table(factor(x$data$state,
             levels = c("00", "01", "10", "11")))), collapse = "/"), "\n", sep = "")
  invisible(x)
}
