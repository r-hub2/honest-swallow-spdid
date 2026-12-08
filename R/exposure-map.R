# Gate I2-02: a geographic input is optional and never changes a supplied W.

#' Construct or import a researcher-specified exposure matrix
#'
#' @description Either import a numeric matrix W or build a matrix using an
#'   explicitly selected geographical mechanism and researcher-supplied sf
#'   geometry or spatial file. Rows are receivers and columns are sources.
#'   The original W is preserved and row-normalization leaves zero rows zero.
#' @param W Optional numeric dense or Matrix sparse matrix. When non-NULL it is
#'   the authoritative matrix and will not be reconstructed from geometry.
#' @param receiver_ids,source_ids Identifiers in matrix order. In geographic
#'   construction they default to the geometry IDs, in geometry row order.
#' @param mechanism Substantive mechanism, required for either input route.
#' @param normalization `"row"` (default) or `"none"`.
#' @param justification Nonempty substantive justification of the mechanism.
#' @param direction Only `"receiver_from_source"` supported.
#' @param self_exposure Only `"forbid"` supported.
#' @param time Fixed W only (must be NULL in I2-02).
#' @param parameters,provenance Optional metadata lists.
#' @param geometry Optional sf object or SHP/GPKG/GeoJSON/KML/KMZ/ZIP path.
#' @param geometry_id Unique geometry ID column for receivers.
#' @param source_geometry Optional separate source sf object or spatial file;
#'   required to construct rectangular geographic W from distinct geometries.
#' @param source_geometry_id Source geometry ID column (defaults to geometry_id).
#' @param method Explicitly specified `"contiguity"`, `"distance"`,
#'   `"distance_band"`, `"k_nearest"` or `"distance_decay"` for W construction.
#'   Must be NULL when a pre-existing W is supplied.
#' @param criterion `"queen"` or `"rook"` for polygon contiguity.
#' @param cutoff Distance upper limit, in metres; strictly positive, inclusive.
#' @param lower Distance lower limit in metres (exclusive); default 0.
#' @param k Number of neighbors for `"k_nearest"`.
#' @param power,offset Nonnegative-distance decay parameters for weights
#'   1/(distance + offset)^power; power must be positive.
#' @param metric_crs Metric projected CRS (e.g. 27700 for London) required when
#'   input geometry uses geographic coordinates. No automatic CRS choice.
#' @return A validated `exposure_map` with W_raw, W and optional geometry.
#' @export
exposure_map <- function(W = NULL, receiver_ids = NULL, source_ids = NULL,
                         mechanism, normalization = "row", justification,
                         direction = "receiver_from_source",
                         self_exposure = "forbid", time = NULL,
                         parameters = list(), provenance = list(),
                         geometry = NULL, geometry_id = NULL,
                         source_geometry = NULL, source_geometry_id = geometry_id,
                         method = NULL, criterion = NULL, cutoff = NULL,
                         lower = 0, k = NULL, power = 1, offset = 1,
                         metric_crs = NULL) {
  .spdid_scalar_string(mechanism, "mechanism")
  .spdid_scalar_string(justification, "justification")
  .spdid_scalar_choice(normalization, c("row", "none"), "normalization")
  if (!is.null(time)) {
    stop("Time-varying matrices are not implemented in Gate I2-02; supply fixed W.",
         call. = FALSE)
  }
  if (!is.list(parameters)) stop("`parameters` must be a list.", call. = FALSE)
  .spdid_validate_provenance(provenance)
  if (!is.null(source_geometry) && is.null(geometry)) {
    stop("`source_geometry` requires receiver `geometry`.", call. = FALSE)
  }
  if (is.null(geometry) && !is.null(geometry_id)) {
    stop("`geometry_id` requires `geometry`.", call. = FALSE)
  }
  if (is.null(W)) {
    if (!is.null(method) && !identical(method, "contiguity") &&
        !is.null(criterion)) {
      stop("`criterion` applies only to queen/rook contiguity.", call. = FALSE)
    }
    if (!is.null(method) && method != "k_nearest" && !is.null(k)) {
      stop("`k` applies only to k-nearest neighbors.", call. = FALSE)
    }
    if (identical(method, "k_nearest") && !is.null(cutoff)) {
      stop("`cutoff` is not used for k-nearest neighbors; omit it.", call. = FALSE)
    }
  } else if (!is.null(method) || !is.null(cutoff) || !is.null(k) ||
             !is.null(criterion) || !is.null(metric_crs) || !identical(lower, 0) ||
             !identical(power, 1) || !identical(offset, 1)) {
    stop("An existing `W` is authoritative; geographic-construction parameters ",
         "cannot be applied to it.", call. = FALSE)
  }
  geo <- NULL; src_geo <- NULL; rx_extra <- character(); src_extra <- character()
  if (!is.null(geometry)) {
    geo <- .spdid_read_geometry(geometry, geometry_id, "geometry")
    if (!is.null(source_geometry)) {
      src_geo <- .spdid_read_geometry(source_geometry, source_geometry_id,
                                      "source_geometry")
    }
  }

  if (is.null(W)) {
    if (is.null(geo)) {
      stop("Supply either a pre-existing `W` or `geometry` plus an explicit `method`.",
           call. = FALSE)
    }
    if (is.null(method)) {
      stop("A researcher-selected `method` is required to construct W from geometry.",
           call. = FALSE)
    }
    if (is.null(receiver_ids)) receiver_ids <- geo[[geometry_id]]
    if (is.null(source_ids)) {
      source_ids <- if (is.null(src_geo)) geo[[geometry_id]] else
        src_geo[[source_geometry_id]]
    }
    rx_sel <- .spdid_select_geo(geo, geometry_id, receiver_ids, "receiver")
    geo <- rx_sel$data; rx_extra <- rx_sel$extra_ids
    if (is.null(src_geo)) {
      src_sel <- .spdid_select_geo(.spdid_read_geometry(geometry, geometry_id,
                                         "geometry"), geometry_id, source_ids, "source")
    } else {
      src_sel <- .spdid_select_geo(src_geo, source_geometry_id, source_ids, "source")
    }
    src_geo <- src_sel$data; src_extra <- src_sel$extra_ids
    W <- .spdid_construct_geographic_W(geo, src_geo, receiver_ids, source_ids,
                                       method, criterion, cutoff, lower, k,
                                       power, offset, metric_crs)
    parameters$geographic_construction <- list(
      method = method, criterion = criterion, cutoff_metres = cutoff,
      lower_metres = if (method == "k_nearest" || method == "contiguity") NULL else lower,
      k = k, power = if (method == "distance_decay") power else NULL,
      offset = if (method == "distance_decay") offset else NULL,
      metric_crs = metric_crs,
      receiver_geometry_extra_ids = rx_extra,
      source_geometry_extra_ids = src_extra)
    geometry_source <- "constructed"
  } else {
    if (!is.null(method)) {
      stop("An existing `W` is authoritative; `method` cannot rebuild it. ",
           "Call exposure_map() without W for geographic construction.", call. = FALSE)
    }
    if (is.null(receiver_ids) || is.null(source_ids)) {
      stop("An imported `W` requires explicit `receiver_ids` and `source_ids`.",
           call. = FALSE)
    }
    if (!is.null(geo)) {
      rx_sel <- .spdid_select_geo(geo, geometry_id, receiver_ids, "receiver")
      geo <- rx_sel$data; rx_extra <- rx_sel$extra_ids
    }
    if (!is.null(src_geo)) {
      src_sel <- .spdid_select_geo(src_geo, source_geometry_id, source_ids, "source")
      src_geo <- src_sel$data; src_extra <- src_sel$extra_ids
    }
    geometry_source <- "provided_matrix"
  }

  # Validate W before any normalization, including diagonal/self links.
  raw <- .new_exposure_map(W = W, W_raw = W,
    receiver_ids = receiver_ids, source_ids = source_ids,
    mechanism = mechanism, normalization = "none",
    justification = justification, direction = direction,
    self_exposure = self_exposure, provenance = provenance)
  W_active <- raw$W
  if (normalization == "row") {
    if (inherits(W_active, "Matrix")) {
      if (!requireNamespace("Matrix", quietly = TRUE)) {
        stop("Install package `Matrix` to normalize sparse W.", call. = FALSE)
      }
      totals <- as.numeric(Matrix::rowSums(W_active))
      inv <- ifelse(totals > 0, 1 / totals, 0)
      W_active <- Matrix::Diagonal(x = inv) %*% W_active
    } else {
      totals <- base::rowSums(W_active)
      has <- totals > 0
      if (any(has)) {
        W_active[has, ] <- sweep(W_active[has, , drop = FALSE], 1L,
                                 totals[has], `/`)
      }
    }
    dimnames(W_active) <- dimnames(W)
  }
  out <- .new_exposure_map(W = W_active, W_raw = W,
    receiver_ids = receiver_ids, source_ids = source_ids,
    mechanism = mechanism, normalization = normalization,
    justification = justification, direction = direction,
    self_exposure = self_exposure, provenance = provenance)
  out$parameters <- parameters
  out$geometry <- if (is.null(geo)) NULL else list(
    receivers = geo, receiver_id = geometry_id,
    sources = src_geo, source_id = source_geometry_id,
    matrix_origin = geometry_source,
    receiver_extra_ids = rx_extra,
    source_extra_ids = src_extra)
  out$schema_version <- "I2-02"
  validate_exposure_map(out)
  out
}
