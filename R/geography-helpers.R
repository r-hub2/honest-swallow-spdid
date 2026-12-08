# Optional geospatial functionality. None of these helpers is called when a
# researcher supplies W without geography.

.spdid_require_geo <- function(package) {
  if (!requireNamespace(package, quietly = TRUE)) {
    stop("Geographic functionality requires package `", package,
         "`. Install it or supply a previously constructed W.", call. = FALSE)
  }
  invisible(TRUE)
}

.spdid_read_geometry <- function(geometry, id_column, label) {
  .spdid_require_geo("sf")
  .spdid_scalar_string(id_column, paste0(label, "_id"))
  if (inherits(geometry, "sf")) {
    obj <- geometry
  } else if (is.character(geometry) && length(geometry) == 1L &&
             !is.na(geometry) && file.exists(geometry)) {
    source <- normalizePath(geometry, winslash = "/", mustWork = TRUE)
    if (grepl("\\.zip$", source, ignore.case = TRUE)) {
      source <- paste0("/vsizip/", source)
    }
    obj <- tryCatch(sf::st_read(source, quiet = TRUE), error = function(e) {
      stop("Could not read `", label, "`: ", conditionMessage(e),
           ". For KML/KMZ the GDAL driver must be available; a shapefile ",
           "needs its associated .dbf/.shx files.", call. = FALSE)
    })
  } else {
    stop("`", label, "` must be an sf object or a readable spatial file path; ",
         "an sfc geometry alone has no ID column.", call. = FALSE)
  }
  if (!inherits(obj, "sf") || nrow(obj) < 1L) {
    stop("`", label, "` must contain at least one sf feature.", call. = FALSE)
  }
  .spdid_column(obj, id_column, paste0(label, "_id"))
  .spdid_valid_ids(obj[[id_column]], paste0(label, " identifiers"))
  if (is.na(sf::st_crs(obj))) {
    stop("`", label, "` requires a defined CRS; supply it with sf::st_set_crs() ",
         "only if the original CRS is known.", call. = FALSE)
  }
  if (any(sf::st_is_empty(obj)) ||
      anyNA(sf::st_is_valid(obj)) || any(!sf::st_is_valid(obj))) {
    stop("`", label, "` contains empty or invalid geometry; repair it explicitly ",
         "before calling spdid.", call. = FALSE)
  }
  obj
}

.spdid_select_geo <- function(obj, column, ids, label) {
  .spdid_valid_ids(ids, paste0(label, "_ids"))
  got <- as.character(obj[[column]])
  missing <- setdiff(as.character(ids), got)
  if (length(missing)) {
    stop("The ", label, " geometry lacks IDs required by W/design: ",
         paste(utils::head(missing, 8L), collapse = ", "), ".", call. = FALSE)
  }
  extras <- setdiff(got, as.character(ids))
  selected <- obj[match(as.character(ids), got), , drop = FALSE]
  rownames(selected) <- NULL
  list(data = selected, extra_ids = extras)
}

.spdid_metric_geometry <- function(obj, metric_crs) {
  .spdid_require_geo("sf")
  if (!is.null(metric_crs)) {
    obj <- tryCatch(sf::st_transform(obj, crs = metric_crs), error = function(e) {
      stop("Unable to transform geometry to `metric_crs`: ", conditionMessage(e), call. = FALSE)
    })
  }
  if (isTRUE(sf::st_is_longlat(obj))) {
    stop("Distance mappings require a projected CRS in metres; supply `metric_crs` ",
         "(e.g. EPSG:27700 for the ULEZ).", call. = FALSE)
  }
  unit <- sf::st_crs(obj)$units_gdal
  if (is.null(unit) || length(unit) != 1L || is.na(unit) ||
      !(tolower(unit) %in% c("metre", "meter", "metres", "meters", "m"))) {
    stop("Distance mappings require coordinates in metres; the current projected ",
         "CRS does not explicitly use metres.", call. = FALSE)
  }
  obj
}

.spdid_point_representation <- function(obj, label) {
  kind <- as.character(sf::st_geometry_type(obj))
  if (all(kind == "POINT")) return(sf::st_geometry(obj))
  if (all(kind %in% c("POLYGON", "MULTIPOLYGON"))) {
    return(suppressWarnings(sf::st_point_on_surface(sf::st_geometry(obj))))
  }
  stop("Distance mapping for `", label, "` supports POINT or polygon features, ",
       "not mixed/line/multipoint geometries.", call. = FALSE)
}

.spdid_sparse_links <- function(i, j, x, nrow, ncol, receiver_ids, source_ids) {
  .spdid_require_geo("Matrix")
  ans <- Matrix::sparseMatrix(i = as.integer(i), j = as.integer(j), x = as.numeric(x),
                              dims = c(nrow, ncol),
                              dimnames = list(as.character(receiver_ids), as.character(source_ids)))
  ans
}

.spdid_construct_geographic_W <- function(receivers, sources, receiver_ids, source_ids,
                                           method, criterion, cutoff, lower,
                                           k, power, offset, metric_crs) {
  .spdid_require_geo("sf")
  .spdid_require_geo("Matrix")
  .spdid_scalar_choice(method,
       c("contiguity", "distance", "distance_band", "k_nearest", "distance_decay"),
       "method")
  if (method == "contiguity") {
    .spdid_require_geo("spdep")
    if (!is.null(metric_crs)) {
      # A geometry transformation is not necessary for topological neighbors;
      # avoid projections that introduce precision changes.
      stop("`metric_crs` is not used for contiguity; reproject explicitly if necessary.",
           call. = FALSE)
    }
    .spdid_scalar_choice(criterion, c("queen", "rook"), "criterion")
    if (!identical(as.character(receiver_ids), as.character(source_ids)) ||
        !identical(sf::st_geometry(receivers), sf::st_geometry(sources))) {
      stop("Contiguity currently requires the same receiver/source polygons ",
           "in the same ID order; rectangular matrices require a distance method.", call. = FALSE)
    }
    kind <- as.character(sf::st_geometry_type(receivers))
    if (!all(kind %in% c("POLYGON", "MULTIPOLYGON"))) {
      stop("Queen/rook contiguity requires polygons.", call. = FALSE)
    }
    if (length(receiver_ids) == 1L) {
      return(.spdid_sparse_links(integer(), integer(), numeric(), 1L, 1L,
                                  receiver_ids, source_ids))
    }
    nb <- spdep::poly2nb(receivers, queen = identical(criterion, "queen"),
                          row.names = as.character(receiver_ids))
    ii <- integer(); jj <- integer()
    for (row in seq_along(nb)) {
      neighbors <- nb[[row]]
      if (length(neighbors) && !all(neighbors == 0L)) {
        ii <- c(ii, rep.int(row, length(neighbors)))
        jj <- c(jj, as.integer(neighbors))
      }
    }
    keep <- as.character(receiver_ids[ii]) != as.character(source_ids[jj])
    return(.spdid_sparse_links(ii[keep], jj[keep], rep.int(1, sum(keep)),
                               length(receiver_ids), length(source_ids),
                               receiver_ids, source_ids))
  }

  receivers <- .spdid_metric_geometry(receivers, metric_crs)
  sources <- .spdid_metric_geometry(sources, metric_crs)
  # Transform sources to the same projection used by receivers; no use of
  # kilometre/degrees assumptions or row-position matching.
  sources <- sf::st_transform(sources, sf::st_crs(receivers))
  rx <- .spdid_point_representation(receivers, "receivers")
  sx <- .spdid_point_representation(sources, "sources")
  n <- length(receiver_ids); m <- length(source_ids)
  if (method != "k_nearest") {
    if (!is.numeric(cutoff) || length(cutoff) != 1L ||
        !is.finite(cutoff) || cutoff <= 0) {
      stop("`cutoff` must be one positive finite distance in metres.", call. = FALSE)
    }
    if (!is.numeric(lower) || length(lower) != 1L || !is.finite(lower) ||
        lower < 0 || lower >= cutoff) {
      stop("`lower` must satisfy 0 <= lower < cutoff (metres).", call. = FALSE)
    }
  }
  if (method == "distance_decay") {
    if (!is.numeric(power) || length(power) != 1L || !is.finite(power) || power <= 0 ||
        !is.numeric(offset) || length(offset) != 1L || !is.finite(offset) || offset < 0) {
      stop("Distance decay requires `power > 0` and `offset >= 0`.", call. = FALSE)
    }
  }
  ii <- integer(); jj <- integer(); xx <- numeric()
  if (method == "k_nearest") {
    if (!is.numeric(k) || length(k) != 1L || !is.finite(k) ||
        k < 1 || k > .Machine$integer.max || k != as.integer(k)) {
      stop("`k` must be a positive integer.", call. = FALSE)
    }
    # A full distance table is reserved for small designs. Sparse radius
    # methods are available for larger datasets.
    if (as.double(n) * as.double(m) > 1e7) {
      stop("k-nearest computation exceeds the 10 million pair safety limit ",
           "of the initial geographic backend.", call. = FALSE)
    }
    dd <- sf::st_distance(rx, sx)
    for (i in seq_len(n)) {
      choices <- which(as.character(source_ids) != as.character(receiver_ids[i]))
      if (length(choices) < k) {
        stop("`k` exceeds the number of non-self source candidates.", call. = FALSE)
      }
      selected <- choices[order(as.numeric(dd[i, choices]),
                                as.character(source_ids[choices]))[seq_len(k)]]
      ii <- c(ii, rep.int(i, k)); jj <- c(jj, selected)
      xx <- c(xx, rep.int(1, k))
    }
  } else {
    # st_is_within_distance returns a sparse list of candidates, and never
    # materializes a dense n x m pairwise distance matrix.
    nearby <- sf::st_is_within_distance(rx, sx, dist = cutoff)
    for (i in seq_len(n)) {
      choices <- nearby[[i]]
      if (!length(choices)) next
      distances <- as.numeric(sf::st_distance(rx[i], sx[choices]))
      selected <- choices[distances > lower & distances <= cutoff &
                          as.character(source_ids[choices]) != as.character(receiver_ids[i])]
      if (!length(selected)) next
      selected_d <- distances[match(selected, choices)]
      weights <- if (method == "distance_decay") 1 / (selected_d + offset)^power else
        rep.int(1, length(selected))
      ii <- c(ii, rep.int(i, length(selected)))
      jj <- c(jj, selected)
      xx <- c(xx, weights)
    }
  }
  .spdid_sparse_links(ii, jj, xx, n, m, receiver_ids, source_ids)
}
