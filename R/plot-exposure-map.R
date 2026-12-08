# Static cartography is optional and cannot alter W or the underlying design.

#' Prepare or draw a static map of treatment and spatial exposure
#'
#' @description Joins previously constructed exposure states to a researcher-
#'   supplied geometry using explicit IDs, or uses geometry previously attached
#'   to the exposure_map. Maps are descriptive and never modify W or D.
#' @param object An exposure_design with exposure or an exposure_map.
#' @param geometry Optional sf object or readable spatial file path; required if
#'   the object's map has no geometry attached.
#' @param geometry_id Explicit ID column when supplying separate geometry.
#' @param type One of `"exposure"`, `"states"`, `"treatment"`, `"connectivity"`,
#'   or `"support"`. `"support"` requires externally supplied named numeric values
#'   until support diagnostics are implemented in Gate I3.
#' @param time Required for designs containing multiple periods; the selected
#'   period must exist in the exposure states.
#' @param values Named numeric vector, required for type `"support"` only.
#' @param draw Whether to draw immediately. `FALSE` returns the joined sf data
#'   without opening a graphics device.
#' @param main Optional title passed to the static map.
#' @return Invisibly returns a joined sf object when draw=TRUE, otherwise
#'   returns it visibly. The `spdid_join` attribute describes unmatched IDs.
#' @export
plot_exposure_map <- function(object, geometry = NULL, geometry_id = NULL,
                              type = "exposure", time = NULL, values = NULL,
                              draw = TRUE, main = NULL) {
  .spdid_scalar_choice(type,
    c("exposure", "states", "treatment", "connectivity", "support"), "type")
  if (!is.logical(draw) || length(draw) != 1L || is.na(draw)) {
    stop("`draw` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(main)) .spdid_scalar_string(main, "main")
  .spdid_require_geo("sf")

  design <- if (inherits(object, "exposure_design")) object else NULL
  map <- if (inherits(object, "exposure_map")) object else if (!is.null(design))
    design$exposure$map else NULL
  if (is.null(map) || !inherits(map, "exposure_map")) {
    stop("`object` must be an exposure_map or an exposure_design with exposure attached.",
         call. = FALSE)
  }
  validate_exposure_map(map)
  if (is.null(geometry)) {
    if (is.null(map$geometry) || is.null(map$geometry$receivers)) {
      stop("Supply `geometry` and `geometry_id`, or attach geometry to the exposure_map.",
           call. = FALSE)
    }
    spatial <- map$geometry$receivers
    geo_col <- map$geometry$receiver_id
  } else {
    spatial <- .spdid_read_geometry(geometry, geometry_id, "geometry")
    geo_col <- geometry_id
  }
  geo_ids <- as.character(spatial[[geo_col]])
  if (type == "connectivity") {
    if (inherits(map$W_raw, "Matrix")) {
      .spdid_require_geo("Matrix")
      number_links <- as.numeric(Matrix::rowSums(map$W_raw > 0))
    } else {
      number_links <- as.numeric(base::rowSums(map$W_raw > 0))
    }
    names(number_links) <- as.character(map$receiver_ids)
    id_values <- number_links
    categorical <- FALSE
  } else if (type == "support") {
    if (is.null(values) || !is.numeric(values) || anyNA(values) ||
        any(!is.finite(values)) || is.null(names(values)) ||
        anyNA(names(values)) || any(!nzchar(names(values))) ||
        anyDuplicated(names(values))) {
      stop("For `support`, supply a named finite numeric vector `values`, ",
           "with receiver IDs as names.", call. = FALSE)
    }
    id_values <- values
    categorical <- FALSE
  } else {
    if (is.null(design) || is.null(design$exposure$states)) {
      stop("Exposure, states and treatment maps require an exposure_design ",
           "with computed states.", call. = FALSE)
    }
    states <- design$exposure$states$data
    unique_periods <- unique(states$period)
    if (is.null(time)) {
      if (length(unique_periods) != 1L) {
        stop("Select a single observed period with `time` for the map.", call. = FALSE)
      }
      time <- unique_periods[1L]
    }
    if (length(time) != 1L || is.na(time) ||
        !(as.character(time) %in% as.character(unique_periods))) {
      stop("`time` must identify one period available in the exposure states.",
           call. = FALSE)
    }
    sub <- states[as.character(states$period) == as.character(time), , drop = FALSE]
    if (anyDuplicated(as.character(sub$unit_id))) {
      stop("Multiple exposure states per receiver at selected period.", call. = FALSE)
    }
    id_values <- switch(type,
      exposure = sub$S, states = as.character(sub$state), treatment = sub$D)
    names(id_values) <- as.character(sub$unit_id)
    categorical <- type == "states" || type == "treatment"
  }
  if (type == "support" &&
      any(!(names(id_values) %in% as.character(map$receiver_ids)))) {
    stop("Some support-value IDs are not receivers in W.", call. = FALSE)
  }
  pos <- match(geo_ids, names(id_values))
  mapped_values <- unname(id_values[pos])
  if (categorical) {
    mapped_values <- as.character(mapped_values)
    mapped_values <- factor(mapped_values,
      levels = if (type == "states") c("00", "01", "10", "11") else c("0", "1"))
  } else {
    mapped_values <- as.numeric(mapped_values)
  }
  output <- spatial
  output$spdid_value <- mapped_values
  nonmapped <- setdiff(names(id_values), geo_ids)
  extra <- setdiff(geo_ids, names(id_values))
  attr(output, "spdid_join") <- list(
    missing_geometry_ids = nonmapped,
    geometry_without_values = extra,
    n_geometry_rows = nrow(spatial),
    n_matched = sum(!is.na(pos)))
  if (length(nonmapped)) {
    warning(length(nonmapped), " receiver(s) with values have no map geometry; ",
            "inspect attr(result, 'spdid_join').", call. = FALSE)
  }
  if (!draw) return(output)
  if (is.null(main)) {
    main <- paste0("spdid: ", type,
      if (!is.null(time) && type %in% c("states", "treatment", "exposure"))
        paste0(" (", as.character(time), ")") else "")
  }

  is_point <- all(as.character(sf::st_geometry_type(output)) == "POINT")
  if (categorical) {
    pal <- if (type == "states") c("#D9D9D9", "#4393C3", "#FDAE61", "#7B3294") else
      c("#D9D9D9", "#D73027")
    cidx <- as.integer(output$spdid_value)
    colors <- rep("#EFEFEF", nrow(output))
    colors[!is.na(cidx)] <- pal[cidx[!is.na(cidx)]]
    labels <- levels(output$spdid_value)
  } else {
    pal <- grDevices::colorRampPalette(c("#FFFFCC", "#FD8D3C", "#800026"))(6L)
    valid <- is.finite(output$spdid_value)
    colors <- rep("#EFEFEF", nrow(output))
    if (any(valid)) {
      vrange <- range(output$spdid_value[valid])
      if (vrange[1L] == vrange[2L]) {
        colors[valid] <- pal[3L]
      } else {
        breaks <- seq(vrange[1L], vrange[2L], length.out = 7L)
        bin <- pmin(6L, findInterval(output$spdid_value[valid], breaks,
                                    all.inside = TRUE))
        colors[valid] <- pal[bin]
      }
    }
  }
  if (is_point) {
    graphics::plot(sf::st_geometry(output), col = colors, pch = 16L, main = main)
  } else {
    graphics::plot(sf::st_geometry(output), col = colors,
                   border = "#666666", main = main)
  }
  if (categorical) {
    if (is_point) {
      graphics::legend("topright", legend = labels, col = pal, pch = 16L,
                       bty = "n", cex = 0.85)
    } else {
      graphics::legend("topright", legend = labels, fill = pal,
                       bty = "n", cex = 0.85)
    }
  } else if (any(is.finite(output$spdid_value))) {
    v <- output$spdid_value[is.finite(output$spdid_value)]
    graphics::legend("topright", legend = sprintf("Range: %.3g-%.3g", min(v), max(v)),
                     bty = "n", cex = 0.8)
  }
  invisible(output)
}
