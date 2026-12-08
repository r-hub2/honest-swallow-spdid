# Gate I2-02: geospatial functionality is optional.

.geo_test_points <- function() {
  sf::st_as_sf(
    data.frame(id = c("A", "B", "C"), x = c(0, 2000, 4000), y = c(0, 0, 0)),
    coords = c("x", "y"), crs = 27700)
}

.geo_test_polygons <- function() {
  poly <- function(x0, y0, x1, y1) sf::st_polygon(list(rbind(
    c(x0, y0), c(x1, y0), c(x1, y1), c(x0, y1), c(x0, y0))))
  sf::st_sf(id = c("A", "B", "C"), geometry = sf::st_sfc(
    poly(0, 0, 1, 1), poly(1, 0, 2, 1), poly(1, 1, 2, 2), crs = 27700))
}

test_that("a 3-km distance mapping respects IDs, zero diagonal and normalized rows", {
  skip_if_not_installed("sf")
  skip_if_not_installed("Matrix")
  p <- .geo_test_points()
  m <- exposure_map(geometry = p, geometry_id = "id", method = "distance",
                    cutoff = 3000, mechanism = "local contact",
                    justification = "Known 3km radius in metric CRS")
  expect_s3_class(m, "exposure_map")
  expect_equal(as.numeric(m$W[1, ]), c(0, 1, 0))
  expect_equal(as.numeric(m$W[2, ]), c(0.5, 0, 0.5))
  expect_equal(as.numeric(m$W[3, ]), c(0, 1, 0))
  expect_equal(as.numeric(m$W_raw[2, ]), c(1, 0, 1))
  expect_equal(as.character(m$receiver_ids), c("A", "B", "C"))
  expect_true(validate_exposure_map(m))
})

test_that("distance band lower bound is exclusive and input geometry is untouched", {
  skip_if_not_installed("sf")
  skip_if_not_installed("Matrix")
  p <- .geo_test_points(); original <- p
  m <- exposure_map(geometry = p, geometry_id = "id", method = "distance_band",
                    lower = 2000, cutoff = 4500, mechanism = "spatial ring",
                    justification = "Band example", normalization = "none")
  expect_equal(as.numeric(m$W_raw[1, ]), c(0, 0, 1))
  expect_equal(as.numeric(m$W_raw[2, ]), c(0, 0, 0))
  expect_equal(as.numeric(m$W_raw[3, ]), c(1, 0, 0))
  expect_identical(p, original)
})

test_that("queen and rook contiguity respect corner-only neighbors", {
  skip_if_not_installed("sf")
  skip_if_not_installed("spdep")
  skip_if_not_installed("Matrix")
  p <- .geo_test_polygons()
  q <- exposure_map(geometry = p, geometry_id = "id", method = "contiguity",
                    criterion = "queen", mechanism = "polygon adjacency",
                    justification = "Topology comparison", normalization = "none")
  r <- exposure_map(geometry = p, geometry_id = "id", method = "contiguity",
                    criterion = "rook", mechanism = "polygon adjacency",
                    justification = "Topology comparison", normalization = "none")
  expect_equal(as.numeric(q$W_raw[1, ]), c(0, 1, 1))
  expect_equal(as.numeric(r$W_raw[1, ]), c(0, 1, 0))
})

test_that("k nearest and distance decay yield separately specified weights", {
  skip_if_not_installed("sf")
  skip_if_not_installed("Matrix")
  p <- .geo_test_points()
  m <- exposure_map(geometry = p, geometry_id = "id", method = "k_nearest",
                    k = 1, mechanism = "nearest source",
                    justification = "Explicit k=1", normalization = "none")
  expect_equal(as.numeric(Matrix::rowSums(m$W_raw)), rep(1, 3))
  decay <- exposure_map(geometry = p, geometry_id = "id", method = "distance_decay",
                        cutoff = 4500, power = 1, offset = 1,
                        mechanism = "distance decay",
                        justification = "Specified inverse-distance function",
                        normalization = "none")
  expect_true(as.numeric(decay$W_raw[1, 2]) > as.numeric(decay$W_raw[1, 3]))
})

test_that("a pre-existing W is never rebuilt even if sf geometry is present", {
  skip_if_not_installed("sf")
  p <- .geo_test_points()
  w <- matrix(c(0, 4, 0, 0, 0, 2, 0, 0, 0), 3, byrow = TRUE)
  before <- w
  m <- exposure_map(W = w, receiver_ids = p$id, source_ids = p$id,
                    geometry = p, geometry_id = "id",
                    mechanism = "provided source connections",
                    justification = "Keep original W", normalization = "none")
  expect_identical(m$W_raw, before)
  expect_error(exposure_map(W = w, receiver_ids = p$id, source_ids = p$id,
                            geometry = p, geometry_id = "id", method = "distance",
                            cutoff = 3000, mechanism = "wrong",
                            justification = "Should fail"), "authoritative")
})

test_that("geographic W can be rectangular with distinct source points", {
  skip_if_not_installed("sf")
  skip_if_not_installed("Matrix")
  rx <- sf::st_as_sf(data.frame(id = c("A", "B"), x = c(0, 8000), y = 0),
                     coords = c("x", "y"), crs = 27700)
  sx <- sf::st_as_sf(data.frame(id = c("X", "Y"), x = c(2000, 50000), y = 0),
                     coords = c("x", "y"), crs = 27700)
  m <- exposure_map(geometry = rx, geometry_id = "id", source_geometry = sx,
                    source_geometry_id = "id", method = "distance",
                    cutoff = 3000, mechanism = "supplier distance",
                    justification = "Rectangular source network")
  expect_equal(dim(m$W), c(2, 2))
  expect_equal(as.numeric(m$W[1, ]), c(1, 0))
  expect_equal(as.numeric(m$W[2, ]), c(0, 0))
})

test_that("invalid geography and missing metric CRS are rejected explicitly", {
  skip_if_not_installed("sf")
  p <- .geo_test_points()
  expect_error(exposure_map(geometry = p, geometry_id = "missing",
                            method = "distance", cutoff = 3000,
                            mechanism = "distance", justification = "ID check"),
               "missing")
  ll <- sf::st_transform(p, 4326)
  expect_error(exposure_map(geometry = ll, geometry_id = "id",
                            method = "distance", cutoff = 3000,
                            mechanism = "distance", justification = "CRS check"),
               "projected CRS")
  expect_s3_class(exposure_map(geometry = ll, geometry_id = "id", metric_crs = 27700,
                     method = "distance", cutoff = 3000,
                     mechanism = "distance", justification = "Metric transform"),
                  "exposure_map")
})

test_that("static maps use ID matching and expose join diagnostics", {
  skip_if_not_installed("sf")
  skip_if_not_installed("Matrix")
  p <- .geo_test_points()
  m <- exposure_map(geometry = p, geometry_id = "id", method = "distance",
                    cutoff = 3000, mechanism = "distance",
                    justification = "Mapping test")
  d <- data.frame(id = c("C", "A", "B"), period = c(2020L, 2020L, 2020L),
                  D = c(1, 0, 0))
  a <- add_exposure(exposure_design(d, "id", "period", "D"), m)
  mapped <- plot_exposure_map(a, type = "states", draw = FALSE)
  expect_s3_class(mapped, "sf")
  expect_equal(as.character(mapped$spdid_value), c("00", "01", "10"))
  expect_equal(attr(mapped, "spdid_join")$n_matched, 3)
  cx <- plot_exposure_map(m, type = "connectivity", draw = FALSE)
  expect_equal(cx$spdid_value, c(1, 2, 1))
  expect_error(plot_exposure_map(a, type = "support", draw = FALSE), "named")
  zz <- plot_exposure_map(a, type = "support", values = c(A = 0.2, B = 0.3, C = 0.5),
                          draw = FALSE)
  expect_equal(zz$spdid_value, c(0.2, 0.3, 0.5))
})

test_that("previously supplied W works without geographic packages", {
  w <- matrix(c(0, 1, 1, 0), 2)
  m <- exposure_map(w, c("A", "B"), c("A", "B"), mechanism = "provided",
                    justification = "No spatial inputs")
  expect_null(m$geometry)
  expect_equal(as.numeric(m$W[1, ]), c(0, 1))
})

test_that("multi-period map requires explicit time and does not modify mapping", {
  skip_if_not_installed("sf")
  skip_if_not_installed("Matrix")
  p <- .geo_test_points()
  m <- exposure_map(geometry = p, geometry_id = "id", method = "distance",
                    cutoff = 3000, mechanism = "distance",
                    justification = "Time selection test")
  original_W <- m$W
  dd <- expand.grid(id = c("A", "B", "C"), year = 2020:2021,
                    KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  dd$D <- as.integer(dd$id == "A" & dd$year == 2021)
  d <- add_exposure(exposure_design(dd, "id", "year", "D"), m)
  expect_error(plot_exposure_map(d, draw = FALSE), "Select a single")
  z <- plot_exposure_map(d, type = "exposure", time = 2021, draw = FALSE)
  expect_equal(nrow(z), 3)
  expect_identical(d$exposure$map$W, original_W)
})

test_that("unused geography arguments are not silently accepted", {
  skip_if_not_installed("sf")
  p <- .geo_test_points()
  expect_error(exposure_map(geometry = p, geometry_id = "id",
                            method = "distance", cutoff = 3000, k = 2,
                            mechanism = "distance", justification = "Invalid k"),
               "applies only")
  expect_error(exposure_map(geometry = p, geometry_id = "id",
                            method = "k_nearest", k = 1, cutoff = 3000,
                            mechanism = "k nearest", justification = "Invalid cutoff"),
               "not used")
})
