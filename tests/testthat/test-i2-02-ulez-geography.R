# This validation is opt-in. The ULEZ raw data are not distributed with spdid.
# It checks W from 3 km receiver-receiver station distances, not policy polygons.

test_that("ULEZ 3-km station W matches an independent projected-distance calculation", {
  skip_if_not_installed("sf")
  skip_if_not_installed("Matrix")
  root <- Sys.getenv("SPDID_ULEZ_DATA_DIR", unset = "")
  skip_if(root == "", "Set SPDID_ULEZ_DATA_DIR for empirical W validation")
  panel_file <- file.path(root, "laqn_full_monthly_no2_2016_2024.csv")
  assignment_file <- file.path(root, "laqn_station_ulez_assignment.csv")
  skip_if(!file.exists(panel_file) || !file.exists(assignment_file),
          "ULEZ panel or station metadata not available")

  panel <- utils::read.csv(panel_file, stringsAsFactors = FALSE)
  assignment <- utils::read.csv(assignment_file, stringsAsFactors = FALSE)
  names(panel) <- tolower(trimws(names(panel)))
  names(assignment) <- tolower(trimws(names(assignment)))
  expect_true(all(c("code", "month") %in% names(panel)))
  expect_true(all(c("code", "latitude", "longitude") %in% names(assignment)))
  panel$code <- toupper(trimws(as.character(panel$code)))
  assignment$code <- toupper(trimws(as.character(assignment$code)))
  assignment <- assignment[!duplicated(assignment$code), , drop = FALSE]
  ids <- sort(unique(panel$code))
  stations <- assignment[match(ids, assignment$code), , drop = FALSE]
  expect_false(anyNA(stations$code))
  stations$latitude <- as.numeric(stations$latitude)
  stations$longitude <- as.numeric(stations$longitude)
  expect_true(all(is.finite(stations$latitude) & is.finite(stations$longitude)))
  points <- sf::st_as_sf(stations, coords = c("longitude", "latitude"),
                         crs = 4326, remove = FALSE)

  map <- exposure_map(geometry = points, geometry_id = "code",
                      method = "distance", cutoff = 3000, metric_crs = 27700,
                      mechanism = "station-to-station geographic proximity",
                      justification = "Canonical 3 km ULEZ benchmark")
  projected <- sf::st_transform(points, 27700)
  # EPSG:27700 distances are in metres. Drop the units class explicitly
  # for independent numeric comparisons while retaining matrix dimensions.
  distances <- sf::st_distance(projected)
  dist_m <- matrix(as.numeric(distances), nrow = length(ids), ncol = length(ids))
  reference <- 1 * (dist_m > 0 & dist_m <= 3000)
  diag(reference) <- 0
  positive <- rowSums(reference) > 0
  reference[positive, ] <- reference[positive, , drop = FALSE] /
    rowSums(reference)[positive]

  expect_equal(length(ids), 129L)
  expect_equal(unname(as.matrix(map$W)), unname(reference), tolerance = 1e-12)
  expect_true(validate_exposure_map(map))
})
