library(testthat)
library(sf)

test_that("bbox_has_sea detects sea/ocean near the coast", {
  bbox_coast <- st_bbox(c(xmin = -4.8, ymin = 47.5, xmax = -3.5, ymax = 48.8), crs = 4326)
  expect_true(bbox_has_sea(bbox_coast))
})

test_that("bbox_has_sea returns FALSE for a fully inland bbox", {
  bbox_inland <- st_bbox(c(xmin = 3.0, ymin = 45.0, xmax = 4.0, ymax = 46.0), crs = 4326)
  expect_false(bbox_has_sea(bbox_inland))
})

test_that("bbox_has_sea returns TRUE for a bbox entirely at sea", {
  bbox_open_sea <- st_bbox(c(xmin = -20, ymin = 40, xmax = -15, ymax = 45), crs = 4326)
  expect_true(bbox_has_sea(bbox_open_sea))
})

test_that("bbox_has_sea accepts a min_area threshold to ignore negligible intersections", {
  bbox_coast <- st_bbox(c(xmin = -4.8, ymin = 47.5, xmax = -3.5, ymax = 48.8), crs = 4326)
  expect_true(bbox_has_sea(bbox_coast, min_area = 0))
  expect_false(suppressWarnings(bbox_has_sea(bbox_coast, min_area = 1e12)))
})

test_that("bbox_has_sea warns when sea exceeds max_sea_share but is below min_area", {
  # ~47 % of this box is sea
  bbox_coast <- st_bbox(c(xmin = -4.8, ymin = 47.5, xmax = -3.5, ymax = 48.8), crs = 4326)
  expect_warning(
    res <- bbox_has_sea(bbox_coast, min_area = 1e12),
    "occupe"
  )
  expect_false(res)
  expect_no_warning(bbox_has_sea(bbox_coast, min_area = 1e12, max_sea_share = 0.9))
  expect_no_warning(bbox_has_sea(bbox_coast))
})

test_that("bbox_has_sea ignores a sliver of sea by default but not with min_area = 0", {
  # Inland bbox whose northern edge only just reaches the Channel coast
  bbox_sliver <- st_bbox(c(xmin = -3.6, ymin = 48.3, xmax = -3.4, ymax = 48.80), crs = 4326)
  expect_true(bbox_has_sea(bbox_sliver, min_area = 0))
  expect_false(bbox_has_sea(bbox_sliver))
})

test_that("bbox_has_sea works with a bbox lacking an explicit CRS", {
  bbox_no_crs <- st_bbox(c(xmin = 3.0, ymin = 45.0, xmax = 4.0, ymax = 46.0))
  expect_message(result <- bbox_has_sea(bbox_no_crs), "CRS")
  expect_false(result)
})

test_that("bbox_has_sea works regardless of the input CRS", {
  bbox_coast_2154 <- st_bbox(c(xmin = -4.8, ymin = 47.5, xmax = -3.5, ymax = 48.8), crs = 4326) |>
    st_as_sfc() |>
    st_transform(2154) |>
    st_bbox()
  expect_true(bbox_has_sea(bbox_coast_2154))
})

test_that("annotation_scales_ofb omits the nautical scale bar when nautical = FALSE", {
  scales <- annotation_scales_ofb(nautical = FALSE)

  expect_type(scales, "list")
  expect_named(scales, "km")
})

test_that("bbox_has_sea handles overseas territories (small islands in the land mask)", {
  # Inland boxes on islands absent from coarser (1:110m) land data
  inland <- list(
    reunion = c(xmin = 55.40, ymin = -21.15, xmax = 55.60, ymax = -21.00),
    mayotte = c(xmin = 45.12, ymin = -12.92, xmax = 45.17, ymax = -12.85),
    basse_terre = c(xmin = -61.75, ymin = 16.05, xmax = -61.65, ymax = 16.20),
    martinique = c(xmin = -61.05, ymin = 14.65, xmax = -60.95, ymax = 14.75),
    tahiti = c(xmin = -149.55, ymin = -17.70, xmax = -149.45, ymax = -17.60)
  )
  for (nm in names(inland)) {
    expect_false(bbox_has_sea(st_bbox(inland[[nm]], crs = 4326)), label = nm)
  }

  # Whole island and its surroundings: sea is present
  reunion_island <- st_bbox(
    c(xmin = 55.2, ymin = -21.4, xmax = 55.85, ymax = -20.85), crs = 4326
  )
  expect_true(bbox_has_sea(reunion_island))
})

test_that(".densified_bbox_polygon returns a closed, valid polygon matching the bbox", {
  bbox <- st_bbox(
    c(xmin = 100000, ymin = 6100000, xmax = 1100000, ymax = 7100000), crs = 2154
  )
  poly <- cartofb:::.densified_bbox_polygon(bbox, n = 10)

  expect_equal(nrow(st_coordinates(poly)), 4 * 10 + 1)
  expect_true(st_is_valid(poly))
  expect_equal(st_crs(poly), st_crs(bbox))
  expect_equal(unname(st_bbox(poly)), unname(bbox))
})

test_that("bbox edges are densified before reprojection to EPSG:4326", {
  # Large Lambert-93 box: its top edge curves in lon/lat, so the northern
  # extent exceeds what the 4 corners alone suggest.
  bbox <- st_bbox(
    c(xmin = 100000, ymin = 6100000, xmax = 1100000, ymax = 7100000), crs = 2154
  )
  corners_only <- st_bbox(st_transform(st_as_sfc(bbox), 4326))
  densified <- st_bbox(st_transform(cartofb:::.densified_bbox_polygon(bbox), 4326))

  expect_gt(densified[["ymax"]], corners_only[["ymax"]])
})

test_that("bbox_has_sea restores the s2 setting whatever its initial value", {
  bbox_coast <- st_bbox(c(xmin = -4.8, ymin = 47.5, xmax = -3.5, ymax = 48.8), crs = 4326)

  for (s2_state in c(TRUE, FALSE)) {
    old <- suppressMessages(sf_use_s2(s2_state))
    expect_true(bbox_has_sea(bbox_coast))
    expect_identical(sf_use_s2(), s2_state)
    suppressMessages(sf_use_s2(old))
  }
})

test_that("bbox_has_sea returns TRUE for an open-sea bbox smaller than min_area", {
  # ~25 km2 entirely at sea
  tiny_open_sea <- st_bbox(
    c(xmin = -20, ymin = 40, xmax = -19.94, ymax = 40.04), crs = 4326
  )
  expect_true(bbox_has_sea(tiny_open_sea))
})

test_that("bbox_has_sea falls back to TRUE with a message when the computation fails", {
  local_mocked_bindings(
    .sea_areas_km2 = function(...) stop("TopologyException")
  )
  bbox_coast <- st_bbox(c(xmin = -4.8, ymin = 47.5, xmax = -3.5, ymax = 48.8), crs = 4326)

  expect_message(res <- bbox_has_sea(bbox_coast), "TopologyException")
  expect_true(res)
  expect_identical(sf_use_s2(), TRUE)
})
