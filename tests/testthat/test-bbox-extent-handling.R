library(testthat)
library(sf)
library(ggplot2)

test_that("bbox_aspect calculates correct aspect ratio", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 5), crs = 4326)
  expect_equal(bbox_aspect(bbox), 0.5)

  bbox_square <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 10), crs = 4326)
  expect_equal(bbox_aspect(bbox_square), 1)

  bbox_tall <- st_bbox(c(xmin = 0, ymin = 0, xmax = 5, ymax = 10), crs = 4326)
  expect_equal(bbox_aspect(bbox_tall), 2)
})

test_that("bbox_center calculates correct center point", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)
  center <- bbox_center(bbox)

  expect_named(center, c("x", "y"))
  expect_equal(center[["x"]], 5)
  expect_equal(center[["y"]], 4)

  bbox_neg <- st_bbox(c(xmin = -10, ymin = -5, xmax = 10, ymax = 5), crs = 4326)
  center_neg <- bbox_center(bbox_neg)
  expect_equal(center_neg[["x"]], 0)
  expect_equal(center_neg[["y"]], 0)
})

test_that("bbox_dims calculates correct dimensions", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)
  dims <- bbox_dims(bbox)

  expect_named(dims, c("width", "height"))
  expect_equal(dims[["width"]], 10)
  expect_equal(dims[["height"]], 8)

  dims_half <- bbox_dims(bbox, half = TRUE)
  expect_equal(dims_half[["width"]], 5)
  expect_equal(dims_half[["height"]], 4)
})

test_that("bbox_with_aspect expands bbox correctly", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)

  bbox_square <- bbox_with_aspect(bbox, aspect = 1, method = "expand")
  new_aspect <- bbox_aspect(bbox_square)
  expect_equal(new_aspect, 1, tolerance = 1e-10)

  new_center <- bbox_center(bbox_square)
  old_center <- bbox_center(bbox)
  expect_equal(new_center[["x"]], old_center[["x"]])
  expect_equal(new_center[["y"]], old_center[["y"]])

  expect_gte(st_bbox(bbox_square)["xmax"] - st_bbox(bbox_square)["xmin"], 10)
  expect_gte(st_bbox(bbox_square)["ymax"] - st_bbox(bbox_square)["ymin"], 8)
})

test_that("bbox_with_aspect shrinks bbox correctly", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)

  bbox_square <- bbox_with_aspect(bbox, aspect = 1, method = "shrink")
  new_aspect <- bbox_aspect(bbox_square)
  expect_equal(new_aspect, 1, tolerance = 1e-10)

  new_center <- bbox_center(bbox_square)
  old_center <- bbox_center(bbox)
  expect_equal(new_center[["x"]], old_center[["x"]])
  expect_equal(new_center[["y"]], old_center[["y"]])

  expect_lte(st_bbox(bbox_square)["xmax"] - st_bbox(bbox_square)["xmin"], 10)
  expect_lte(st_bbox(bbox_square)["ymax"] - st_bbox(bbox_square)["ymin"], 8)
})

test_that("bbox_with_aspect errors on invalid aspect", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)

  expect_error(bbox_with_aspect(bbox, aspect = 0))
  expect_error(bbox_with_aspect(bbox, aspect = -1))
})

test_that("bbox_with_aspect handles CRS transformation", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)

  bbox_transformed <- bbox_with_aspect(bbox, aspect = 1, crs = 4326)
  expect_equal(st_crs(bbox_transformed), st_crs(4326))
})

test_that("bbox_from_plot extracts bbox sfc from ggplot with geom_sf", {
  nc <- st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
  p <- ggplot(nc) + geom_sf()

  bbox_result <- bbox_from_plot(p)

  expect_s3_class(bbox_result, "sfc_POLYGON")
  expect_equal(st_crs(bbox_result), st_crs(4326))
})

test_that("bbox_from_plot handles custom CRS", {
  nc <- st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
  p <- ggplot(nc) + geom_sf()

  bbox_result <- bbox_from_plot(p, crs = 3857)

  expect_equal(st_crs(bbox_result), st_crs(3857))
})

test_that("bbox_from_plot handles coord_sf with specified CRS", {
  nc <- st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
  p <- ggplot(nc) + geom_sf() + coord_sf(crs = 3857)

  bbox_result <- bbox_from_plot(p, crs = 4326)

  expect_s3_class(bbox_result, "sfc_POLYGON")
  expect_equal(st_crs(bbox_result), st_crs(4326))
})

test_that("bbox_main_map uses default aspect when NULL", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)

  suppressMessages({
    result <- bbox_main_map(bbox, aspect = NULL, verbose = 0)
  })

  expect_s3_class(result, "sfc_POLYGON")
})

test_that("bbox_main_map respects custom aspect", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)

  result <- bbox_main_map(bbox, aspect = 1.5, verbose = 0)

  expect_equal(bbox_aspect(result), 1.5, tolerance = 1e-10)
})

test_that("bbox_locator_map creates larger bbox", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326) |>
    st_as_sfc()

  result <- bbox_locator_map(bbox, zoomout = 2, verbose = 0)

  expect_s3_class(result, "sfc_POLYGON")

  original_area <- st_area(bbox)
  locator_area <- st_area(result)
  expect_gt(as.numeric(locator_area), as.numeric(original_area))
})

test_that("bbox_locator_map errors on invalid zoomout", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)

  expect_error(bbox_locator_map(bbox, zoomout = 1, verbose = 0))
  expect_error(bbox_locator_map(bbox, zoomout = 0.5, verbose = 0))
})

test_that("bbox_locator_map respects aspect ratio", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326) |>
    st_as_sfc()

  result <- bbox_locator_map(bbox, aspect = 1, zoomout = 2, verbose = 0)

  expect_equal(bbox_aspect(result), 1, tolerance = 1e-10)
})

test_that("bbox_*_map derive their aspect from the default layout", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326) |>
    st_as_sfc()
  l <- .ofb_layouts$`a3-landscape`

  expect_equal(
    bbox_aspect(bbox_main_map(bbox, verbose = 0)),
    unname(l$main_map["height"] / l$main_map["width"]),
    tolerance = 1e-10
  )
  expect_equal(
    bbox_aspect(bbox_locator_map(bbox, verbose = 0)),
    unname(l$locator_map["height"] / l$locator_map["width"]),
    tolerance = 1e-10
  )
})

test_that("bbox_*_map honour a custom layout, and aspect overrides it", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326) |>
    st_as_sfc()
  fake <- list(
    "fake" = list(
      main_map = c(x = 0, y = 0, width = 100, height = 150),
      locator_map = c(x = 0, y = 0, width = 50, height = 100)
    )
  )
  testthat::local_mocked_bindings(.ofb_layouts = fake)

  expect_equal(bbox_aspect(bbox_main_map(bbox, layout = "fake", verbose = 0)), 1.5, tolerance = 1e-10)
  expect_equal(bbox_aspect(bbox_locator_map(bbox, layout = "fake", verbose = 0)), 2, tolerance = 1e-10)
  expect_equal(bbox_aspect(bbox_main_map(bbox, aspect = 1, layout = "fake", verbose = 0)), 1, tolerance = 1e-10)
})

test_that("bbox_*_map error on an unknown layout", {
  bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326) |>
    st_as_sfc()
  expect_error(bbox_main_map(bbox, layout = "nope", verbose = 0), "inconnue")
  expect_error(bbox_locator_map(bbox, layout = c("a", "b"), verbose = 0), "inconnue")
})
