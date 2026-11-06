library(testthat)
library(grid)
library(ggplot2)

test_that("north_arrow_ofb returns a grob with OFB styling applied", {
  g <- north_arrow_ofb()
  expect_s3_class(g, "gList")
})

test_that("north_arrow_ofb forwards custom colours", {
  g1 <- north_arrow_ofb()
  g2 <- north_arrow_ofb(text_col = "red")
  expect_s3_class(g2, "gList")
  expect_false(identical(g1, g2))
})

test_that("annotation_north_arrow_ofb returns a ggplot2 layer", {
  layer <- annotation_north_arrow_ofb()
  expect_s3_class(layer, "Layer")
})

test_that("annotation_north_arrow_ofb can be added to a ggplot without error", {
  cities <- data.frame(x = -63.58595, y = 44.64862)
  p <- ggplot(cities) +
    ggspatial::geom_spatial_point(aes(x, y), crs = 4326) +
    annotation_north_arrow_ofb() +
    coord_sf(crs = 4326)

  expect_s3_class(ggplot_build(p), "ggplot_built")
})

test_that("annotation_scales_ofb returns km and nmi scale layers", {
  scales <- annotation_scales_ofb()

  expect_type(scales, "list")
  expect_named(scales, c("km", "nmi"))
  expect_s3_class(scales[["km"]], "Layer")
  expect_s3_class(scales[["nmi"]], "Layer")
})

test_that("annotation_scales_ofb can be added to a ggplot without error", {
  cities <- data.frame(x = -63.58595, y = 44.64862)
  p <- ggplot(cities) +
    ggspatial::geom_spatial_point(aes(x, y), crs = 4326) +
    annotation_scales_ofb() +
    coord_sf(crs = 4326)

  expect_s3_class(ggplot_build(p), "ggplot_built")
})
