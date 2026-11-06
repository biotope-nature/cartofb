library(testthat)
library(ggplot2)

test_that(".ofb_colors defines the expected palettes", {
  expect_type(.ofb_colors, "list")
  expect_setequal(
    names(.ofb_colors),
    c("blues", "greens", "browns", "red2yellow", "qual")
  )
  expect_true(all(vapply(.ofb_colors, is.character, logical(1))))
})

test_that("pal_ofb returns a function producing the first n colours", {
  pal <- pal_ofb("qual")
  expect_type(pal, "closure")

  expect_equal(pal(1), .ofb_colors$qual[1])
  expect_equal(pal(4), .ofb_colors$qual[1:4])
  expect_equal(pal(length(.ofb_colors$qual)), .ofb_colors$qual)
})

test_that("pal_ofb defaults to the red2yellow palette", {
  pal <- pal_ofb()
  expect_equal(pal(4), .ofb_colors$red2yellow)
})

test_that("pal_ofb reverses colours when direction is -1", {
  pal <- pal_ofb("qual", direction = -1)
  expect_equal(pal(length(.ofb_colors$qual)), rev(.ofb_colors$qual))
})

test_that("pal_ofb shifts colours circularly with offset", {
  pal <- pal_ofb("qual", offset = 2)
  shifted <- c(.ofb_colors$qual[-(1:2)], .ofb_colors$qual[1:2])
  expect_equal(pal(length(.ofb_colors$qual)), shifted)
})

test_that("pal_ofb errors when requesting more colours than available", {
  pal <- pal_ofb("qual")
  expect_error(pal(length(.ofb_colors$qual) + 1))
})

test_that("pal_ofb errors on an unknown palette name", {
  expect_error(pal_ofb("not-a-palette"))
})

test_that("scale_colour_ofb_c returns a continuous colour scale", {
  sc <- scale_colour_ofb_c()
  expect_s3_class(sc, "ScaleContinuous")
  expect_equal(sc$aesthetics, "colour")
})

test_that("scale_fill_ofb_c returns a continuous fill scale", {
  sc <- scale_fill_ofb_c()
  expect_s3_class(sc, "ScaleContinuous")
  expect_equal(sc$aesthetics, "fill")
})

test_that("scale_colour_ofb_d returns a discrete colour scale", {
  sc <- scale_colour_ofb_d()
  expect_s3_class(sc, "ScaleDiscrete")
  expect_equal(sc$aesthetics, "colour")
})

test_that("scale_fill_ofb_d returns a discrete fill scale", {
  sc <- scale_fill_ofb_d()
  expect_s3_class(sc, "ScaleDiscrete")
  expect_equal(sc$aesthetics, "fill")
})

test_that("the first positional argument sets the legend title", {
  scales <- list(
    scale_colour_ofb_c("Titre"),
    scale_fill_ofb_c("Titre"),
    scale_colour_ofb_d("Titre"),
    scale_fill_ofb_d("Titre")
  )
  for (sc in scales) expect_equal(sc$name, "Titre")

  expect_equal(scale_fill_ofb_c("Titre", transform = "log10")$name, "Titre")
  expect_s3_class(scale_fill_ofb_c()$name, "waiver")
})

test_that("legend title is rendered in the built plot", {
  df <- data.frame(x = 1:4, y = 1:4, v = c(1, 10, 100, 1000))
  p <- ggplot(df, aes(x, y, fill = v)) +
    geom_point(shape = 21) +
    scale_fill_ofb_c("Densité", transform = "log10")
  expect_equal(ggplot_build(p)$plot$scales$get_scales("fill")$name, "Densité")
})

test_that("discrete scales can be added to a ggplot without error", {
  df <- data.frame(x = 1:4, y = 1:4, grp = letters[1:4])
  p <- ggplot(df, aes(x, y, colour = grp)) +
    geom_point() +
    scale_colour_ofb_d()

  expect_s3_class(ggplot_build(p), "ggplot_built")
})
