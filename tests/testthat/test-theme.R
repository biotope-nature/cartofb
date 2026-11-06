library(testthat)
library(ggplot2)

test_that("theme_ofb returns a ggplot2 theme object", {
  th <- theme_ofb(verbose = 0)
  expect_s3_class(th, "theme")
})

test_that("theme_ofb removes axis titles, ticks and text", {
  th <- theme_ofb(verbose = 0)

  expect_true(inherits(th$axis.title, "element_blank"))
  expect_true(inherits(th$axis.text, "element_blank"))
  expect_true(inherits(th$axis.ticks, "element_blank"))
  expect_true(inherits(th$panel.grid, "element_blank"))
})

test_that("theme_ofb uses the OFB primary colour for text", {
  th <- theme_ofb(verbose = 0)
  expect_equal(th$text$colour, .ofb_colors$blues[1])
})

test_that("theme_ofb applies the Marianne font family when showtext is active", {
  showtext::showtext_auto()
  withr::defer(showtext::showtext_auto(FALSE))

  expect_equal(theme_ofb(verbose = 0)$text$family, "Marianne")
})

test_that("theme_ofb keeps the default font family when showtext is inactive", {
  showtext::showtext_auto(FALSE)

  expect_equal(theme_ofb(verbose = 0)$text$family, "")
})

test_that("theme_ofb keeps the default font family when Marianne is missing", {
  showtext::showtext_auto()
  withr::defer(showtext::showtext_auto(FALSE))
  local_mocked_bindings(
    font_families = function() c("sans", "serif"),
    .package = "sysfonts"
  )

  expect_equal(theme_ofb(verbose = 0)$text$family, "")
})

test_that("theme_ofb can be added to a ggplot without error", {
  df <- data.frame(x = 1:3, y = 1:3)
  p <- ggplot(df, aes(x, y)) +
    geom_point() +
    theme_ofb(verbose = 0)

  expect_s3_class(ggplot_build(p), "ggplot_built")
})

test_that("theme_ofb warns when the Marianne font is missing", {
  local_mocked_bindings(
    font_families = function() c("sans", "serif"),
    .package = "sysfonts"
  )

  expect_message(theme_ofb(verbose = 1), "Marianne")
})
