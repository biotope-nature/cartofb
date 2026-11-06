library(testthat)

test_that("load_Marianne_font registers the Marianne family", {
  out <- load_Marianne_font(default = FALSE, verbose = 0)

  expect_null(out)
  expect_true("Marianne" %in% sysfonts::font_families())
})

test_that("load_Marianne_font accepts a custom font path", {
  path <- system.file("fonts/Marianne", package = "cartofb")

  expect_no_error(
    load_Marianne_font(default = FALSE, path = path, verbose = 0)
  )
})

test_that("showtext_null_device opens a device that knows the Marianne family", {
  showtext::showtext_auto(FALSE)
  showtext_null_device(width = 6, height = 6)
  withr::defer(grDevices::dev.off())

  label <- grid::textGrob("Ag", gp = grid::gpar(fontfamily = "Marianne"))
  expect_no_warning(
    grid::convertHeight(grid::grobDescent(label), "cm", valueOnly = TRUE)
  )
})

test_that("load_Marianne_font sets showtext options when set as default", {
  old_dpi <- showtext::showtext_opts()$dpi
  on.exit(showtext::showtext_auto(FALSE), add = TRUE)
  on.exit(showtext::showtext_opts(dpi = old_dpi), add = TRUE)

  expect_no_error(load_Marianne_font(default = TRUE, verbose = 0))
  expect_equal(showtext::showtext_opts()$dpi, 300)

  load_Marianne_font(default = TRUE, dpi = 150, verbose = 0)
  expect_equal(showtext::showtext_opts()$dpi, 150)
})
