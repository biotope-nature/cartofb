library(testthat)
library(ggplot2)

simple_plot <- function(family = "Marianne") {
  ggplot(data.frame(x = 1:3, y = 1:3), aes(x, y)) +
    geom_point() +
    labs(title = "Titre test") +
    theme(text = element_text(family = family))
}

# PNG dimensions are stored as big-endian 32-bit integers in the IHDR chunk
png_size <- function(path) {
  bytes <- as.integer(readBin(path, "raw", n = 24))
  c(
    width = sum(bytes[17:20] * 256^(3:0)),
    height = sum(bytes[21:24] * 256^(3:0))
  )
}

test_that("save_ofb_map takes the export dimensions from the layout", {
  file <- withr::local_tempfile(fileext = ".png")

  save_ofb_map(simple_plot(), file, dpi = 30, verbose = 0)

  size <- png_size(file)
  expect_lte(abs(size[["width"]] - 420 / 25.4 * 30), 1)
  expect_lte(abs(size[["height"]] - 297 / 25.4 * 30), 1)
})

test_that("save_ofb_map exports PDF and SVG", {
  pdf_file <- withr::local_tempfile(fileext = ".pdf")
  expect_no_error(save_ofb_map(simple_plot(), pdf_file, verbose = 0))
  expect_gt(file.size(pdf_file), 0)

  skip_if_not(capabilities("cairo"))
  svg_file <- withr::local_tempfile(fileext = ".svg")
  expect_no_error(save_ofb_map(simple_plot(), svg_file, verbose = 0))
  expect_gt(file.size(svg_file), 0)
})

test_that("save_ofb_map exports Marianne to PDF without any showtext setup", {
  # A hard-coded family fails on `pdf()` unless showtext is active
  showtext::showtext_auto(FALSE)
  file <- withr::local_tempfile(fileext = ".pdf")

  expect_no_warning(save_ofb_map(simple_plot(), file, verbose = 0))
  expect_gt(file.size(file), 0)
})

test_that("save_ofb_map renders the Marianne font in PNG exports", {
  showtext::showtext_auto(FALSE)
  with_font <- withr::local_tempfile(fileext = ".png")
  plain <- withr::local_tempfile(fileext = ".png")

  save_ofb_map(simple_plot(), with_font, dpi = 30, verbose = 0)
  ggplot2::ggsave(plain, simple_plot(), width = 420, height = 297, units = "mm", dpi = 30)

  expect_false(unname(tools::md5sum(with_font)) == unname(tools::md5sum(plain)))
})

test_that("save_ofb_map activates showtext with the export dpi, then restores its state", {
  showtext::showtext_auto(FALSE)
  old_opts <- showtext::showtext_opts(dpi = 111)
  withr::defer({
    showtext::showtext_auto(FALSE)
    showtext::showtext_opts(old_opts)
  })

  seen <- NULL
  local_mocked_bindings(
    ggsave = function(...) {
      seen <<- list(auto = showtext_is_auto(), dpi = showtext::showtext_opts()$dpi)
      invisible()
    },
    .package = "ggplot2"
  )
  save_ofb_map(simple_plot(), withr::local_tempfile(fileext = ".png"), dpi = 222, verbose = 0)

  expect_true(seen$auto)
  expect_equal(seen$dpi, 222)
  expect_false(showtext_is_auto())
  expect_equal(showtext::showtext_opts()$dpi, 111)
})

test_that("save_ofb_map leaves showtext active when it already was", {
  showtext::showtext_auto()
  withr::defer(showtext::showtext_auto(FALSE))
  local_mocked_bindings(ggsave = function(...) invisible(), .package = "ggplot2")

  save_ofb_map(simple_plot(), withr::local_tempfile(fileext = ".png"), verbose = 0)

  expect_true(showtext_is_auto())
})

test_that("save_ofb_map restores showtext when the export fails", {
  showtext::showtext_auto(FALSE)
  local_mocked_bindings(ggsave = function(...) stop("boom"), .package = "ggplot2")

  expect_error(
    save_ofb_map(simple_plot(), withr::local_tempfile(fileext = ".png"), verbose = 0),
    "boom"
  )
  expect_false(showtext_is_auto())
})

test_that("save_ofb_map exports with the default font when Marianne is not registered", {
  local_mocked_bindings(
    font_families = function() c("sans", "serif"),
    .package = "sysfonts"
  )
  file <- withr::local_tempfile(fileext = ".png")

  expect_message(
    save_ofb_map(simple_plot(family = ""), file, dpi = 30, verbose = 1),
    "Marianne"
  )
  expect_gt(file.size(file), 0)
  expect_false(showtext_is_auto())
})

test_that("save_ofb_map validates its arguments", {
  file <- withr::local_tempfile(fileext = ".png")

  expect_error(save_ofb_map("not a plot", file, verbose = 0), "ggplot2")
  expect_error(save_ofb_map(simple_plot(), file, layout = "unknown", verbose = 0), "unknown")
  expect_error(
    save_ofb_map(simple_plot(), withr::local_tempfile(fileext = ".jpg"), verbose = 0),
    "non pris en charge"
  )
  expect_error(save_ofb_map(simple_plot(), "no-extension", verbose = 0), "non pris en charge")
})
