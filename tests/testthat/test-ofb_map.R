library(testthat)
library(sf)
library(ggplot2)

test_that("ofb_map falls back to today's date when metadata$date is missing", {
  local_mocked_tiles()

  out <- suppressWarnings(
    ofb_map(
      main_map = fake_main_map(),
      title = "Titre test",
      sources = c(a = "b"),
      verbose = 0
    )
  )

  expected_date <- format(Sys.Date(), format = "Edit\u00e9e le %d/%m/%Y")
  labels <- page_text_labels(out)
  expect_true(any(grepl(expected_date, labels, fixed = TRUE)))
})

test_that("ofb_map sets the Marianne font family on all its text grobs", {
  local_mocked_tiles()
  # Applied even though showtext is only activated at export time
  showtext::showtext_auto(FALSE)

  out <- suppressWarnings(
    ofb_map(
      main_map = fake_main_map(),
      title = "Titre test",
      title_geo = "Titre geo",
      sources = c(a = "b"),
      verbose = 0
    )
  )

  # Title, geographic title, sources/metadata block and project sign
  families <- page_text_families(out)
  expect_length(families, 4)
  expect_true(all(families == "Marianne"))
})

test_that("ofb_map raises no font warning and restores cowplot's null device", {
  local_mocked_tiles()
  showtext::showtext_auto(FALSE)
  # Same as cowplot's default null device, which has no showtext
  marker <- function(width, height) {
    grDevices::pdf(NULL, width = width, height = height)
    grDevices::dev.control("enable")
  }
  original <- cowplot::set_null_device(marker)
  withr::defer(cowplot::set_null_device(original))
  devices_before <- grDevices::dev.list()

  # A fill legend, so that text is measured while building the page
  nc <- st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)[1:3, ]
  main_map <- ggplot(nc) + geom_sf(aes(fill = AREA))

  caught <- character(0)
  withCallingHandlers(
    ofb_map(
      main_map = main_map,
      title = "Titre test",
      sources = c(a = "b"),
      verbose = 0
    ),
    warning = function(w) {
      caught <<- c(caught, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  expect_false(any(grepl("PostScript font database", caught, fixed = TRUE)))
  expect_identical(cowplot::set_null_device(marker), marker)
  expect_identical(grDevices::dev.list(), devices_before)
})

test_that("ofb_map keeps the default font family when Marianne is not registered", {
  local_mocked_tiles()
  local_mocked_bindings(
    font_families = function() c("sans", "serif"),
    .package = "sysfonts"
  )

  out <- suppressWarnings(
    ofb_map(
      main_map = fake_main_map(),
      title = "Titre test",
      title_geo = "Titre geo",
      sources = c(a = "b"),
      verbose = 0
    )
  )

  expect_true(all(page_text_families(out) == ""))
})

test_that("ofb_map honours an explicit metadata$date", {
  local_mocked_tiles()

  out <- suppressWarnings(
    ofb_map(
      main_map = fake_main_map(),
      title = "Titre test",
      sources = c(a = "b"),
      metadata = list(date = "Edit\u00e9e en mars 2020"),
      verbose = 0
    )
  )

  labels <- page_text_labels(out)
  expect_true(any(grepl("Edit\u00e9e en mars 2020", labels, fixed = TRUE)))
  today <- format(Sys.Date(), format = "%d/%m/%Y")
  expect_false(any(grepl(today, labels, fixed = TRUE)))
})

test_that("ofb_map falls back to EPSG:2154 when metadata$crs is missing", {
  local_mocked_tiles()

  out <- suppressWarnings(
    ofb_map(
      main_map = fake_main_map(),
      title = "Titre test",
      sources = c(a = "b"),
      verbose = 0
    )
  )

  labels <- page_text_labels(out)
  expect_true(any(grepl("EPSG :2154", labels, fixed = TRUE)))
})

test_that("ofb_map honours an explicit metadata$crs", {
  local_mocked_tiles()

  out <- suppressWarnings(
    ofb_map(
      main_map = fake_main_map(),
      title = "Titre test",
      sources = c(a = "b"),
      metadata = list(crs = 4326),
      verbose = 0
    )
  )

  labels <- page_text_labels(out)
  expect_true(any(grepl("EPSG :4326", labels, fixed = TRUE)))
  expect_false(any(grepl("EPSG :2154", labels, fixed = TRUE)))
})

test_that("ofb_map falls back to the bundled OFB logo when branding$main is missing", {
  # Logo counts must not depend on a maker logo set in the user's session
  withr::local_options(cartofb.maker_logo = NULL)
  local_mocked_tiles()

  out <- suppressWarnings(
    ofb_map(
      main_map = fake_main_map(),
      title = "Titre test",
      sources = c(a = "b"),
      verbose = 0
    )
  )

  expect_true(file.exists(system.file("logos/ofb-rectangle.png", package = "cartofb")))
  expect_equal(count_raster_grobs(out), 1)
})

test_that("ofb_map draws no logo when branding$main points to a missing file", {
  # Logo counts must not depend on a maker logo set in the user's session
  withr::local_options(cartofb.maker_logo = NULL)
  local_mocked_tiles()

  out <- suppressWarnings(
    ofb_map(
      main_map = fake_main_map(),
      title = "Titre test",
      sources = c(a = "b"),
      branding = list(main = file.path(tempdir(), "does-not-exist.png")),
      verbose = 0
    )
  )

  expect_equal(count_raster_grobs(out), 0)
})

test_that("ofb_map auto-generates a locator map when locator_map is NULL", {
  local_mocked_tiles()

  with_locator <- suppressWarnings(
    ofb_map(
      main_map = fake_main_map(),
      title = "Titre test",
      sources = c(a = "b"),
      locator_map = NULL,
      verbose = 0
    )
  )
  without_locator <- suppressWarnings(
    ofb_map(
      main_map = fake_main_map(),
      title = "Titre test",
      sources = c(a = "b"),
      locator_map = FALSE,
      verbose = 0
    )
  )

  expect_equal(length(with_locator$layers), length(without_locator$layers) + 1)
})

test_that("ofb_map treats locator_map = \"none\" like FALSE", {
  local_mocked_tiles()

  build <- function(locator_map) {
    suppressWarnings(
      ofb_map(
        main_map = fake_main_map(),
        title = "Titre test",
        sources = c(a = "b"),
        locator_map = locator_map,
        verbose = 0
      )
    )
  }

  expect_no_error(none <- build("none"))
  expect_equal(length(none$layers), length(build(FALSE)$layers))
})

# Build a minimal map whose footprint is the given lon/lat box.
box_map <- function(xmin, ymin, xmax, ymax) {
  box <- st_as_sfc(
    st_bbox(c(xmin = xmin, ymin = ymin, xmax = xmax, ymax = ymax), crs = 4326)
  )
  ggplot(box) + geom_sf()
}

# Run `ofb_map()` and return the `nautical` value passed to
# `annotation_scales_ofb()`.
nautical_arg_for <- function(main_map) {
  local_mocked_tiles()
  captured <- NULL
  local_mocked_bindings(
    annotation_scales_ofb = function(nautical = TRUE, ...) {
      captured <<- nautical
      list()
    }
  )
  suppressWarnings(
    ofb_map(
      main_map = main_map,
      title = "Titre test",
      sources = c(a = "b"),
      locator_map = FALSE,
      verbose = 0
    )
  )
  captured
}

test_that("ofb_map adds a nautical scale when the main map footprint includes sea", {
  # Western Brittany box: spans the coast, so part of it is sea
  coastal <- box_map(-4.8, 47.5, -3.5, 48.8)
  expect_true(nautical_arg_for(coastal))
})

test_that("ofb_map does not add a nautical scale when the footprint is fully inland", {
  # Massif Central box: far from any coast, so no sea
  inland <- box_map(3.0, 45.0, 4.0, 46.0)
  expect_false(nautical_arg_for(inland))
})

test_that("ofb_map validates its inputs before fetching any tile", {
  fetched <- FALSE
  local_mocked_bindings(
    get_tiles = function(x, ...) {
      fetched <<- TRUE
      make_fake_tile(x)
    },
    .package = "maptiles"
  )
  mm <- fake_main_map()
  call_map <- function(...) {
    args <- utils::modifyList(
      list(main_map = mm, title = "t", sources = c(a = "b"), verbose = 0),
      list(...)
    )
    do.call(ofb_map, args)
  }

  expect_error(call_map(title = c("a", "b")), "title")
  expect_error(call_map(title = 1), "title")
  expect_error(call_map(title_geo = 1), "title_geo")
  expect_error(call_map(sources = "unnamed"), "sources")
  expect_error(call_map(layout = "nope"), "inconnue")
  expect_error(call_map(elements = "x"), "elements")
  expect_error(call_map(metadata = "x"))
  expect_error(call_map(branding = "x"))
  expect_error(call_map(locator_map = "bad"), "locator_map")
  expect_error(call_map(elements = list(main_map_bg = list(zoom = 99))), "zoom")
  expect_false(fetched)
})

test_that("draw_block places a grob using the layout block", {
  l <- .ofb_layouts[["a3-landscape"]]
  page <- cowplot::ggdraw(xlim = c(0, l$page["width"]), ylim = c(0, l$page["height"]))
  page <- draw_block(page, l, "title", page_text_grob("hello", "", fontsize = 10))
  layer <- page$layers[[length(page$layers)]]
  expect_equal(unname(layer$geom_params$xmin), unname(l$title["x"]))
  expect_equal(
    unname(layer$geom_params$ymin),
    unname(l$page["height"] - (l$title["y"] + l$title["height"]))
  )
})
