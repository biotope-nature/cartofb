library(sf)


test_that("auto_tile_zoom grows as the extent shrinks and respects bounds", {
  big <- st_as_sfc(st_bbox(c(xmin = 0, ymin = 4e6, xmax = 1e6, ymax = 5e6), crs = 3857))
  small <- st_as_sfc(st_bbox(c(xmin = 0, ymin = 4e6, xmax = 1e4, ymax = 4.01e6), crs = 3857))

  z_big <- auto_tile_zoom(big, width_mm = 300)
  z_small <- auto_tile_zoom(small, width_mm = 300)
  expect_lt(z_big, z_small)
  expect_lte(auto_tile_zoom(small, width_mm = 300, max_zoom = 8L), 8L)
  expect_gte(auto_tile_zoom(big, width_mm = 300, min_zoom = 7L), 7L)
  expect_gt(
    auto_tile_zoom(small, width_mm = 300, dpi = 300),
    auto_tile_zoom(small, width_mm = 300, dpi = 72)
  )
  expect_gt(
    auto_tile_zoom(small, width_mm = 300, retina = FALSE),
    auto_tile_zoom(small, width_mm = 300, retina = TRUE)
  )
})

test_that("tile dpi defaults to 300", {
  small <- st_as_sfc(st_bbox(c(xmin = 0, ymin = 4e6, xmax = 1e4, ymax = 4.01e6), crs = 3857))

  expect_identical(.default_main_map_bg$dpi, 300)
  expect_identical(.default_locator_map_bg$dpi, 300)
  expect_identical(
    auto_tile_zoom(small, width_mm = 300),
    auto_tile_zoom(small, width_mm = 300, dpi = 300)
  )
})

test_that("resolve_bg merges partial lists, disables on FALSE and validates zoom", {
  d <- .default_main_map_bg
  expect_identical(resolve_bg(NULL, d), d)
  expect_null(resolve_bg(FALSE, d))
  expect_identical(resolve_bg(list(zoom = 8), d)$provider, d$provider)
  expect_identical(resolve_bg(list(zoom = 8), d)$zoom, 8)
  expect_identical(resolve_bg(list(provider = "Esri.WorldImagery"), d)$zoom, "auto")
  expect_error(resolve_bg(list(zoom = 99), d), "zoom")
  expect_error(resolve_bg(list(zoom = "high"), d), "zoom")
  expect_error(resolve_bg("x", d), "liste")
})

test_that("resolve_bg only accepts negative (relative) zooms when asked to", {
  d <- .default_locator_map_bg
  expect_identical(resolve_bg(list(zoom = -3), d, relative_zoom = TRUE)$zoom, -3)
  expect_error(resolve_bg(list(zoom = -3), d), "zoom")
  expect_error(resolve_bg(list(zoom = -23), d, relative_zoom = TRUE), "zoom")
  expect_error(resolve_bg(list(zoom = -1.5), d, relative_zoom = TRUE), "zoom")
})

test_that("bg_zoom resolves auto, absolute and relative zooms", {
  small <- st_as_sfc(st_bbox(c(xmin = 0, ymin = 4e6, xmax = 1e4, ymax = 4.01e6), crs = 3857))
  bg <- .default_locator_map_bg

  expect_identical(
    bg_zoom(small, bg, width_mm = 80),
    auto_tile_zoom(small, 80, dpi = bg$dpi, retina = bg$retina, max_zoom = bg$max_zoom)
  )
  expect_identical(bg_zoom(small, utils::modifyList(bg, list(zoom = 7)), 80), 7)
  expect_identical(bg_zoom(small, utils::modifyList(bg, list(zoom = 0)), 80), 0)

  relative <- function(zoom, main_zoom) {
    bg_zoom(small, utils::modifyList(bg, list(zoom = zoom)), 80, main_zoom = main_zoom)
  }
  expect_identical(relative(-3, main_zoom = 11L), 8L)
  # Never below zoom 0
  expect_identical(relative(-3, main_zoom = 2L), 0L)
  expect_error(relative(-3, main_zoom = NULL), "zoom")
})

test_that("fetch_bg_tile forwards options and only sets apikey/cachedir if given", {
  seen <- NULL
  local_mocked_bindings(
    get_tiles = function(x, ...) {
      seen <<- list(...)
      make_fake_tile(x)
    },
    .package = "maptiles"
  )
  ext <- st_as_sfc(st_bbox(c(xmin = 0, ymin = 4e6, xmax = 1e4, ymax = 4.01e6), crs = 3857))

  fetch_bg_tile(ext, .default_main_map_bg, width_mm = 300)
  expect_false(any(c("apikey", "cachedir") %in% names(seen)))
  expect_true(seen$retina)
  expect_type(seen$zoom, "integer")

  bg <- resolve_bg(list(zoom = 7, apikey = "k", cachedir = "/tmp/x", retina = FALSE), .default_main_map_bg)
  fetch_bg_tile(ext, bg, width_mm = 300)
  expect_identical(seen$zoom, 7)
  expect_identical(seen$apikey, "k")
  expect_identical(seen$cachedir, "/tmp/x")
  expect_false(seen$retina)
})

test_that("tiles_request_extent covers the curved edges of a conic-projection extent", {
  ext <- st_as_sfc(
    st_bbox(c(xmin = -1230751, ymin = 5084712, xmax = 3455624, ymax = 8999162), crs = 2154)
  )
  req <- tiles_request_extent(ext)
  expect_equal(st_crs(req), st_crs(4326))

  # What `maptiles` would derive on its own (4 corners only) misses the top-centre
  corners_only <- st_bbox(st_transform(ext, 4326))
  expect_gt(top_centre_lat(ext), corners_only[["ymax"]])
  expect_gte(st_bbox(req)[["ymax"]], top_centre_lat(ext))
})

test_that("tiles_request_extent stays within the tile domain", {
  tall <- st_as_sfc(st_bbox(c(xmin = -1e6, ymin = 0, xmax = 1e6, ymax = 3e7), crs = 3857))
  bb <- st_bbox(tiles_request_extent(tall))

  expect_lte(bb[["ymax"]], 85.06)
  expect_gte(bb[["ymin"]], -85.06)
})

test_that("fetch_bg_tile requests tiles for the curved edges of the extent", {
  seen <- NULL
  local_mocked_bindings(
    get_tiles = function(x, ...) {
      seen <<- x
      make_fake_tile(x)
    },
    .package = "maptiles"
  )
  ext <- st_as_sfc(
    st_bbox(c(xmin = -1230751, ymin = 5084712, xmax = 3455624, ymax = 8999162), crs = 2154)
  )

  fetch_bg_tile(ext, .default_main_map_bg, width_mm = 300)
  expect_equal(st_crs(seen), st_crs(4326))
  expect_gte(st_bbox(seen)[["ymax"]], top_centre_lat(ext))
})

test_that("ofb_map renders EPSG:2154 maps at the European scale", {
  requests <- list()
  local_mocked_bindings(
    get_tiles = function(x, ...) {
      requests[[length(requests) + 1]] <<- x
      make_fake_tile(x)
    },
    .package = "maptiles"
  )
  p <- suppressWarnings(ofb_map(
    main_map = fake_europe_map(),
    title = "t",
    sources = c(A = "b"),
    metadata = list(crs = 2154),
    verbose = 0
  ))
  expect_s3_class(p, "ggplot")
  expect_length(requests, 2)

  # The locator map's tiles are fetched first, then the main map's
  locator <- st_bbox(requests[[1]])
  expect_true(all(is.finite(locator)))
  expect_gt(locator[["ymax"]] - locator[["ymin"]], 0)
  expect_gte(locator[["ymin"]], -85.06)
  expect_lte(locator[["ymax"]], 85.06)

  # The main map's tiles cover its whole extent, including the top-centre
  plot_extent <- bbox_from_plot(fake_europe_map(), crs = 2154)
  main_extent <- bbox_main_map(plot_extent, crs = 2154, verbose = 0)
  expect_gte(st_bbox(requests[[2]])[["ymax"]], top_centre_lat(main_extent))
})

test_that("ofb_map interprets a negative locator zoom relatively to the main map zoom", {
  zooms <- list()
  local_mocked_bindings(
    get_tiles = function(x, zoom, ...) {
      zooms[[length(zooms) + 1]] <<- zoom
      make_fake_tile(x)
    },
    .package = "maptiles"
  )
  call_map <- function(...) {
    # The bundled logo PNG triggers a harmless libpng iCCP warning
    suppressWarnings(ofb_map(
      main_map = fake_main_map(),
      title = "t",
      sources = c(A = "b"),
      verbose = 0,
      ...
    ))
  }

  # The locator map's tiles are fetched first, then the main map's
  call_map(elements = list(
    main_map_bg = list(zoom = 9),
    locator_map_bg = list(zoom = -3)
  ))
  expect_equal(unlist(zooms), c(6, 9))

  # With an automatic main zoom, the offset applies to the zoom actually used
  zooms <- list()
  call_map(elements = list(locator_map_bg = list(zoom = -2)))
  expect_length(zooms, 2)
  expect_equal(zooms[[1]], zooms[[2]] - 2)
})

test_that("ofb_map rejects a relative locator zoom that has no main zoom to refer to", {
  local_mocked_bindings(
    get_tiles = function(...) stop("get_tiles() should not be called"),
    .package = "maptiles"
  )
  expect_error(
    suppressWarnings(ofb_map(
      main_map = fake_main_map(),
      title = "t",
      sources = c(A = "b"),
      elements = list(main_map_bg = FALSE, locator_map_bg = list(zoom = -3)),
      verbose = 0
    )),
    "main_map_bg"
  )

  # An absolute zoom is fine without main background
  local_mocked_bindings(
    get_tiles = function(x, ...) make_fake_tile(x),
    .package = "maptiles"
  )
  expect_s3_class(
    suppressWarnings(ofb_map(
      main_map = fake_main_map(),
      title = "t",
      sources = c(A = "b"),
      elements = list(main_map_bg = FALSE, locator_map_bg = list(zoom = 5)),
      verbose = 0
    )),
    "ggplot"
  )
})

test_that("ofb_map does not fetch tiles when backgrounds are disabled", {
  local_mocked_bindings(
    get_tiles = function(...) stop("get_tiles() should not be called"),
    .package = "maptiles"
  )
  # The bundled logo PNG triggers a harmless libpng iCCP warning
  p <- suppressWarnings(ofb_map(
    main_map = fake_main_map(),
    title = "t",
    sources = c(A = "b"),
    elements = list(main_map_bg = FALSE, locator_map_bg = FALSE)
  ))
  expect_s3_class(p, "ggplot")
  expect_false(any(grepl("Fonds de carte", page_text_labels(p))))
})
