# `ofb_map()` fetches real basemap tiles over the network via
# `maptiles::get_tiles()`. These helpers stub that call out with a tiny fake
# raster so the layout/fallback logic can be exercised offline.

make_fake_tile <- function(bbox_sfc, crs = 3857) {
  skip_if_not_installed("terra")

  bb <- sf::st_bbox(sf::st_transform(bbox_sfc, crs = crs))
  r <- terra::rast(
    xmin = bb["xmin"], xmax = bb["xmax"],
    ymin = bb["ymin"], ymax = bb["ymax"],
    nrows = 4, ncols = 4, nlyrs = 3,
    crs = paste0("EPSG:", crs)
  )
  terra::values(r) <- sample(0:255, terra::ncell(r) * 3, replace = TRUE)
  names(r) <- c("red", "green", "blue")
  r
}

local_mocked_tiles <- function(env = parent.frame()) {
  local_mocked_bindings(
    get_tiles = function(x, ...) make_fake_tile(x),
    .package = "maptiles",
    .env = env
  )
}

fake_main_map <- function() {
  nc <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)[1, ]
  ggplot2::ggplot(nc) + ggplot2::geom_sf()
}

# Continental-scale plot (lon/lat data spanning most of Europe): its extent
# is far from being a rectangle once projected to EPSG:2154
fake_europe_map <- function() {
  pts <- sf::st_as_sf(
    data.frame(x = c(-15, 30), y = c(34, 62)),
    coords = c("x", "y"),
    crs = 4326
  )
  ggplot2::ggplot(pts) + ggplot2::geom_sf()
}

# Latitude (EPSG:4326) of the middle of the top edge of a bbox/sfc, where a
# rectangle in a conic projection reaches its highest latitude
top_centre_lat <- function(extent) {
  bb <- sf::st_bbox(extent)
  sf::st_sfc(
    sf::st_point(c((bb[["xmin"]] + bb[["xmax"]]) / 2, bb[["ymax"]])),
    crs = sf::st_crs(bb)
  ) |>
    sf::st_transform(crs = 4326) |>
    sf::st_coordinates() |>
    (\(xy) unname(xy[, "Y"]))()
}

# Recursively collect every `grid::textGrob()` label embedded in a ggplot's
# `annotation_custom()`/`draw_grob()` layers.
collect_grob_labels <- function(grob) {
  out <- character(0)
  if (inherits(grob, "text")) {
    out <- c(out, as.character(grob$label))
  }
  for (child in c(grob$children, grob$grobs)) {
    out <- c(out, collect_grob_labels(child))
  }
  out
}

page_text_labels <- function(plot) {
  labels <- character(0)
  for (layer in plot$layers) {
    g <- layer$geom_params$grob
    if (!is.null(g)) labels <- c(labels, collect_grob_labels(g))
  }
  labels
}

# Font family of the text grobs drawn directly on the page (title, sources...),
# i.e. not those embedded in the main/locator map plots. `NA` when none is set.
page_text_families <- function(plot) {
  grobs <- lapply(plot$layers, function(layer) layer$geom_params$grob)
  grobs <- Filter(function(g) inherits(g, "text"), grobs)
  vapply(
    grobs,
    function(g) if (is.null(g$gp$fontfamily)) NA_character_ else g$gp$fontfamily,
    character(1)
  )
}

count_raster_grobs <- function(plot) {
  sum(vapply(
    plot$layers,
    function(layer) {
      g <- layer$geom_params$grob
      !is.null(g) && inherits(g, "rastergrob")
    },
    logical(1)
  ))
}
