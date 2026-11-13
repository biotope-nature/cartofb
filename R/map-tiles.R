#' Fonds de carte : réglages par défaut, zoom automatique et téléchargement
#'
#' Fonctions internes utilisées par [ofb_map()].
#'
#' @name map-tiles
#' @keywords internal
#' @noRd
NULL

# Taille (en pixels) d'une tuile standard ; `maptiles` en demande 2x plus avec
# `retina = TRUE` lorsque le fournisseur le permet.
.tile_size_px <- 256
.web_mercator_circumference <- 2 * pi * 6378137

#' Niveau de zoom adapté à l'emprise, à la taille d'impression et au DPI
#'
#' @param extent Objet `sf`/`sfc` ou `bbox` (n'importe quel CRS).
#' @param width_mm Largeur d'impression de la carte (mm).
#' @param dpi Résolution cible (points par pouce).
#' @param retina Tuiles haute définition (voir [maptiles::get_tiles()]).
#' @param min_zoom,max_zoom Bornes du niveau de zoom.
#' @return Un entier.
#' @noRd
auto_tile_zoom <- function(
    extent,
    width_mm,
    dpi = 300,
    retina = TRUE,
    min_zoom = 0L,
    max_zoom = 18L
) {
  bb <- extent |>
    .bbox_polygon_in_crs(3857) |>
    sf::st_bbox()
  extent_width_m <- unname(bb["xmax"] - bb["xmin"])
  if (!is.finite(extent_width_m) || extent_width_m <= 0) {
    return(as.integer(min_zoom))
  }

  target_px <- width_mm / 25.4 * dpi
  tile_px <- .tile_size_px * if (isTRUE(retina)) 2 else 1
  # Résolution (m/pixel) souhaitée, puis zoom dont la résolution est <= à celle-ci
  wanted_res <- extent_width_m / target_px
  zoom <- ceiling(log2(.web_mercator_circumference / (tile_px * wanted_res)))

  as.integer(min(max(zoom, min_zoom), max_zoom))
}

#' Complète un réglage de fond de carte avec les valeurs par défaut
#'
#' @param bg `NULL` (défauts), `FALSE` (pas de fond) ou liste partielle.
#' @param defaults Liste des valeurs par défaut.
#' @param relative_zoom Si `TRUE`, un zoom négatif est accepté : il est relatif
#'   au zoom de la carte principale (voir `bg_zoom()`).
#' @return `NULL` si le fond est désactivé, sinon une liste complète.
#' @noRd
resolve_bg <- function(bg, defaults, arg = "elements", relative_zoom = FALSE) {
  if (isFALSE(bg)) {
    return(NULL)
  }
  if (is.null(bg)) {
    return(defaults)
  }
  if (!is.list(bg)) {
    cli::cli_abort(
      "{.arg {arg}} doit \u00eatre une liste ou {.code FALSE}, pas {.cls {class(bg)}}."
    )
  }
  bg <- utils::modifyList(defaults, bg)

  zoom <- bg$zoom
  if (!is.null(zoom) && !identical(zoom, "auto")) {
    lowest <- if (relative_zoom) -22 else 0
    if (!is.numeric(zoom) || length(zoom) != 1 || is.na(zoom) ||
        zoom < lowest || zoom > 22 || zoom != round(zoom)) {
      cli::cli_abort(c(
        "{.field zoom} de {.arg {arg}} doit \u00eatre \"auto\", {.code NULL} ou un entier entre 0 et 22.",
        if (relative_zoom) {
          "Un entier n\u00e9gatif (de -22 \u00e0 -1) est aussi accept\u00e9 : il est relatif au zoom de la carte principale."
        }
      ))
    }
  }
  bg
}

#' Niveau de zoom effectif d'un fond de carte
#'
#' Un zoom `"auto"` / `NULL` est calculé d'après l'emprise ; un zoom négatif est
#' relatif à celui de la carte principale (`-3` : 3 niveaux de moins), sans
#' descendre sous 0 ; un zoom positif est utilisé tel quel.
#'
#' @inheritParams fetch_bg_tile
#' @return Un entier (ou la valeur explicite de `bg$zoom` si elle est positive).
#' @noRd
bg_zoom <- function(extent, bg, width_mm, main_zoom = NULL) {
  zoom <- bg$zoom
  if (is.null(zoom) || identical(zoom, "auto")) {
    return(
      auto_tile_zoom(
        extent,
        width_mm = width_mm,
        dpi = bg$dpi,
        retina = bg$retina,
        max_zoom = bg$max_zoom
      )
    )
  }
  if (zoom < 0) {
    if (is.null(main_zoom)) {
      cli::cli_abort(
        "Un zoom relatif ({.val {zoom}}) n\u00e9cessite le zoom de la carte principale."
      )
    }
    return(as.integer(max(main_zoom + zoom, 0L)))
  }
  zoom
}

#' Emprise à demander à `maptiles::get_tiles()`
#'
#' `maptiles` déduit l'emprise des tuiles de la bbox de `x` en ne reprojetant que
#' ses 4 coins en lon/lat : à l'échelle d'un continent, le rectangle d'une carte
#' en projection conique (p. ex. EPSG:2154) déborde de ces coins, et le fond
#' laisse alors des bandes vides. On fournit donc directement la bbox lon/lat de
#' l'emprise, calculée sur ses côtés densifiés et bornée au domaine des tuiles.
#'
#' @inheritParams fetch_bg_tile
#' @return Un `sfc` (EPSG:4326).
#' @noRd
tiles_request_extent <- function(extent) {
  bb <- extent |>
    .bbox_polygon_in_crs(4326) |>
    sf::st_bbox()
  clamp <- function(x, lim) pmin(pmax(x, -lim), lim)

  sf::st_bbox(
    c(
      xmin = clamp(bb[["xmin"]], 180),
      ymin = clamp(bb[["ymin"]], .mercator_max_lat),
      xmax = clamp(bb[["xmax"]], 180),
      ymax = clamp(bb[["ymax"]], .mercator_max_lat)
    ),
    crs = 4326
  ) |>
    sf::st_as_sfc()
}

#' Télécharge les tuiles d'un fond de carte
#'
#' @param extent Emprise (`sf`/`sfc`).
#' @param bg Liste complète issue de `resolve_bg()`.
#' @param width_mm Largeur d'impression de la carte (mm), pour le zoom auto.
#' @param crop_extent Emprise (EPSG:3857) pour recadrer les tuiles.
#' @param main_zoom Zoom de la carte principale, pour un zoom relatif (négatif).
#' @return Un `SpatRaster`.
#' @noRd
fetch_bg_tile <- function(extent, bg, width_mm, main_zoom = NULL) {
  zoom <- bg_zoom(extent, bg, width_mm = width_mm, main_zoom = main_zoom)

  args <- list(
    x = tiles_request_extent(extent),
    provider = bg$provider,
    zoom = zoom,
    crop = TRUE,
    project = FALSE,
    retina = bg$retina
  )
  # N'est transmis que s'il est renseigné (arguments sans valeur par défaut)
  if (!is.null(bg$apikey)) args$apikey <- bg$apikey
  if (!is.null(bg$cachedir)) args$cachedir <- bg$cachedir

  do.call(maptiles::get_tiles, args)
}

.default_main_map_bg <- list(
  provider = "OpenStreetMap.France",
  zoom = "auto",
  dpi = 300,
  retina = TRUE,
  max_zoom = 18L,
  apikey = NULL,
  cachedir = NULL
)

.default_locator_map_bg <- utils::modifyList(
  .default_main_map_bg,
  list(max_zoom = 10L)
)
