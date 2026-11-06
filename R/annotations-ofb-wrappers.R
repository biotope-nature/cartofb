
#' Style de flèche du nord similaire à QGIS
#'
#' Une personnalisation de `ggspatial::north_arrow_fancy_orienteering`
#' permettant de reproduire une flèche du nord similaire à celle habituellement
#' utilisée sur les cartes OFB.
#'
#' @param text_col Couleur du texte de la flèche du nord
#' @param fill Couleurs de remplissage de la flèche du nord
#' @param line_col Couleur des lignes de la flèche du nord
#' @inheritParams ggspatial::north_arrow_fancy_orienteering
#' @inheritDotParams ggspatial::north_arrow_fancy_orienteering
#'
#' @concept annotations
#' @export
#' @examples
#' grid::grid.newpage()
#' grid::grid.draw(north_arrow_ofb())
#'
#' # The north "N" letter can be added by overwriting the default text color
#' grid::grid.newpage()
#' grid::grid.draw(north_arrow_ofb(text_col = "red"))
north_arrow_ofb <- function(
    text_col = "transparent",
    fill = c("#003A76", "white"),
    line_col = .ofb_colors$blues[1],
    ...
) {
  ggspatial::north_arrow_fancy_orienteering(
    ...,
    fill = fill,
    text_col = text_col,
    line_col = line_col
  )
}

#' Ajout d'une annotation "flèche du nord"
#'
#' Une personnalisation de `ggspatial::annotation_north_arrow`
#' avec le positionnement habituellement utilisé sur les cartes OFB.
#'
#' @param location Position de la flèche du nord ("tl" pour en haut à gauche,
#'   "tr" pour en haut à droite, "bl" pour en bas à gauche, "br" pour en bas à
#'   droite)
#' @param which_north Type de nord à indiquer : "true" pour le nord
#'   géographique ou "grid" pour le nord de la grille
#' @inheritParams ggspatial::annotation_north_arrow
#' @inheritDotParams ggspatial::annotation_north_arrow
#'
#' @concept annotations
#' @export
#' @examples
#' # Copied and adapted from ?ggspatial::annotation_north_arrow
#' cities <- data.frame(
#'   x = c(-63.58595, 116.41214),
#'   y = c(44.64862, 40.19063),
#'   city = c("Halifax", "Beijing")
#' )
#'
#' ggplot2::ggplot(cities) +
#'   ggspatial::geom_spatial_point(ggplot2::aes(x, y), crs = 4326) +
#'   annotation_north_arrow_ofb(which_north = "true") +
#'   ggplot2::coord_sf(crs = 3995)
annotation_north_arrow_ofb <- function(
    location = "tl",
    which_north = "true",
    width = grid::unit(1, "cm"),
    height = grid::unit(1, "cm"),
    ...
) {
  ggspatial::annotation_north_arrow(
    location = location,
    which_north = which_north,
    width = width,
    height = height,
    style = north_arrow_ofb
  )
}

#' Ajout des annotations "barres d'échelle"
#'
#' Une personnalisation de `ggspatial::annotation_scale` pour ajouter des barres
#' d'échelle en kilomètres et en miles nautiques, avec le positionnement
#' habituellement utilisé sur les cartes OFB.
#'
#' @param location Position des barres d'échelle ("tl" pour en haut à gauche,
#'   "tr" pour en haut à droite, "bl" pour en bas à gauche, "br" pour en bas à
#'   droite)
#' @param style Style de la barre d'échelle ("bar" ou "ticks")
#' @param width_hint Largeur relative de la barre d'échelle (proportion de la largeur du graphique)
#' @param line_col Couleur des lignes de la barre d'échelle
#' @param text_col Couleur du texte de la barre d'échelle
#' @param nautical Faut-il ajouter la barre d'échelle en milles nautiques ?
#'   Par défaut `TRUE`. Dans [ofb_map()], cette valeur est déterminée
#'   automatiquement selon que l'emprise de la carte principale intersecte
#'   ou non une surface de mer/océan non négligeable (voir [bbox_has_sea()]).
#' @inheritParams ggspatial::annotation_scale
#' @inheritDotParams ggspatial::annotation_scale
#'
#' @concept annotations
#' @export
#' @examples
#' # Copied and adapted from ?ggspatial::annotation_scale
#' cities <- data.frame(
#'   x = c(-63.58595, 116.41214),
#'   y = c(44.64862, 40.19063),
#'   city = c("Halifax", "Beijing")
#' )
#'
#' ggplot2::ggplot(cities) +
#'   ggspatial::geom_spatial_point(ggplot2::aes(x, y), crs = 4326) +
#'   annotation_scales_ofb() +
#'   ggplot2::coord_sf(crs = 3995)
annotation_scales_ofb <- function(
    location = "bl",
    style = "ticks",
    width_hint = 0.1,
    line_col = .ofb_colors$blues[1],
    text_col = .ofb_colors$blues[1],
    nautical = TRUE,
    ...
) {
  out <- list(
    "km" = ggspatial::annotation_scale(
      location = location, style = style,
      pad_y = grid::unit(1, "cm"),
      width_hint = width_hint,
      line_col = line_col,
      text_col = text_col,
      ...
    )
  )

  if (isTRUE(nautical)) {
    out[["nmi"]] <- ggspatial::annotation_scale(
      location = location, style = style,
      unit_category = "nautical",
      pad_y = grid::unit(0.5, "cm"),
      width_hint = width_hint,
      line_col = line_col,
      text_col = text_col,
      ...
    )
  }

  out
}
