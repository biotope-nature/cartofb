#' @name ofb_layouts
#' @title Données de mise en page
#' @details
#' Chaque mise en page est une liste de blocs définis par `x`, `y`, `width` et
#' `height` (en mm, origine en haut à gauche de la page).
#'
#' Les logos sont placés dans des emplacements ("slots") numérotés :
#' \itemize{
#'   \item `logo_slot_1`, `logo_slot_2`, `logo_slot_3`, `logo_slot_4` : en bas
#'   à droite de la page, sous le bloc de métadonnées, numérotés de gauche à
#'   droite (1 | 2 | 3 | 4).
#'   \item `logo_slot_12` : en bas à droite, occupe à la fois les emplacements 1
#'   et 2, pour un logo de forme rectangulaire. Il ne peut donc pas être
#'   combiné avec un logo en 1 ou en 2.
#'   \item `logo_slot_34` : en bas à droite, occupe à la fois les emplacements 3
#'   et 4 (même taille que le 12), pour un logo de forme rectangulaire. Il ne
#'   peut pas être combiné avec un logo en 3 ou en 4.
#'   \item `logo_slot_5` : en haut à droite de la page, au-dessus de la carte
#'   de situation.
#' }
#' Par défaut, `ofb_map()` place le logo créateur (`maker`) en 1, le logo
#' partenaire (`partner`) en 2 et le logo OFB (`main`) en 34. Ce choix se
#' modifie avec `branding$slots` (voir [ofb_map()]). Les logos conservent leur
#' ratio et sont centrés dans leur emplacement.
#' @examples
#' get(".ofb_layouts", envir = asNamespace("cartofb"))
#' @keywords internal
NULL

.ofb_layouts <- list(
  "a3-landscape" = list(
    page         = c(x =   0.00, y =   0.00, width = 420.00, height = 297.00),
    main_map     = c(x =  12.43, y =  29.30, width = 314.54, height = 262.73),
    locator_map  = c(x = 332.15, y =  29.30, width =  82.88, height =  60.13),
    title        = c(x =  12.43, y =  15.27, width = 373.30, height =   9.06),
    title_geo    = c(x =  12.43, y =   4.97, width = 373.30, height =   10.3),
    legend       = c(x = 332.15, y =  90.43, width =  82.88, height = 128.27),
    metadata     = c(x = 332.15, y = 218.70, width =  82.88, height =  54.97),
    project      = c(x =   9.50, y = 292.03, width =   7.45, height = 262.73),
    logo_slot_1  = c(x = 332.15, y = 272.67, width =  20.72, height =  19.36),
    logo_slot_2  = c(x = 352.87, y = 272.67, width =  20.72, height =  19.36),
    logo_slot_12 = c(x = 332.15, y = 272.67, width =  41.44, height =  19.36),
    logo_slot_3  = c(x = 373.59, y = 272.67, width =  20.72, height =  19.36),
    logo_slot_4  = c(x = 394.31, y = 272.67, width =  20.72, height =  19.36),
    logo_slot_34 = c(x = 373.59, y = 272.67, width =  41.44, height =  19.36),
    logo_slot_5  = c(x = 390.70, y =   4.97, width =  24.33, height =  24.33)
  )
)

#' Rapport d'aspect (hauteur/largeur) d'un bloc d'une mise en page
#' @param layout Nom d'une mise en page de `.ofb_layouts`.
#' @param block Nom du bloc (`"main_map"` ou `"locator_map"`).
#' @return Un nombre.
#' @noRd
layout_aspect <- function(layout, block = c("main_map", "locator_map")) {
  block <- match.arg(block)
  if (!is.character(layout) || length(layout) != 1 || !layout %in% names(.ofb_layouts)) {
    cli::cli_abort("La mise en page (layout) {.val {layout}} est inconnue.")
  }
  b <- .ofb_layouts[[layout]][[block]]
  unname(b["height"] / b["width"])
}

#' Résout les emplacements des logos
#' @param slots Vecteur nommé (`main`, `partner`, `maker`) d'emplacements 1 à 5, 12 ou 34.
#' @return Vecteur nommé complet d'emplacements.
#' @noRd
resolve_logo_slots <- function(slots = NULL) {
  default <- c(maker = 1, partner = 2, main = 34)
  if (is.null(slots)) {
    return(default)
  }
  slots <- unlist(slots)
  if (is.null(names(slots)) || !all(names(slots) %in% names(default))) {
    cli::cli_abort("{.arg slots} doit \u00eatre nomm\u00e9 parmi {.val {names(default)}}.")
  }
  if (!all(slots %in% c(1:5, 12, 34))) {
    cli::cli_abort("Les emplacements de logos doivent \u00eatre 1, 2, 3, 4, 5, 12 ou 34.")
  }
  default[names(slots)] <- slots
  # Les slots 12 et 34 occupent chacun deux emplacements
  occupied <- unlist(lapply(default, \(s) {
    switch(as.character(s), "12" = c(1, 2), "34" = c(3, 4), s)
  }))
  if (anyDuplicated(occupied)) {
    cli::cli_abort("Deux logos ne peuvent pas partager le m\u00eame emplacement.")
  }
  default
}

#' Dessine un logo dans un emplacement en conservant son ratio
#' @noRd
draw_logo_in_slot <- function(page, path, slot, page_height) {
  if (is.null(path) || !file.exists(path)) {
    return(page)
  }
  img <- png::readPNG(path)
  ratio <- dim(img)[2] / dim(img)[1]
  w <- min(slot["width"], slot["height"] * ratio)
  h <- w / ratio
  page +
    cowplot::draw_grob(
      grid::rasterGrob(img, interpolate = TRUE),
      x = slot["x"] + (slot["width"] - w) / 2,
      y = page_height - (slot["y"] + slot["height"]) + (slot["height"] - h) / 2,
      width = w,
      height = h
    )
}

#' Schéma d'une mise en page
#'
#' Dessine les blocs d'une mise en page (voir [ofb_layouts]) à partir de leurs
#' coordonnées, afin de visualiser leur emplacement sur la page. Les
#' emplacements de logos réunis (`logo_slot_12`, `logo_slot_34`) sont tracés en
#' pointillés. Toute nouvelle mise en page ajoutée à la liste des modèles est
#' automatiquement prise en charge.
#'
#' @param layout Nom du modèle de mise en page (par défaut `"a3-landscape"`).
#' @return Un objet `ggplot`, en coordonnées de page (mm, origine en haut à
#'   gauche).
#' @examples
#' plot_ofb_layout()
#' @concept maps
#' @export
plot_ofb_layout <- function(layout = "a3-landscape") {
  layouts <- .ofb_layouts
  if (!is.character(layout) || length(layout) != 1 || !layout %in% names(layouts)) {
    cli::cli_abort(
      "{.arg layout} doit \u00eatre l'un de {.val {names(layouts)}}."
    )
  }
  l <- layouts[[layout]]
  page_h <- unname(l$page["height"])

  blocks <- do.call(rbind, lapply(names(l), \(nm) {
    b <- l[[nm]]
    data.frame(
      name = nm,
      xmin = unname(b["x"]),
      xmax = unname(b["x"] + b["width"]),
      ymin = unname(b["y"]),
      ymax = unname(b["y"] + b["height"])
    )
  }))

  # Blocs d\u00e9passant la page : l'origine y est le bas du bloc (texte pivot\u00e9)
  overflow <- blocks$ymax > page_h + 1e-6
  h <- blocks$ymax - blocks$ymin
  blocks$ymin[overflow] <- blocks$ymin[overflow] - h[overflow]
  blocks$ymax[overflow] <- blocks$ymax[overflow] - h[overflow]

  blocks$is_page <- blocks$name == "page"
  blocks$merged <- grepl("^logo_slot_(12|34)$", blocks$name)
  blocks$label <- gsub("^logo_slot_", "logo ", blocks$name)
  blocks$label <- gsub("_", " ", blocks$label)
  blocks$label[blocks$is_page] <- ""
  blocks$cx <- (blocks$xmin + blocks$xmax) / 2
  blocks$cy <- ifelse(blocks$merged, blocks$ymin + 1, (blocks$ymin + blocks$ymax) / 2)
  blocks$angle <- ifelse(blocks$name == "project", 90, 0)

  ggplot2::ggplot(blocks) +
    ggplot2::geom_rect(
      ggplot2::aes(
        xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax,
        linetype = merged
      ),
      fill = NA,
      colour = "grey30",
      linewidth = 0.3
    ) +
    ggplot2::geom_text(
      ggplot2::aes(x = cx, y = cy, label = label, angle = angle),
      vjust = ifelse(blocks$merged, 1, 0.5),
      size = 2.8
    ) +
    ggplot2::scale_linetype_manual(values = c("FALSE" = "solid", "TRUE" = "dashed")) +
    ggplot2::scale_y_reverse() +
    ggplot2::coord_fixed(expand = FALSE) +
    ggplot2::guides(linetype = "none") +
    ggplot2::theme_void()
}
