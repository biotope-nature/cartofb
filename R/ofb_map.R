#' Créer une carte avec mise en page OFB
#'
#' @param main_map Objet ggplot de la carte principale
#' @param title Titre thématique de la carte
#' @param sources Vecteur de caractères nommé des sources de données
#'   (nom = type de donnée, valeur = source), par exemple
#'   `c("Données naturalistes" = "Biotope")`.
#' @param metadata Liste de métadonnées (date, project, crs). `date` est affichée
#'   telle quelle ; par défaut, "Editée le" suivi de la date du jour (jj/mm/aaaa).
#' @param locator_map Carte de localisation (NULL pour auto, FALSE ou "none" pour désactiver).
#'   Son fond de carte se règle avec `elements$locator_map_bg`.
#' @param title_geo Titre géographique optionnel
#' @param legend Légende ("auto" pour extraction automatique, objet grob, ou NULL)
#' @param branding Liste avec les chemins des logos (`main`, `partner`, `maker`)
#'   et optionnellement `slots`, vecteur nommé indiquant l'emplacement de chaque
#'   logo : 1 à 4 (en bas à droite, de gauche à droite), 12 ou 34 (emplacements 1 et 2, ou 3 et 4, réunis),
#'   5 (en haut à droite).
#'   Par défaut `c(maker = 1, partner = 2, main = 34)`. Exemple pour placer le logo
#'   OFB en haut à droite : `slots = c(main = 5)`.
#' @param elements Liste de réglages supplémentaires. Actuellement les fonds de
#'   carte : `main_map_bg` (carte principale) et `locator_map_bg` (carte de
#'   situation). Voir détails.
#' @param layout Nom de la mise en page ("a3-landscape")
#' @inheritParams common_params
#'
#' @details
#'
#' Par défaut, un fond de tuiles *OpenStreetMap France* est téléchargé sous la
#' carte principale et sous la carte de situation, avec un niveau de zoom
#' calculé automatiquement. Pour configurer les fonds de cartes, utiliser
#' l'argument `elements`, par exemple :
#'
#' ```
#' elements = list(
#'   main_map_bg = list(provider = "Esri.NatGeoWorldMap", zoom = 9),
#'   locator_map_bg = list(provider = "Esri.NatGeoWorldMap", zoom = 6)
#' )
#' ```
#'
#' `main_map_bg` et `locator_map_bg` sont des listes dont tous les champs sont
#' facultatifs (les valeurs absentes prennent la valeur par défaut) :
#'
#' \itemize{
#'   \item `provider` : fournisseur de tuiles (défaut `"OpenStreetMap.France"`),
#'     voir [maptiles::get_tiles()]. Les fournisseurs disponibles sont listés
#'     par `names(maptiles::get_providers())`.
#'   \item `zoom` : niveau de zoom entier (de 0 à 22), ou `"auto"` / `NULL`
#'     (défaut) pour le calculer d'après l'emprise, la largeur de la carte dans
#'     le layout et `dpi`. Pour `locator_map_bg` uniquement, un entier négatif
#'     est relatif au zoom de la carte principale (`-3` : 3 niveaux de moins,
#'     sans descendre sous 0), ce qui garantit une carte de situation plus
#'     grossière, quel que soit le zoom de la carte principale.
#'   \item `dpi` : résolution cible pour le zoom automatique (défaut 300).
#'   \item `max_zoom` : zoom maximal pour le zoom automatique (défaut 18 ;
#'     10 pour la carte de situation).
#'   \item `retina` : tuiles haute définition si le fournisseur les propose
#'     (défaut `TRUE`).
#'   \item `apikey` : clé d'API, pour les fournisseurs qui en exigent une (à lire
#'     de préférence avec `Sys.getenv()` plutôt qu'à écrire en clair).
#'   \item `cachedir` : dossier de cache des tuiles, pour éviter de les
#'     retélécharger.
#' }
#'
#' Mettre `main_map_bg = FALSE` (ou `locator_map_bg = FALSE`) désactive le
#' téléchargement : mode hors ligne, sans fond de carte. Pour supprimer toute la
#' carte de situation, utiliser plutôt `locator_map = FALSE`. Les crédits des
#' fournisseurs utilisés sont ajoutés automatiquement au bloc de métadonnées.
#'
#' Pour choisir l'emplacement des logos, utiliser `branding$slots`, un vecteur
#' nommé associant chaque logo (`main`, `partner`, `maker`) à un emplacement :
#' 1 à 4 (en bas à droite, de gauche à droite), 12 ou 34 (occupent respectivement
#' les emplacements 1 et 2, ou 3 et 4, pour un logo rectangulaire) ou 5 (en haut
#' à droite, au-dessus de la carte de situation). Les logos non précisés gardent
#' leur emplacement par défaut (`maker` = 1, `partner` = 2, `main` = 34) et deux
#' logos ne peuvent pas occuper le même emplacement (le 12 occupe le 1 et le 2,
#' le 34 occupe le 3 et le 4). Par exemple, pour placer le logo du createur
#' en haut à droite :
#'
#' ```
#' branding = list(
#'   partner = "partner.png",
#'   slots = c(maker = 5)
#' )
#' ```
#'
#' Voir [ofb_layouts] pour la position exacte de chaque emplacement.
#'
#' La police Marianne est appliquée à tous les textes de la carte dès lors
#' qu'elle est chargée (ce qui est le cas par défaut, voir
#' [load_Marianne_font()]). Pour qu'elle soit effectivement rendue, exporter la
#' carte avec [save_ofb_map()], qui active `{showtext}` pendant l'export. Un
#' export direct avec `ggplot2::ggsave()` utilise la police par défaut en PNG et
#' échoue en PDF, sauf si `{showtext}` a été activé au préalable.
#'
#' @seealso
#' Pour des exemples et plus de détails, consultez la vignette `vignette("a03_layout", package = "cartofb")`.
#'
#' @references <https://github.com/riatelab/maptiles>
#'
#' @return Objet ggplot avec la composition complète
#' @concept maps
#' @export
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' pred_tbl <- system.file("extdata/anatides-macreuse-noire.gpkg", package = "cartofb") |>
#'   sf::read_sf(layer = "Fine scale density predictions") |>
#'   dplyr::filter(SURVEY_ID == "02")
#' p <- ggplot() +
#'   geom_sf(aes(fill = heatmap_density), data = pred_tbl, colour = NA)
#'
#' title <- "Densité relative des Macreuses noires"
#' sources <- c("Données naturalistes" = "Biotope")
#'
#' # Fonds de carte par défaut (OpenStreetMap France, zoom automatique)
#' ofb_map(p, title, sources)
#'
#' # Autre fournisseur et zoom fixé
#' ofb_map(
#'   p, title, sources,
#'   elements = list(
#'     main_map_bg = list(provider = "Esri.NatGeoWorldMap", zoom = 9),
#'     locator_map_bg = list(provider = "Esri.NatGeoWorldMap", zoom = 6)
#'   )
#' )
#'
#' # Hors ligne : sans fond de carte ni carte de situation
#' ofb_map(
#'   p, title, sources,
#'   locator_map = FALSE,
#'   elements = list(main_map_bg = FALSE)
#' )
#' }
ofb_map <- function(
    main_map,
    title,
    sources,
    metadata = list(),
    locator_map = NULL,
    title_geo = NULL,
    legend = "auto",
    branding = list(),
    elements = list(),
    layout = "a3-landscape",
    verbose = getOption("cartofb.verbosity", default = 1)
) {
  match.call() |>
    as.list() |>
    validate_ofb_guidelines(verbose)

  # Tout est validé avant le moindre téléchargement de tuiles
  validate_ofb_map_inputs(
    title = title,
    sources = sources,
    metadata = metadata,
    locator_map = locator_map,
    title_geo = title_geo,
    branding = branding,
    elements = elements,
    layout = layout
  )
  # "none" is a documented alias of FALSE
  if (identical(locator_map, "none")) {
    locator_map <- FALSE
  }
  main_bg <- resolve_bg(
    elements$main_map_bg,
    .default_main_map_bg,
    arg = "elements$main_map_bg"
  )
  locator_bg <- if (is.null(locator_map)) {
    resolve_bg(
      elements$locator_map_bg,
      .default_locator_map_bg,
      arg = "elements$locator_map_bg",
      relative_zoom = TRUE
    )
  }
  if (is.null(main_bg) && !is.null(locator_bg) &&
      is.numeric(locator_bg$zoom) && locator_bg$zoom < 0) {
    cli::cli_abort(c(
      "Un {.field zoom} n\u00e9gatif de {.arg elements$locator_map_bg} est relatif \u00e0 la carte principale.",
      "i" = "Il est inutilisable avec {.code main_map_bg = FALSE} : indiquer un zoom positif."
    ))
  }
  slots <- resolve_logo_slots(branding$slots)

  if (is.null(metadata$date)) {
    metadata$date <- format(Sys.Date(), format = "Edit\u00e9e le %d/%m/%Y")
  }
  if (is.null(metadata$project)) {
    metadata$project <- paste0('Projet R "', basename(normalizePath(".")), '".')
  }
  metadata$project <- paste(metadata$project, getOption("cartofb.package_sign"))
  if (is.null(metadata$crs)) {
    metadata$crs <- 2154
  }
  if (is.null(branding$main)) {
    branding$main <- system.file(
      "logos/ofb-rectangle.png",
      package = "cartofb"
    )
  }
  if (is.null(branding$maker)) {
    branding$maker <- getOption("cartofb.maker_logo")
  }

  l <- .ofb_layouts[[layout]]

  # Marianne is applied whenever it is registered: showtext, which renders it,
  # is only activated at export time (see `save_ofb_map()`)
  font_family <- if (marianne_is_registered()) "Marianne" else ""
  theme_map <- function() {
    theme_ofb() +
      ggplot2::theme(text = ggplot2::element_text(family = font_family))
  }

  # cowplot measures text (e.g. the legend) on its own null device while
  # building the plots: showtext must be active there, otherwise the Marianne
  # family is unknown
  if (marianne_is_registered()) {
    previous_null_device <- cowplot::set_null_device(showtext_null_device)
    on.exit(cowplot::set_null_device(previous_null_device), add = TRUE)
  }

  plot_extent <- bbox_from_plot(main_map, crs = metadata$crs)
  main_extent <- bbox_main_map(plot_extent, layout = layout, crs = metadata$crs)
  # La carte de situation est dessinée (et ses tuiles sont servies) en Web
  # Mercator : son emprise y est calculée directement, ce qui garantit son
  # rapport d'aspect et reste valide à l'échelle d'un continent
  locator_extent <- bbox_locator_map(main_extent, layout = layout, crs = 3857)

  main_extent_crs <- sf::st_transform(main_extent, crs = metadata$crs)
  # Le zoom de la carte principale sert de référence à un zoom relatif de la
  # carte de situation, qui est construite en premier
  main_zoom <- if (!is.null(main_bg)) {
    bg_zoom(main_extent_crs, main_bg, width_mm = unname(l$main_map["width"]))
  }

  if (is.null(locator_map)) {
    locator_map <- build_locator_map(
      main_extent,
      locator_extent,
      bg = locator_bg,
      width_mm = unname(l$locator_map["width"]),
      main_zoom = main_zoom,
      theme_map = theme_map
    )
  }

  main_map <- add_bg_layer(
    main_map,
    main_extent_crs,
    bg = main_bg,
    width_mm = unname(l$main_map["width"])
  )

  if (identical(legend, "auto")) {
    legend <- (
      main_map +
        theme_map() +
        ggplot2::theme(
          legend.justification = c(0, 1),
          legend.box.just = "left"
        )
    ) |>
      cowplot::get_legend()
  }

  main_map_themed <- build_main_map(
    main_map,
    main_extent,
    crs = metadata$crs,
    theme_map = theme_map
  )

  page <- cowplot::ggdraw(
    xlim = c(0, l$page["width"]),
    ylim = c(0, l$page["height"])
  ) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(
        fill = getOption("cartofb.canvas_background", default = "white")
      )
    )

  page <- page |>
    draw_block(l, "main_map", main_map_themed)
  if (!isFALSE(locator_map)) {
    page <- draw_block(page, l, "locator_map", locator_map)
  }
  if (!is.null(legend)) {
    page <- draw_block(page, l, "legend", legend, halign = 0, valign = 1)
  }

  title_wrapped <- paste(
    strwrap(title, width = getOption("cartofb.wrap_title", default = 160)),
    collapse = "\n"
  )
  page <- draw_block(
    page, l, "title",
    page_text_grob(title_wrapped, font_family, fontsize = 14, lineheight = 0.8)
  )

  if (!is.null(title_geo)) {
    page <- draw_block(
      page, l, "title_geo",
      page_text_grob(
        toupper(title_geo), font_family,
        fontsize = 16, fontface = "bold"
      )
    )
  }

  used_providers <- list(main_bg$provider, locator_bg$provider) |>
    Filter(f = Negate(is.null)) |>
    unique()
  page <- draw_block(
    page, l, "metadata",
    page_text_grob(
      build_text_block(sources, metadata, used_providers),
      font_family,
      fontsize = 9
    )
  )

  page <- draw_block(
    page, l, "project",
    page_text_grob(metadata$project, font_family, fontsize = 8, rot = 90)
  )

  for (logo in names(slots)) {
    page <- draw_logo_in_slot(
      page,
      path = branding[[logo]],
      slot = l[[paste0("logo_slot_", slots[[logo]])]],
      page_height = l$page["height"]
    )
  }

  page
}

#' Vérifie les arguments de `ofb_map()` avant tout téléchargement
#' @noRd
validate_ofb_map_inputs <- function(
    title,
    sources,
    metadata,
    locator_map,
    title_geo,
    branding,
    elements,
    layout
) {
  is_string <- function(x) is.character(x) && length(x) == 1 && !is.na(x)

  if (!is_string(layout) || !layout %in% names(.ofb_layouts)) {
    cli::cli_abort("La mise en page (layout) {.val {layout}} est inconnue.")
  }
  if (!is_string(title)) {
    cli::cli_abort("{.arg title} doit \u00eatre une cha\u00eene de caract\u00e8res unique.")
  }
  if (!is.null(title_geo) && !is_string(title_geo)) {
    cli::cli_abort("{.arg title_geo} doit \u00eatre {.code NULL} ou une cha\u00eene de caract\u00e8res unique.")
  }
  if (!is.character(sources) || length(sources) == 0 || anyNA(sources) ||
      is.null(names(sources)) || any(!nzchar(names(sources)))) {
    cli::cli_abort("{.arg sources} doit \u00eatre un vecteur de caract\u00e8res nomm\u00e9.")
  }
  for (arg in c("metadata", "branding", "elements")) {
    if (!is.list(get(arg))) {
      cli::cli_abort("{.arg {arg}} doit \u00eatre une liste.")
    }
  }
  if (!(is.null(locator_map) || isFALSE(locator_map) ||
        identical(locator_map, "none") || inherits(locator_map, "ggplot"))) {
    cli::cli_abort(
      "{.arg locator_map} doit \u00eatre {.code NULL}, {.code FALSE}, {.val none} ou un objet ggplot."
    )
  }
  if (!is.null(metadata$crs) && is.na(sf::st_crs(metadata$crs))) {
    cli::cli_abort("{.field metadata$crs} n'est pas un CRS valide.")
  }
  invisible(TRUE)
}

#' Ajoute un fond de tuiles sous les couches existantes d'une carte
#' @param extent Emprise (`sf`/`sfc`) dans le CRS de la carte.
#' @param bg Liste issue de `resolve_bg()`, ou `NULL` (pas de fond).
#' @noRd
add_bg_layer <- function(map, extent, bg, width_mm, main_zoom = NULL) {
  if (is.null(bg)) {
    return(map)
  }
  tile <- fetch_bg_tile(extent, bg, width_mm = width_mm, main_zoom = main_zoom)
  bg_layer <- tidyterra::geom_spatraster_rgb(data = tile, maxcell = Inf)
  if (is.list(bg_layer) && !inherits(bg_layer, "Layer")) {
    # tidyterra returns a list of ggplots/geoms, grab the Layer class specifically
    bg_layer <- bg_layer[[1]]
  }
  map$layers <- c(list(bg_layer), map$layers)
  map
}

#' Carte de situation : fond (optionnel) et emprise de la carte principale
#' @param bg Liste issue de `resolve_bg()`, ou `NULL` (pas de fond).
#' @noRd
build_locator_map <- function(
    main_extent,
    locator_extent,
    bg,
    width_mm,
    main_zoom = NULL,
    theme_map
) {
  locator_extent_proj <- .bbox_polygon_in_crs(locator_extent, 3857)
  locator_bbox <- sf::st_bbox(locator_extent_proj)

  ggplot2::ggplot() |>
    add_bg_layer(
      locator_extent_proj,
      bg = bg,
      width_mm = width_mm,
      main_zoom = main_zoom
    ) +
    ggplot2::geom_sf(
      data = .bbox_polygon_in_crs(main_extent, 3857),
      fill = NA,
      color = .ofb_colors$qual[4],
      alpha = 0.35,
      linewidth = 0.5
    ) +
    ggplot2::coord_sf(
      xlim = locator_bbox[c(1, 3)],
      ylim = locator_bbox[c(2, 4)],
      expand = FALSE,
      crs = 3857
    ) +
    theme_map()
}

#' Carte principale : échelle, flèche du nord, emprise et thème
#' @noRd
build_main_map <- function(main_map, main_extent, crs, theme_map) {
  extent_proj <- sf::st_transform(main_extent, crs = crs)
  extent_bbox <- sf::st_bbox(extent_proj)

  main_map +
    annotation_scales_ofb(nautical = bbox_has_sea(main_extent)) +
    annotation_north_arrow_ofb() +
    ggplot2::coord_sf(
      xlim = extent_bbox[c(1, 3)],
      ylim = extent_bbox[c(2, 4)],
      expand = FALSE,
      crs = crs
    ) +
    theme_map() +
    ggplot2::theme(legend.position = "none")
}

#' Dessine un bloc d'une mise en page (`.ofb_layouts`) sur la page
#'
#' @param page Objet `ggdraw`.
#' @param l Mise en page (élément de `.ofb_layouts`).
#' @param block Nom du bloc dans `l`.
#' @param content Un objet ggplot (dessiné avec `draw_plot()`) ou un grob.
#' @param ... Transmis à `cowplot::draw_grob()` (ex. `halign`, `valign`).
#' @noRd
draw_block <- function(page, l, block, content, ...) {
  b <- l[[block]]
  args <- list(
    content,
    x = b["x"],
    y = l$page["height"] - (b["y"] + b["height"]),
    width = b["width"],
    height = b["height"]
  )
  draw <- if (inherits(content, "ggplot")) {
    cowplot::draw_plot
  } else {
    cowplot::draw_grob
  }
  page + do.call(draw, c(args, list(...)))
}

#' Texte aligné en haut à gauche, aux couleurs de l'OFB
#' @param ... Paramètres supplémentaires de `grid::gpar()`.
#' @noRd
page_text_grob <- function(label, font_family, rot = 0, ...) {
  grid::textGrob(
    label,
    x = 0,
    y = 1,
    just = c("left", "top"),
    rot = rot,
    gp = grid::gpar(fontfamily = font_family, col = .ofb_colors$blues[1], ...)
  )
}

#' Bloc de texte : sources, date, CRS et crédits des fonds de carte
#' @noRd
build_text_block <- function(sources, metadata, used_providers) {
  sources_text <- paste(names(sources), sources, sep = " : ", collapse = "\n")
  tiles_attribution_text <- paste(
    strwrap(
      paste(
        vapply(used_providers, FUN = maptiles::get_credit, FUN.VALUE = character(1)),
        collapse = ", "
      ),
      width = 50
    ),
    collapse = "\n"
  )
  metadata_text <- paste0(
    metadata$date, "\n",
    "Syst\u00e8me de coordonn\u00e9es EPSG :", metadata$crs, "\n",
    if (length(used_providers) > 0) {
      paste0("Fonds de carte :", "\n", tiles_attribution_text)
    }
  )
  paste(sources_text, metadata_text, sep = "\n\n")
}
