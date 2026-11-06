#' @name ofb-sea-mask
#' @title Masque interne des terres émergées
#' @description
#' `.ofb_land_mask` est un objet `sfc` (CRS 'EPSG:4326') représentant
#' l'ensemble des terres émergées à l'échelle mondiale (résolution 1:50m, y compris les îles
#' des DROM-COM, voir `data-raw/sea-mask.R`). Il sert de référence pour [bbox_has_sea()] :
#' la mer/l'océan est définie comme son complément.
#' @keywords internal
NULL

#' Détecter la présence de mer/océan dans une emprise
#'
#' Teste si une boîte englobante ("bbox") intersecte une surface de mer ou
#' d'océan non négligeable, en comparant son emprise au masque interne des
#' terres émergées. Utile par exemple pour savoir s'il est pertinent
#' d'ajouter une barre d'échelle en milles nautiques sur une carte (voir
#' [annotation_scales_ofb()]).
#'
#' @param bbox Un objet bbox ou pouvant être converti en boîte englobante
#'   avec [sf::st_bbox()] (e.g. un objet `sfc`). Si son CRS n'est pas défini,
#'   'EPSG:4326' est supposé.
#' @param min_area Surface minimale (en km²) de mer/océan présente dans la
#'   bbox pour considérer que la mer est effectivement présente. Par défaut
#'   100 km² (soit l'équivalent d'un carré de 10 km de côté). Ce seuil vise
#'   les cartes typiques de l'OFB (échelles communale à régionale) : le masque
#'   interne étant au 1:50m, le trait de côte y est décalé de quelques
#'   kilomètres par endroits, ce qui produit de fausses « bandes de mer » le
#'   long des côtes. Un seuil nul les considérerait comme de la mer.
#'   Utiliser `min_area = 0` pour détecter toute intersection.
#' @param max_sea_share Part de la bbox (entre 0 et 1) occupée par la mer
#'   au-delà de laquelle un avertissement est émis lorsque la mer n'est pas
#'   retenue car sa surface est inférieure à `min_area`. Par défaut 0,3 (30 %).
#'
#' @return `TRUE` si la surface de mer/océan dans la bbox dépasse
#'   `min_area` ou si la bbox est entièrement en mer (quelle que soit sa
#'   taille), `FALSE` sinon.
#'
#' @concept bbox
#' @export
#' @examples
#' library(sf)
#' bbox_coast <- st_bbox(c(xmin = -4.8, ymin = 47.5, xmax = -3.5, ymax = 48.8), crs = 4326)
#' bbox_inland <- st_bbox(c(xmin = 3.0, ymin = 45.0, xmax = 4.0, ymax = 46.0), crs = 4326)
#'
#' bbox_has_sea(bbox_coast)
#' bbox_has_sea(bbox_inland)
bbox_has_sea <- function(bbox, min_area = 100, max_sea_share = 0.3) {
  bbox_sfc <- .densified_bbox_polygon(sf::st_bbox(bbox))

  if (is.na(sf::st_crs(bbox_sfc))) {
    cli::cli_alert_warning("Le syst\u00e8me de r\u00e9f\u00e9rence de coordonn\u00e9es (CRS) n'a pas pu \u00eatre extrait de l'argument ({.code bbox}), le CRS sera suppos\u00e9 \u00eatre 'EPSG:4326'.")
    bbox_sfc <- sf::st_set_crs(bbox_sfc, 4326)
  }
  bbox_poly <- sf::st_transform(bbox_sfc, crs = 4326)

  # Même limitation que `bbox_locator_map()` : s2 est capricieux sur des
  # géométries mondiales en coordonnées géographiques.
  .old_s2 <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(.old_s2)))

  # Un échec GEOS (p. ex. `TopologyException`) ne doit pas faire échouer
  # tout `ofb_map()` : on retombe sur le comportement historique (échelle
  # nautique ajoutée).
  areas <- tryCatch(
    .sea_areas_km2(bbox_poly),
    error = function(e) {
      cli::cli_alert_warning(
        "La d\u00e9tection de la mer a \u00e9chou\u00e9 ({conditionMessage(e)}) ; la mer est suppos\u00e9e pr\u00e9sente."
      )
      NULL
    }
  )
  if (is.null(areas) || areas$all_sea) {
    return(TRUE)
  }
  sea_area_km2 <- areas$sea_km2

  has_sea <- sea_area_km2 > min_area

  # Le seuil `min_area` peut masquer une mer pourtant bien visible sur une
  # petite carte : on prévient dans ce cas.
  sea_share <- sea_area_km2 / areas$total_km2
  if (!has_sea && sea_share > max_sea_share) {
    cli::cli_warn(c(
      "La mer occupe {round(100 * sea_share)}\u00a0% de l'emprise mais sa surface ({round(sea_area_km2, 1)} km\u00b2) est inf\u00e9rieure \u00e0 {.arg min_area} ({min_area} km\u00b2).",
      "i" = "Aucune pr\u00e9sence de mer n'est retenue ; r\u00e9duire {.arg min_area} si n\u00e9cessaire."
    ))
  }

  has_sea
}

# Surfaces (km²) de mer et totale d'une bbox en lon/lat. `all_sea` vaut `TRUE`
# si la bbox n'intersecte aucune terre (présence de mer quelle que soit sa
# taille). Suppose s2 désactivé pour les opérations planaires.
#' @noRd
.sea_areas_km2 <- function(bbox_poly) {
  touches_land <- suppressMessages(suppressWarnings(
    sf::st_intersects(bbox_poly, .ofb_land_mask, sparse = FALSE)
  ))
  if (!any(touches_land)) {
    return(list(all_sea = TRUE, sea_km2 = NA_real_, total_km2 = NA_real_))
  }

  # La mer est le complément des terres : bbox privée du masque terrestre.
  sea_part <- suppressMessages(suppressWarnings(
    sf::st_difference(bbox_poly, .ofb_land_mask)
  ))

  suppressMessages(sf::sf_use_s2(TRUE))
  sea_km2 <- if (length(sea_part) == 0 || all(sf::st_is_empty(sea_part))) {
    0
  } else {
    as.numeric(sum(sf::st_area(sea_part))) / 1e6
  }

  list(
    all_sea = FALSE,
    sea_km2 = sea_km2,
    total_km2 = as.numeric(sf::st_area(bbox_poly)) / 1e6
  )
}

# Polygone de la bbox avec `n` sommets par côté, dans son CRS d'origine.
# Les côtés d'une bbox projetée ne sont pas des segments droits en lon/lat :
# densifier avant `st_transform()` évite de les approximer par la seule
# droite entre les 4 coins.
#' @noRd
.densified_bbox_polygon <- function(bbox, n = 50) {
  xs <- seq(bbox[["xmin"]], bbox[["xmax"]], length.out = n + 1)
  ys <- seq(bbox[["ymin"]], bbox[["ymax"]], length.out = n + 1)

  ring <- rbind(
    cbind(xs, bbox[["ymin"]]),
    cbind(bbox[["xmax"]], ys[-1]),
    cbind(rev(xs)[-1], bbox[["ymax"]]),
    cbind(bbox[["xmin"]], rev(ys)[-1])
  )

  sf::st_sfc(sf::st_polygon(list(ring)), crs = sf::st_crs(bbox))
}
