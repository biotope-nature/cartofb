
#' Extraire la boîte englobante ("bbox") d'un graphique `ggplot`
#'
#' @param plot Un objet ggplot
#' @inheritParams common_params
#'
#' @return Un objet bbox (boîte englobante de type 'sf') dans le CRS spécifié
#'
#' @concept bbox
#' @export
#'
#' @examples
#' library(ggplot2)
#' library(sf)
#'
#' nc <- st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
#' p <- ggplot(nc) + geom_sf()
#'
#' bbox_from_plot(p)
bbox_from_plot <- function(plot, crs = 4326) {
  gb <- ggplot2::ggplot_build(plot)

  # Extract axis ranges from panel parameters
  panel_params <- gb$layout$panel_params[[1]]

  # Retrieve range limits
  if (!is.null(panel_params$x.range)) {
    xlim <- panel_params$x.range
    ylim <- panel_params$y.range
  } else if (!is.null(panel_params$x_range)) {
    xlim <- panel_params$x_range
    ylim <- panel_params$y_range
  } else {
    cli::cli_abort("Impossible d'extraire les coordonn\u00e9es 'bbox' du graphique ggplot.")
  }

  # Get plot CRS if available, default to 4326
  plot_crs <- panel_params$crs
  if (is.null(plot_crs)) {
    cli::cli_alert_warning("Le syst\u00e8me de r\u00e9f\u00e9rence de coordonn\u00e9es (CRS) n'a pas pu \u00eatre extrait du graphique, le CRS sera suppos\u00e9 \u00eatre 'EPSG:4326'.")
    plot_crs <- sf::st_crs(4326)
  }

  # Create a bounding box polygon in plot CRS
  out <- sf::st_bbox(
    c(
      xmin = xlim[1], ymin = ylim[1],
      xmax = xlim[2], ymax = ylim[2]
    ),
    crs = plot_crs
  )

  # Transform to requested output CRS (default WGS84 EPSG:4326). The edges are
  # densified first: reprojecting only the 4 corners misses the part of the
  # extent that bulges beyond them, which matters at continental scale.
  if (sf::st_crs(crs) != plot_crs) {
    out <- .bbox_polygon_in_crs(out, crs)
  } else {
    out <- sf::st_as_sfc(out)
  }

  return(out)
}

# Polygone d'une bbox, densifié dans son CRS d'origine puis exprimé dans `crs`.
# À l'échelle d'un continent, les côtés d'un rectangle projeté ne sont pas des
# segments droits dans un autre CRS : l'emprise de leur seule reprojection des
# 4 coins est trop petite (voir `.densified_bbox_polygon()`).
#' @noRd
.bbox_polygon_in_crs <- function(bbox, crs, n = 50) {
  out <- .densified_bbox_polygon(sf::st_bbox(bbox), n = n)
  if (!isTRUE(sf::st_crs(out) == sf::st_crs(crs))) {
    out <- sf::st_transform(out, crs = crs)
  }
  out
}

# Limite en latitude du Web Mercator (EPSG:3857) : au-delà, les ordonnées sont
# infinies et aucune tuile n'existe.
.mercator_max_lat <- 85.0511287798

#' @name bbox-internals
#' @title Utilitaires "bbox"
#'
#' @description
#' `bbox_aspect` permet de calculer le rapport d'aspect d'une boîte englobante ("bbox")
#'
#' @inheritParams bbox_with_aspect
#'
#' @keywords internal
#'
#' @examples
#' \dontrun{
#' bbox <- sf::st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)
#'
#' bbox_aspect(bbox)
#' bbox_center(bbox)
#' bbox_dims(bbox)
#' }
bbox_aspect <- function(bbox) {
  bbox_vec <- sf::st_bbox(bbox)

  width  <- bbox_vec["xmax"] - bbox_vec["xmin"]
  height <- bbox_vec["ymax"] - bbox_vec["ymin"]

  unname(height / width)
}

#' @name bbox-internals
bbox_center <- function(bbox) {
  bbox_vec <- sf::st_bbox(bbox)

  x <- unname((bbox_vec["xmin"] + bbox_vec["xmax"]) / 2)
  y <- unname((bbox_vec["ymin"] + bbox_vec["ymax"]) / 2)

  c(x = x, y = y)
}

#' @name bbox-internals
bbox_dims <- function(bbox, half = FALSE) {
  bbox_vec <- sf::st_bbox(bbox)

  width  <- unname(bbox_vec["xmax"] - bbox_vec["xmin"])
  height <- unname(bbox_vec["ymax"] - bbox_vec["ymin"])

  out <- c(width = width, height = height)
  out <- if (half) { out / 2 } else { out }

  out
}

#' Ajuster une boîte englobante ("bbox") selon un rapport d'aspect cible
#'
#' L'objectif est d'obtenir un objet bbox avec le rapport d'aspect spécifié
#' et ayant le même centre que la boîte englobante fournie en entrée.
#'
#' Cette fonction est utile pour connaître les coordonnées de la zone
#' couverte par une carte qui occuperait un rectangle avec le rapport
#' d'aspect spécifié.
#'
#' @param bbox Un objet bbox ou pouvant être converti en boîte englobante
#'    avec [sf::st_bbox()] (e.g. un  object `sfc`).
#' @param aspect Rapport d'aspect cible ("aspect ratio" = Hauteur/Largeur).
#' @param method De quelle façon l'ajustement doit être effectué.
#'  "expand" (défaut) retournera une boîte englobante plus grande que l'objet en entrée, alors que "shrink" retournera une boîte englobante plus petite.
#' @inheritParams common_params
#'
#' @details Laisser `crs = NULL` pour conserver le même CRS que la `bbox` en entrée.
#'
#' @concept bbox
#' @export
#'
#' @examples
#' # Création d'une bbox
#' library(sf)
#' bbox <- st_bbox(c(xmin = 0, ymin = 0, xmax = 10, ymax = 8), crs = 4326)
#' polygon <- st_as_sfc(bbox)
#'
#' # bbox1 est plus grande que bbox
#' bbox1 <- bbox_with_aspect(bbox, aspect = 1)
#' plot(bbox1, border = "red")
#' plot(polygon, add = TRUE) ; plot(st_centroid(polygon), add = TRUE)
#'
#' # bbox2 a le même rapport d'aspect que bbox1 mais est plus petite que bbox
#' bbox2 <- bbox_with_aspect(bbox, aspect = 1, method = "shrink")
#' plot(bbox1, border = "red")
#' plot(polygon, add = TRUE) ; plot(st_centroid(polygon), add = TRUE)
#' plot(bbox2, border = "blue", add = TRUE)
bbox_with_aspect <- function(
    bbox,
    aspect,
    crs = NULL,
    method = c("expand", "shrink")
) {
  method <- match.arg(method)

  if (aspect <= 0) {
    cli::cli_abort("Le rapport d'aspect cible ({.code aspect}) doit \u00eatre strictement positif (ici il vaut {.val {aspect}}).")
  }

  if (is.null(crs)) {
    crs <- sf::st_crs(bbox)
    if (is.null(crs)) {
      cli::cli_alert_warning("Le syst\u00e8me de r\u00e9f\u00e9rence de coordonn\u00e9es (CRS) n'a pas pu \u00eatre extrait de l'argument ({.code bbox}), le CRS sera suppos\u00e9 \u00eatre 'EPSG:4326'.")
      crs <- 4326
    }
  }

  bbox_transformed <- sf::st_transform(bbox, crs = crs)

  center <- bbox_center(bbox_transformed)
  size <- bbox_dims(bbox_transformed)
  current_ratio <- bbox_aspect(bbox_transformed)

  test_value <- method == "expand"
  if ((current_ratio > aspect) == test_value) {
    # Emprise trop étroite/haute : élargir en X
    size["width"] <-  size["height"] / aspect
  } else {
    # Emprise trop large/basse : agrandir en Y
    size["height"] <-  size["width"] * aspect
  }

  out <- c(
    xmin = unname(center["x"] - size["width"]/2),
    ymin = unname(center["y"] - size["height"]/2),
    xmax = unname(center["x"] + size["width"]/2),
    ymax = unname(center["y"] + size["height"]/2)
  )
  out <- sf::st_as_sfc(sf::st_bbox(out, crs = crs))

  out
}

#' @rdname map-bounding-boxes
#' @title Création de boîtes englobantes pour les cartes
#'
#' @description `bbox_main_map` se concentre sur la carte principale.
#'
#' @param aspect Rapport d'aspect cible ("aspect ratio" = Hauteur/Largeur).
#'   Voir \code{\link[=bbox_main_map]{Details}}.
#' @param layout Nom de la mise en page (voir [ofb_layouts]) dont on déduit le
#'   rapport d'aspect lorsque `aspect = NULL`. Par défaut `"a3-landscape"`.
#' @inheritParams common_params
#'
#' @details `aspect = NULL` pour prendre les dimensions de la carte principale de la mise en page `layout`.
#'   Un `aspect` explicite l'emporte sur `layout`.
#' @details Laisser `crs = NULL` pour utiliser le système 'EPSG:4326'.
#'
#' @concept bbox
#' @export
#' @examples
#' \dontrun{
#' plot <- NULL
#' bbox_for_main_map <- bbox_main_map(bbox_from_plot(plot))
#' bbox_for_locator_map <- bbox_locator_map(bbox_for_main_map)
#' }
bbox_main_map <- function(
    bbox,
    aspect = NULL,
    crs = NULL,
    layout = "a3-landscape",
    verbose = getOption("cartofb.verbosity", default = 1)
) {
  bbox_vec <- sf::st_bbox(bbox)

  if (is.null(aspect)) {
    aspect <- layout_aspect(layout, "main_map")
    if (verbose >= 2) {
      cli::cli_alert_info("L'argument {.code aspect} retenu correspond \u00e0 la carte principale de la mise en page {.code {layout}}, soit {.val {aspect}}.")
    }
  }

  if (is.null(crs)) {
    crs <- 4326
    if (verbose >= 2) {
      cli::cli_alert_info("Le syst\u00e8me de r\u00e9f\u00e9rence de coordonn\u00e9es (CRS) utilis\u00e9 sera 'EPSG:4326'.")
    }
  }

  out <- bbox |>
    bbox_with_aspect(aspect = aspect, crs = crs)

  out
}

#' @rdname map-bounding-boxes
#' @description `bbox_locator_map` se concentre sur la carte de situation.
#'
#' @inheritParams bbox_with_aspect
#' @param method La méthode à utiliser pour construite la boite englobante.
#'   Pour le moment seule la méthode "mult" est disponible.
#' @param zoomout Avec la méthode "mult", le facteur de zoom pour la prise de recul sur la carte.
#' @inheritParams common_params
#'
#' @details La méthode `"mult"` consiste à agrandir la boîte englobante de la carte principale
#' en appliquant un tampon ("buffer") dont la distance (en degrés) est calculée en fonction de
#' des dimensions bbox en entrée et selon le facteur de zoom spécifié. La carte de
#' situation reposant sur un fond de tuiles Web Mercator, l'emprise obtenue est
#' limitée au monde entier en longitude et à ±85,05° en latitude : à l'échelle
#' d'un continent, le tampon ne peut ainsi pas dépasser ces limites.
#' Pour un `crs` projeté localement (comme EPSG:2154), une emprise de cette taille
#' n'a pas toujours de sens : préférer alors `crs = 3857`.
#' @export
bbox_locator_map <- function(
    bbox,
    aspect = NULL,
    crs = NULL,
    method = "mult",
    zoomout = 2,
    layout = "a3-landscape",
    verbose = getOption("cartofb.verbosity", default = 1)
) {
  bbox_vec <- bbox |>
    .bbox_polygon_in_crs(4326) |>
    sf::st_bbox()

  if (is.null(aspect)) {
    aspect <- layout_aspect(layout, "locator_map")

    if (verbose >= 2) {
      cli::cli_alert_info("L'argument {.code aspect} retenu correspond \u00e0 la carte de situation de la mise en page {.code {layout}}, soit {.val {aspect}}.")
    }
  }

  method <- match.arg(method)
  if (method == "mult") {
    if (zoomout <= 1) {
      cli::cli_abort("L'argument {.code zoomout} devrait \u00eatre strictement sup\u00e9rieur \u00e0 1 (ici il vaut {.val {zoomout}}).")
    }

    dist_max <- sqrt(Reduce("*", bbox_dims(bbox_vec)))
    dist <- dist_max * (zoomout - 1)

    if (is.null(crs)) {
      crs <- 4326
      if (verbose >= 2) {
        cli::cli_alert_info("Le syst\u00e8me de r\u00e9f\u00e9rence de coordonn\u00e9es (CRS) utilis\u00e9 sera 'EPSG:4326'.")
      }
    }

    # Tampon en degrés, borné au domaine valide du Web Mercator : sur une
    # emprise continentale, il dépasserait sinon les 90° de latitude.
    clamp <- function(x, lim) pmin(pmax(x, -lim), lim)
    bbox_buffered <- sf::st_bbox(
      c(
        xmin = clamp(bbox_vec[["xmin"]] - dist, 180),
        ymin = clamp(bbox_vec[["ymin"]] - dist, .mercator_max_lat),
        xmax = clamp(bbox_vec[["xmax"]] + dist, 180),
        ymax = clamp(bbox_vec[["ymax"]] + dist, .mercator_max_lat)
      ),
      crs = 4326
    ) |>
      .bbox_polygon_in_crs(crs)
    out <- bbox_with_aspect(bbox_buffered, aspect = aspect, crs = crs)
  }

  out
}
