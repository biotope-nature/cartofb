
#' @name ofb-colors
#' @title Couleurs du thème OFB
#' @examples
#' get(".ofb_colors", envir = asNamespace("cartofb"))
#' @keywords internal
NULL

.ofb_colors <- list(
  blues = c("#003A76", "#0083CB", "#00A6E2", "#5BC5F2", "#99D7F7"),
  greens = c("#0E823A", "#6AB96F", "#9FCA7E", "#C4DB9B"), # "#A4A64B"
  browns = c("#564949", "#9A7B67", "#CC9F72", "#EAC198"),
  red2yellow = c("#C2133E", "#ED6A53", "#F39655", "#FFD744"),
  qual = c("#003A76", "#0E823A", "#564949", "#C2133E", "#FFD744")
)

#' Générateur de palette de couleurs OFB
#'
#' @param palette Nom de la palette à utiliser parmi "red2yellow", "blues",
#'   "browns" ou "qual".
#' @param direction Direction de la palette. 1 pour l'ordre normal, -1 pour
#'   l'ordre inversé.
#' @param offset Nombre entier de positions pour décaler circulairement les
#'   couleurs de la palette.
#'
#' @return Une fonction qui prend un entier `n` et retourne les `n` premières
#'   couleurs de la palette.
#'
#' @concept colors
#' @export
#' @examples
#' my_palette <- pal_ofb("qual")
#' my_palette(n = 4)
pal_ofb <- function(
    palette = c("red2yellow", "blues", "browns", "qual"),
    direction = 1,
    offset  = 0L
) {
  palette <- match.arg(palette)

  if (!palette %in% names(.ofb_colors)) {
    stop("Unknown palette: ", palette, call. = FALSE)
  }
  pal <- .ofb_colors[[palette]]

  if (direction < 0) pal <- rev(pal)

  if (offset != 0L) {
    idx <- seq_len(offset)
    pal <- c(pal[-idx], pal[idx])
  }

  out <- function(n) {
    stopifnot(n <= length(pal))
    pal[seq(n)]
  }

  out
}

#' Échelles de couleurs OFB pour ggplot2
#'
#' @param name Titre de la légende (premier argument positionnel).
#' @param palette Nom de la palette à utiliser. Voir [pal_ofb()] pour les options possibles.
#' @param direction Direction de la palette. 1 pour l'ordre normal, -1 pour l'ordre inversé.
#' @param space Espace colorimétrique pour l'interpolation ("Lab", "rgb", etc.).
#' @param offset Nombre entier de positions pour décaler circulairement les couleurs de la palette.
#' @inheritParams ggplot2::continuous_scale
#' @param ... Arguments passés à [ggplot2::continuous_scale()] ou [ggplot2::discrete_scale()].
#'
#' @return Un objet échelle ggplot2.
#'
#' @name ofb-scales
#' @concept colors
#' @export
scale_colour_ofb_c <- function(
    name = ggplot2::waiver(),
    ...,
    direction = 1,
    palette = c("red2yellow", "blues", "greens", "browns"),
    space = "Lab",
    na.value = "grey50",
    guide = "colourbar",
    aesthetics = "colour"
) {
  palette <- match.arg(palette)
  pal <- .ofb_colors[[palette]]

  if (direction < 0) pal <- rev(pal)

  .scale <- scales::gradient_n_pal(pal, values = NULL, space = space)

  ggplot2::continuous_scale(
    aesthetics,
    palette = .scale,
    name = name,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname ofb-scales
#' @export
scale_fill_ofb_c <- function(
    name = ggplot2::waiver(),
    ...,
    direction = 1,
    palette = c("red2yellow", "blues", "greens", "browns"),
    space = "Lab",
    na.value = "grey50",
    guide = "colourbar",
    aesthetics = "fill"
) {
  palette <- match.arg(palette)
  pal <- .ofb_colors[[palette]]

  if (direction < 0) pal <- rev(pal)

  .scale <- scales::gradient_n_pal(pal, values = NULL, space = space)

  ggplot2::continuous_scale(
    aesthetics,
    palette = .scale,
    name = name,
    na.value = na.value,
    guide = guide,
    ...
  )
}

#' @rdname ofb-scales
#' @export
scale_colour_ofb_d <- function(
    name = ggplot2::waiver(),
    ...,
    palette = c("qual", "red2yellow", "blues", "greens", "browns"),
    direction = 1,
    offset = 0L,
    na.value = "grey50",
    aesthetics = "colour"
)  {
  palette <- match.arg(palette)

  ggplot2::discrete_scale(
    aesthetics,
    palette = pal_ofb(palette, direction, offset),
    name = name,
    na.value = na.value,
    ...
  )
}

#' @rdname ofb-scales
#' @export
scale_fill_ofb_d <- function(
    name = ggplot2::waiver(),
    ...,
    palette = c("qual", "red2yellow", "blues", "greens", "browns"),
    direction = 1,
    offset = 0L,
    na.value = "grey50",
    aesthetics = "fill"
)  {
  palette <- match.arg(palette)

  ggplot2::discrete_scale(
    aesthetics,
    palette = pal_ofb(palette, direction, offset),
    name = name,
    na.value = na.value,
    ...
  )
}
