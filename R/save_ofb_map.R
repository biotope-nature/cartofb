#' Exporter une carte OFB en PNG, PDF ou SVG
#'
#' Enregistre une carte produite par [ofb_map()]. Les dimensions de l'export
#' sont déduites de la mise en page (`layout`) et le format est déduit de
#' l'extension du fichier.
#'
#' Si la police Marianne est chargée, `{showtext}` est activé pour la durée de
#' l'export seulement, avec une résolution (`dpi`) identique à celle de
#' l'export : la police est ainsi effectivement rendue, avec une taille de texte
#' cohérente. L'état de `{showtext}` (activation et résolution) est restauré à
#' la fin de l'export, y compris en cas d'erreur.
#'
#' @param plot Carte produite par [ofb_map()].
#' @param filename Chemin du fichier à créer. Le format est déduit de
#'   l'extension : `.png`, `.pdf` ou `.svg`. L'export SVG nécessite la capacité
#'   `cairo` de R (voir `capabilities("cairo")`).
#' @param layout Nom de la mise en page utilisée pour créer la carte avec
#'   [ofb_map()]. Elle fixe les dimensions de l'export (voir [ofb_layouts]).
#' @param dpi Résolution (pixels par pouce) de l'export PNG. Sans effet pour
#'   les formats vectoriels (PDF et SVG).
#' @inheritParams common_params
#'
#' @return `filename`, de façon invisible.
#'
#' @seealso [ofb_map()], [load_Marianne_font()]
#' @concept maps
#' @export
#' @examples
#' \dontrun{
#' save_ofb_map(p_full, "carte.png", dpi = 150)
#' save_ofb_map(p_full, "carte.pdf")
#' }
save_ofb_map <- function(
    plot,
    filename,
    layout = "a3-landscape",
    dpi = 300,
    verbose = getOption("cartofb.verbosity", default = 1)
) {
  if (!inherits(plot, "ggplot")) {
    cli::cli_abort(
      "{.arg plot} doit \u00eatre un graphique {.pkg ggplot2}, par exemple le r\u00e9sultat de {.fn ofb_map}."
    )
  }

  l <- .ofb_layouts[[layout]]
  if (is.null(l)) {
    cli::cli_abort("La mise en page (layout) {.val {layout}} est inconnue.")
  }

  format <- if (grepl("\\.[^.]+$", filename)) {
    tolower(sub(".*\\.([^.]+)$", "\\1", filename))
  } else {
    ""
  }
  if (!format %in% c("png", "pdf", "svg")) {
    cli::cli_abort(c(
      "Format d'export non pris en charge : {.val {format}}.",
      "i" = "L'extension de {.arg filename} doit \u00eatre {.val png}, {.val pdf} ou {.val svg}."
    ))
  }
  if (format == "svg" && !isTRUE(capabilities("cairo"))) {
    cli::cli_abort("L'export SVG n\u00e9cessite la capacit\u00e9 {.val cairo} de R.")
  }
  # Le SVG par défaut de ggplot2 (`svglite`) conserve le texte sous forme de
  # texte, donc sans la police Marianne. Le SVG cairo convertit le texte en
  # tracés via showtext.
  device <- if (format == "svg") grDevices::svg else format

  if (marianne_is_registered()) {
    was_auto <- showtext_is_auto()
    old_opts <- showtext::showtext_opts(dpi = dpi)
    on.exit(
      {
        if (!was_auto) showtext::showtext_auto(FALSE)
        showtext::showtext_opts(old_opts)
      },
      add = TRUE
    )
    showtext::showtext_auto()
  } else if (verbose >= 1) {
    cli::cli_alert_warning(
      "La police Marianne n'est pas charg\u00e9e : export avec la police par d\u00e9faut."
    )
  }

  ggplot2::ggsave(
    filename = filename,
    plot = plot,
    device = device,
    width = l$page[["width"]],
    height = l$page[["height"]],
    units = "mm",
    dpi = dpi
  )

  if (verbose >= 1) {
    cli::cli_alert_success("Carte enregistr\u00e9e : {.file {filename}}")
  }

  invisible(filename)
}
