#' Thème OFB pour ggplot2
#'
#' Un thème minimal personnalisé pour les graphiques de l'Office Français de la Biodiversité (OFB).
#' Utilise la police Marianne et les couleurs officielles de l'OFB.
#'
#' @inheritParams common_params
#'
#' @return Un objet de classe `theme` à ajouter aux graphiques ggplot2.
#'
#' @concept theme
#' @export
#' @examples
#' ggplot2::theme_set(theme_ofb())
theme_ofb <- function(
    verbose = getOption("cartofb.verbosity", default = 1)
) {
  if (!"Marianne" %in% sysfonts::font_families() && verbose >= 1) {
    cli::cli_alert_danger("La police 'Marianne' n'est pas charg\u00e9e correctement")
  }

  ggplot2::theme_minimal() +
    ggplot2::theme(
      text = ggplot2::element_text(
        family = ofb_font_family(),
        colour = pal_ofb("blues")(1)
      ),
      plot.title = ggplot2::element_text(face = "bold", size = 14, hjust = 0),
      plot.subtitle = ggplot2::element_text(size = 10),
      legend.title = ggplot2::element_text(size = 10),
      legend.text = ggplot2::element_text(size = 8),
      plot.margin = ggplot2::margin(0, 0, 0, 0),  # No margin around the plot
      panel.spacing = ggplot2::unit(0, "lines"),  # No spacing between panels
      axis.title = ggplot2::element_blank(),      # Remove axis titles
      panel.grid = ggplot2::element_blank(),      # Remove grid lines
      panel.border = ggplot2::element_rect(color = .ofb_colors$blues[1], fill = NA),  # Add border for clarity
      panel.background = ggplot2::element_rect(fill = "white"),
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank()
    )
}
