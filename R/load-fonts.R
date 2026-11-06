#' Chargement de la police de caractères officielle Marianne
#'
#' "La police Marianne est la police de caractères réservée pour l'État."
#' **Pour un prestataire, l'usage de cette police doit donc se limiter
#' aux missions effectuées pour le compte de l'OFB ou d'autre services
#' de l'état.**
#'
#' @param default Faut-il faire de la police chargée la police par défaut sur les graphiques ?
#' @param path Chemin vers les fichiers `.otf` de la police à charger.
#'   La valeur `NULL` (défaut) conduit à utiliser la police Marianne
#'   livrée avec le package (v1.007).
#' @param dpi Résolution utilisée par `{showtext}` quand `default = TRUE`.
#'   Elle doit correspondre à celle de l'export (par exemple l'argument `dpi`
#'   de [ggplot2::ggsave()]), sinon la taille du texte est faussée.
#'   La valeur par défaut 300 est  la même que celle utilisée de [ggplot2::ggsave()]).
#' @inheritParams common_params
#'
#' @references
#' <https://www.info.gouv.fr/marque-de-letat/la-typographie>
#'
#' @concept theme
#' @export
load_Marianne_font <- function(
    default = TRUE,
    path = NULL,
    dpi = 300,
    verbose = getOption("cartofb.verbosity", default = 1)
) {

  if (is.null(path)) {
    pkg_nm <- utils::packageName(environment())
    path <- system.file("fonts/Marianne", package = pkg_nm)
  }

  if (verbose >= 2) {
    cli::cli_alert_info("Chargement de la police Marianne depuis {.file {path}}")
  }

  sysfonts::font_add(
    "Marianne",
    regular    = file.path(path, "Marianne-Regular.otf"),
    bold       = file.path(path, "Marianne-Bold.otf"),
    italic     = file.path(path, "Marianne-RegularItalic.otf"),
    bolditalic = file.path(path, "Marianne-BoldItalic.otf")
  )

  is_loaded_correctly <- "Marianne" %in% sysfonts::font_families()
  if (!is_loaded_correctly && verbose >= 1) {
    cli::cli_alert_danger("La police 'Marianne' n'est pas charg\u00e9e correctement")
  }

  if (is_loaded_correctly && default) {
    if (verbose >= 1) {
      cli::cli_alert_info("D\u00e9finition Marianne comme police par d\u00e9faut")
    }
    showtext::showtext_opts(dpi = dpi)
    showtext::showtext_auto()
  }

  invisible(NULL)
}

# La police Marianne est-elle enregistrée (voir `load_Marianne_font()`) ?
marianne_is_registered <- function() {
  "Marianne" %in% sysfonts::font_families()
}

# Famille de police à appliquer à un graphique utilisé seul (`theme_ofb()`) :
# Marianne si elle est chargée et que showtext est actif, sinon "" (police par
# défaut du périphérique).
# Sans showtext, un périphérique ne connaît pas la famille : `png()` retombe
# silencieusement sur la police par défaut, mais `pdf()` échoue avec
# "invalid font type".
# `ofb_map()` n'est pas concerné : showtext est activé à l'export, par
# `save_ofb_map()`.
ofb_font_family <- function() {
  if (marianne_is_registered() && showtext_is_auto()) "Marianne" else ""
}

# Périphérique nul (aucun fichier) sur lequel showtext est actif.
# `{cowplot}` convertit les ggplot en grobs (`get_legend()`, `draw_plot()`...)
# sur son propre périphérique nul, où le texte est mesuré. Par défaut, c'est un
# `pdf(NULL)` sans showtext : la famille "Marianne" y est inconnue
# (avertissement "not found in PostScript font database") et les dimensions
# mesurées sont celles d'une police de repli.
# Utilisé avec `cowplot::set_null_device()` le temps de la construction d'une
# carte.
showtext_null_device <- function(width, height) {
  grDevices::pdf(NULL, width = width, height = height)
  grDevices::dev.control("enable")
  showtext::showtext_begin()
}

# `showtext::showtext_auto()` n'expose pas son état : on cherche son hook.
showtext_is_auto <- function() {
  any(vapply(getHook("grid.newpage"), inherits, logical(1), "showtext_hook"))
}
