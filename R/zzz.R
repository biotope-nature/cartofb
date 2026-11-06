#' Documentation des paramètres partagés
#'
#' @param verbose Niveau de verbosité (0 = silencieux, 1 = messages de base, 2+ = messages détaillés).
#'   Par défaut, utilise l'option `cartofb.verbosity`.
#' @param crs Code EPSG du système de référence de coordonnées de sortie.
#'
#' @name common_params
#' @keywords internal
NULL

.onLoad <- function(libname, pkgname) {
  load_Marianne_font(default = FALSE)

  # Définition des options du package...
  # ... ne remplace que les options qui ne sont pas déjà configurées
  existing_opt <- options()
  pkg_opt <- list(
    cartofb.verbosity = 1,
    cartofb.maker_logo = NULL,
    cartofb.canvas_background = "white",
    cartofb.wrap_title = 160,
    cartofb.package_sign = "Carte r\u00e9alis\u00e9e avec R et le package cartofb."
  )
  pkg_opt_toset <- !(names(pkg_opt) %in% names(existing_opt))
  if (any(pkg_opt_toset)) {
    options(pkg_opt[pkg_opt_toset])
  }

  invisible(NULL)
}
