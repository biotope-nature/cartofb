#' Items des checklists de validation OFB
#'
#' @details
#' Chaque item est caractérisé par :
#' - `label` : description de l'élément (voir `vignette("a01_guidelines")`),
#' - `get` : fonction extrayant l'élément depuis la liste d'arguments,
#' - `fallback` : message décrivant la valeur par défaut utilisée si absent
#' (`NA` si l'élément n'est pas imputable, auquel cas il est bloquant),
#' - `imputed` : `TRUE` si, en l'absence de l'élément, `fallback` fournit un
#' remplacement fonctionnellement équivalent ; `FALSE` si l'élément est
#' simplement omis (éléments facultatifs, et police Marianne qui est
#' obligatoire mais non bloquante ; `NA` pour les éléments bloquants),
#' - `checklist` : `"mandatory"` ou `"optional"`, cf. le cahier des charges.
#'
#' @keywords internal
.ofb_guideline_items <- list(
  list(
    name = "main_map",
    label = "Carte principale",
    get = function(a) a$main_map,
    fallback = NA_character_,
    imputed = NA,
    checklist = "mandatory"
  ),
  list(
    name = "title",
    label = "Titre th\u00e9matique",
    get = function(a) a$title,
    fallback = NA_character_,
    imputed = NA,
    checklist = "mandatory"
  ),
  list(
    name = "sources",
    label = "Sources des donn\u00e9es",
    get = function(a) a$sources,
    fallback = NA_character_,
    imputed = NA,
    checklist = "mandatory"
  ),
  list(
    name = "metadata$date",
    label = "Date de la carte (mois/ann\u00e9e)",
    get = function(a) a$metadata$date,
    fallback = "la date de ce jour sera utilis\u00e9e",
    imputed = TRUE,
    checklist = "mandatory"
  ),
  list(
    name = "branding$main",
    label = "Logo de l'OFB",
    get = function(a) a$branding$main,
    fallback = "le logo de l'OFB sera utilis\u00e9",
    imputed = TRUE,
    checklist = "mandatory"
  ),
  list(
    name = "metadata$crs",
    label = "R\u00e9f\u00e9rentiel (CRS) de la carte",
    get = function(a) a$metadata$crs,
    fallback = "EPSG:2154 sera utilis\u00e9",
    imputed = TRUE,
    checklist = "mandatory"
  ),
  list(
    name = "font",
    label = "Police Marianne",
    # Pas un argument : dépend de l'état de la session (police chargée),
    # cf. `load_Marianne_font()`. showtext est activé à l'export (`save_ofb_map()`)
    get = function(a) if (marianne_is_registered()) TRUE else NULL,
    fallback = "la police par d\u00e9faut sera utilis\u00e9e (appeler `load_Marianne_font()`)",
    imputed = FALSE,
    checklist = "mandatory"
  ),
  list(
    name = "title_geo",
    label = "Titre g\u00e9ographique",
    get = function(a) a$title_geo,
    fallback = "aucun titre g\u00e9ographique ne sera affich\u00e9",
    imputed = FALSE,
    checklist = "optional"
  ),
  list(
    name = "locator_map",
    label = "Carte de situation",
    get = function(a) a$locator_map,
    fallback = "une carte de situation sera g\u00e9n\u00e9r\u00e9e automatiquement",
    imputed = TRUE,
    checklist = "optional"
  ),
  list(
    name = "metadata$project",
    label = "Nom du projet R",
    get = function(a) a$metadata$project,
    fallback = "le nom sera d\u00e9duit du dossier de travail actuel",
    imputed = TRUE,
    checklist = "optional"
  )
)

#' Valide les arguments requis selon les directives OFB
#'
#' @param arg_list Liste des arguments à valider
#' @inheritParams common_params
#'
#' @details
#' La fonction est "tolérante", elle donnera un avis favorable même si un
#' élément est manquant, du moment que cet élément est facultatif ou que
#' des ressources existent pour imputer l'élément. Les éléments obligatoires
#' sans valeur de repli (`main_map`, `title`, `sources`) provoquent un arrêt
#' immédiat (`cli::cli_abort()`). La police Marianne, obligatoire, n'est pas
#' bloquante : si elle n'est pas chargée
#' (voir [load_Marianne_font()]), la carte est produite avec la police par
#' défaut et un avertissement est émis. `{showtext}`, nécessaire à son rendu, est
#' activé à l'export par [save_ofb_map()].
#'
#' @return
#' Une liste invisible à deux éléments, `mandatory` et `optional`, chacun un
#' `data.frame` ("checklist") avec les colonnes `name`, `label`, `provided`,
#' `status` (`"explicit"`, `"implicit"` ou `"warning"`) et `message`.
#' @keywords internal
#' @examples
#' \dontrun{
#' validate_ofb_guidelines(
#'   list(main_map = 1, title = "t", sources = c(a = "b")),
#'   verbose = 1
#' )
#' }
validate_ofb_guidelines <- function(
    arg_list,
    verbose = getOption("cartofb.verbosity", default = 1)
) {
  if (verbose >= 1) cli::cli_h3("Validation de la conformit\u00e9 au cahier des charges")

  check_item <- function(item) {
    provided <- !is.null(item$get(arg_list))
    blocking <- !provided && is.na(item$fallback)

    if (blocking) {
      cli::cli_alert_danger("{.code {item$name}} est manquant")
      cli::cli_abort("L'argument {.code {item$name}} est obligatoire.")
    }

    # "explicit"  : fourni par l'utilisateur -> coche verte
    # "implicit"  : manquant mais imputé automatiquement -> coche orange
    # "warning"   : manquant, facultatif, non imputé -> "!" orange
    status <- if (provided) {
      "explicit"
    } else if (isTRUE(item$imputed)) {
      "implicit"
    } else {
      "warning"
    }

    message <- if (provided) {
      sprintf("%s : fourni.", item$label)
    } else {
      sprintf("%s : manquant, %s.", item$label, item$fallback)
    }

    if (verbose >= 1) {
      switch(
        status,
        explicit = cli::cli_alert_success(message),
        # Coche verte réutilisée, mais stylée en orange pour signaler
        # une valeur imputée plutôt que fournie explicitement.
        implicit = cli::cli_text(
          paste(cli::col_yellow(cli::symbol$tick), message)
        ),
        warning  = cli::cli_alert_warning(message)
      )
    }

    data.frame(
      name = item$name,
      label = item$label,
      provided = provided,
      status = status,
      message = message,
      stringsAsFactors = FALSE
    )
  }

  rows <- lapply(.ofb_guideline_items, check_item)
  is_mandatory <- vapply(
    .ofb_guideline_items,
    function(x) x$checklist == "mandatory",
    FUN.VALUE = logical(1)
  )

  invisible(list(
    mandatory = do.call(rbind, rows[is_mandatory]),
    optional  = do.call(rbind, rows[!is_mandatory])
  ))
}
