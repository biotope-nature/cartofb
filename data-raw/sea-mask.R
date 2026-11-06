# Génère le masque "terres émergées" utilisé par `bbox_has_sea()` pour
# détecter la présence de mer/océan dans l'emprise de la carte principale.
# La mer est déduite comme son complément (tout ce qui n'est pas terre).
#
# Source : rnaturalearthdata::countries50 résolution 1:50m (version 1.0.0).
# Le 1:110m ne contient pas les petites îles (DROM-COM : Réunion, Mayotte,
# Antilles, Polynésie...), qui seraient alors considérées comme de la mer.

library(sf)

land <- sf::st_as_sf(rnaturalearthdata::countries50)

# `st_union`/`st_make_valid` sur des coordonnées géographiques "world-spanning"
# posent souvent des problèmes de validité avec le moteur s2 ; on bascule
# temporairement en géométrie planaire comme ailleurs dans le package
# (voir `bbox_locator_map()`).
.old_s2 <- sf::sf_use_s2()
sf::sf_use_s2(FALSE)
land_mask <- tryCatch(
  {
    m <- sf::st_make_valid(land) |>
      sf::st_union() |>
      sf::st_make_valid()
    stopifnot(all(sf::st_is_valid(m)))
    m
  },
  finally = sf::sf_use_s2(.old_s2)
)

.ofb_land_mask <- land_mask

# Attention : `use_data(internal = TRUE)` écrase tout `R/sysdata.rda`.
# Tout futur objet interne doit être ajouté à ce même appel (ou régénéré
# ici), sous peine d'être perdu.
usethis::use_data(.ofb_land_mask, internal = TRUE, overwrite = TRUE, compress = "xz")
