# `{cartofb}` <img src="man/figures/logo.png" align="right" height="180" />

**Cartographie aux standards de l'OFB sous R**

Ce package a été développé au sein de [Biotope](https://www.biotope.fr/) afin de pouvoir produire des cartes de façon efficace, homogène, reproductible et conforme à la charte cartographique de l'Office français de la biodiversité (OFB), le tout sans quitter l'environnement R.

Documentation : <https://alliance4nature.github.io/cartofb/>

## Exemple

<details>
<summary>Code</summary>

```r
library(cartofb)
library(ggplot2)
library(sf)

# Define some logo to use as "maker" institution
options(
  cartofb.maker_logo = system.file("logos/biotope.png", package = "cartofb")
)

# Get some logo online to use as "partner" institution
download.file(
  "https://encrypted-tbn0.gstatic.com/images?q=tbn:ANd9GcQRY7kwo9IG1IOM9iaxkvcEh7J2gzx3zqZr3aIdsYXFMw&s=10",
  destfile = "pnm-partner.png"
)

# Load data
pred_tbl <- system.file("extdata/anatides-macreuse-noire.gpkg", package = "cartofb") |>
  read_sf(layer = "Fine scale density predictions") |>
  dplyr::filter(SURVEY_ID == "02")

# Make a map
p <- ggplot() +
  geom_sf(aes(fill = heatmap_density), data = pred_tbl, colour = NA) +
  cartofb::scale_fill_ofb_c("Densité relative\n(échelle log10)", transform = "log10")

# Make map "OFB compliant"
p_full <- cartofb::ofb_map(
  main_map = p,
  title = paste(
    "Densité relative des Macreuses noires.",
    "Estimations basées sur krigeage des observations aériennes digitales"
  ),
  title_geo = 'Parc Naturel Marin "Estuaire de la Gironde - Mer des Pertuis"',
  sources = c("Données naturalistes" = "Biotope"),
  branding = list(partner = "pnm-partner.png")
)

# Export to A3 (PNG, PDF or SVG, from the file extension), using Marianne font
cartofb::save_ofb_map(p_full, "a3-landscape-demo.png")
```

</details>

![Exemple de carte au format A3 réalisée avec `{cartofb}`.](man/figures/a3-landscape-demo.png)

## Installation

Installer la version de développement depuis [GitHub](https://github.com/alliance4nature/cartofb) :

```r
# install.packages("pak")
pak::pak("alliance4nature/cartofb")
```

ou avec `{remotes}` :

```r
# install.packages("remotes")
remotes::install_github("alliance4nature/cartofb")
```

## Citation

Merci de citer ce package. La citation peut être obtenue de l'une des façons suivantes :

- Dans R, exécuter `citation("cartofb")`. Cette commande renvoie la référence bibliographique recommandée (version installée).
- Utiliser le bouton "Citer" de GitHub pour copier la citation pour la dernière version (fichier [`CITATION.cff`](CITATION.cff)).
