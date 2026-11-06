library(magick)

# 1. Charger le logo d'origine
logo <- image_read("inst/logos/ofb-round.png")
info <- image_info(logo)
w <- info$width
h <- info$height

# 2. Créer le masque SVG hexagonal (Fond noir = transparent, Forme blanche = conservé)
x_mid <- w / 2
y_mid <- h / 2
dx <- w * 0.42
dy <- h * 0.42

points_svg <- sprintf(
  "%.1f,%.1f %.1f,%.1f %.1f,%.1f %.1f,%.1f %.1f,%.1f %.1f,%.1f",
  x_mid, y_mid - dy,              # Sommet haut
  x_mid + dx, y_mid - (dy / 2),   # Haut droite
  x_mid + dx, y_mid + (dy / 2),   # Bas droite
  x_mid, y_mid + dy,              # Sommet bas
  x_mid - dx, y_mid + (dy / 2),   # Bas gauche
  x_mid - dx, y_mid - (dy / 2)    # Haut gauche
)

svg_mask <- sprintf(
  '<svg width="%d" height="%d">
     <rect width="100%%" height="100%%" fill="black"/>
     <polygon points="%s" fill="white"/>
   </svg>',
  w, h, points_svg
)

mask <- image_read(charToRaw(svg_mask)) |>
  image_flatten()

# 3. Appliquer le masque proprement en combinant l'image et le masque SVG
logo <- logo |> image_convert(matte = TRUE)

mask <- mask |> image_convert(matte = TRUE)
mask_alpha <- mask |> image_channel("Gray")
logo_hex <- logo |>
  image_composite(mask_alpha, operator = "CopyOpacity") |>
  image_transparent("gray", fuzz = 10)

# 4. Générer le sticker final
info <- image_info(logo_hex)
w <- info$width

# 3. Ajouter le texte "cartofb" proprement
img_with_text <- logo_hex %>%
  image_annotate(
    "cartofb",
    font = "Marianne",
    size = w * 0.25,          # Taille proportionnelle à l'image
    gravity = "center",       # Centrage de base
    location = "+0-15",       # Décalage vertical (ajustez selon vos goûts)
    color = "#FFFFFF",        # Texte en blanc
    weight = 700              # Texte en gras
  )
img_with_text

image_write(img_with_text, path = "man/figures/logo.png")
