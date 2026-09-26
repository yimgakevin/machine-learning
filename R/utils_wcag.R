# Utilitaires Accessibilité (WCAG 2.1)
# Malaria AI Decision System — DSAMID Data Science & Analysis
# =============================================================================

#' Vérifie le contraste WCAG entre deux couleurs hexadécimales
#' @param foreground Couleur de texte (#RRGGBB)
#' @param background Couleur de fond (#RRGGBB)
#' @return Ratio de contraste (numérique)
#' @export
check_wcag_contrast <- function(foreground, background) {
  # Calcul du ratio de contraste (formule standard WCAG)
  lum_1 <- get_relative_luminance(foreground)
  lum_2 <- get_relative_luminance(background)

  if (lum_1 > lum_2) {
    (lum_1 + 0.05) / (lum_2 + 0.05)
  } else {
    (lum_2 + 0.05) / (lum_1 + 0.05)
  }
}

#' Calcule la luminance relative d'une couleur
#' @param hex Couleur hexadécimale
#' @return Luminance (0-1)
#' @keywords internal
get_relative_luminance <- function(hex) {
  rgb_vals <- grDevices::col2rgb(hex) / 255
  rs_vals <- sapply(rgb_vals, function(c) {
    if (c <= 0.03928) c / 12.92 else ((c + 0.055) / 1.055)^2.4
  })
  0.2126 * rs_vals[1] + 0.7152 * rs_vals[2] + 0.0722 * rs_vals[3]
}

#' Palettes de couleurs optimisées (WCAG AA/AAA)
#' @export
wcag_palettes <- list(
  danger  = c("#c0392b", "#e74c3c"),
  warning = c("#d35400", "#e67e22"),
  success = c("#27ae60", "#2ecc71"),
  info    = c("#2980b9", "#3498db"),
  primary = c("#2c3e50", "#34495e")
)
