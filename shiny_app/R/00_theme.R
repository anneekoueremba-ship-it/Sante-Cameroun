# ==============================================================================
# 00_theme.R
# Charte graphique commune (palette + thème ggplot2) utilisee dans les scripts
# d'analyse ET dans le dashboard Shiny, pour une identite visuelle coherente.
# Domaine : sante publique -> tons bleu/teal medical, vert clinique, alertes
# ambre/corail. Sobre, professionnel, moderne.
# ==============================================================================

sante_palette <- list(
  primary      = "#0E7C86",  # bleu-teal medical (confiance, calme)
  primary_dark = "#0A5C64",
  primary_light= "#E4F3F3",
  secondary    = "#2CA58D",  # vert clinique (positif, sante)
  accent       = "#F2A541",  # ambre (alerte moderee)
  danger       = "#D64550",  # corail/rouge (alerte critique, rupture)
  info         = "#4C93B0",  # bleu clair
  purple       = "#6C5B7B",
  dark         = "#1F2A37",  # texte principal
  gray         = "#6B7A85",  # texte secondaire
  gray_light   = "#E7ECEE",  # bordures / fonds
  bg           = "#F5F8F9",  # fond de page
  white        = "#FFFFFF"
)

# Palette qualitative (categories : diagnostics, regions, types de consultation)
sante_qual_palette <- c(
  "#0E7C86", "#2CA58D", "#F2A541", "#D64550", "#6C5B7B",
  "#4C93B0", "#8FBF72", "#E07A5F", "#3D405B", "#9AA5B1"
)

# Palette sequentielle (intensite, ex: taux de rupture, densite)
sante_seq_palette <- c("#E4F3F3", "#BFE3E1", "#8FCBC8", "#4CA8A6", "#0E7C86", "#0A5C64")

# Palette diverente (ex: variation vs moyenne)
sante_div_palette <- c("#D64550", "#F2A541", "#F5F8F9", "#8FCBC8", "#0E7C86")

#' Theme ggplot2 "sante" : clean, moderne, professionnel
theme_sante <- function(base_size = 12, base_family = "sans") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.title           = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.25),
                                                     color = sante_palette$dark, margin = ggplot2::margin(b = 6)),
      plot.subtitle        = ggplot2::element_text(size = ggplot2::rel(0.95), color = sante_palette$gray,
                                                     margin = ggplot2::margin(b = 12)),
      plot.caption         = ggplot2::element_text(size = ggplot2::rel(0.75), color = sante_palette$gray, hjust = 0),
      axis.title           = ggplot2::element_text(color = sante_palette$gray, size = ggplot2::rel(0.9)),
      axis.text            = ggplot2::element_text(color = sante_palette$dark, size = ggplot2::rel(0.85)),
      panel.grid.minor     = ggplot2::element_blank(),
      panel.grid.major     = ggplot2::element_line(color = sante_palette$gray_light, linewidth = 0.4),
      legend.title         = ggplot2::element_text(face = "bold", size = ggplot2::rel(0.85), color = sante_palette$dark),
      legend.text          = ggplot2::element_text(size = ggplot2::rel(0.8), color = sante_palette$dark),
      legend.position      = "bottom",
      strip.text           = ggplot2::element_text(face = "bold", color = sante_palette$dark, size = ggplot2::rel(0.9)),
      strip.background     = ggplot2::element_rect(fill = sante_palette$primary_light, color = NA),
      plot.background       = ggplot2::element_rect(fill = "white", color = NA),
      panel.background      = ggplot2::element_rect(fill = "white", color = NA),
      plot.margin          = ggplot2::margin(12, 16, 12, 12)
    )
}

scale_fill_sante_qual  <- function(...) ggplot2::scale_fill_manual(values = sante_qual_palette, ...)
scale_color_sante_qual <- function(...) ggplot2::scale_color_manual(values = sante_qual_palette, ...)
scale_fill_sante_seq   <- function(...) ggplot2::scale_fill_gradientn(colors = sante_seq_palette, ...)
