# ==============================================================================
# 06_visualisation.R
# ETAPE 6 : VISUALISATION
# Objectif : rendre les resultats comprehensibles visuellement (les humains
# comprennent mieux les graphiques que des tableaux de chiffres).
# Sortie : PNG dans output/figures/, avec la charte graphique "sante".
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(ggplot2)
  library(scales)
})

source("R/00_theme.R")
source("R/01_import.R")
source("R/03_cleaning.R")
source("R/04_transformation.R")
source("R/05_analyse_business.R")

dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)

save_fig <- function(plot, name, width = 8, height = 5) {
  ggsave(file.path("output/figures", paste0(name, ".png")), plot,
         width = width, height = height, dpi = 150, bg = "white")
}

build_figures <- function(df, k) {

  figs <- list()

  # 1) Top diagnostics --------------------------------------------------
  figs$top_diagnostics <- ggplot(k$q1_top_diagnostic_national,
                                  aes(x = reorder(diagnosis, nb_consultations), y = nb_consultations)) +
    geom_col(fill = sante_palette$primary, width = 0.7) +
    geom_text(aes(label = comma(nb_consultations)), hjust = -0.15, size = 3.3, color = sante_palette$dark) +
    coord_flip(clip = "off") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18)), labels = comma) +
    labs(title = "Pathologies les plus frequentes",
         subtitle = "Nombre de consultations par diagnostic (national)",
         x = NULL, y = "Nombre de consultations") +
    theme_sante()

  # 2) Evolution mensuelle des consultations -----------------------------
  figs$evolution_mensuelle <- ggplot(k$q2_evolution_mensuelle,
                                      aes(x = month_label, y = nb_consultations, group = 1)) +
    geom_line(color = sante_palette$primary, linewidth = 1.1) +
    geom_point(color = sante_palette$primary_dark, size = 2.2) +
    scale_y_continuous(labels = comma) +
    labs(title = "Evolution mensuelle des consultations",
         subtitle = "Nombre total de consultations par mois (annee 2025)",
         x = NULL, y = "Nombre de consultations") +
    theme_sante() +
    theme(axis.text.x = element_text(angle = 40, hjust = 1))

  # 3) Saisonnalite du paludisme -------------------------------------------
  figs$saisonnalite_palu <- ggplot(k$q2_evolution_paludisme,
                                    aes(x = month_label, y = nb_consultations, fill = saison)) +
    geom_col(width = 0.7) +
    scale_fill_manual(values = c("Saison seche" = sante_palette$accent,
                                  "Saison des pluies" = sante_palette$primary),
                       name = NULL) +
    labs(title = "Saisonnalite du paludisme",
         subtitle = "Consultations pour paludisme par mois, selon la saison",
         x = NULL, y = "Nombre de consultations") +
    theme_sante() +
    theme(axis.text.x = element_text(angle = 40, hjust = 1))

  # 4) Taux de rupture de stock par region --------------------------------
  figs$stockout_region <- ggplot(k$q3_stockout_region,
                                  aes(x = reorder(region, taux_stockout_pct), y = taux_stockout_pct)) +
    geom_col(aes(fill = taux_stockout_pct > mean(taux_stockout_pct)), width = 0.7, show.legend = FALSE) +
    geom_text(aes(label = paste0(taux_stockout_pct, "%")), hjust = -0.15, size = 3.3, color = sante_palette$dark) +
    scale_fill_manual(values = c(`TRUE` = sante_palette$danger, `FALSE` = sante_palette$secondary)) +
    coord_flip(clip = "off") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18)), labels = function(x) paste0(x, "%")) +
    labs(title = "Taux de rupture de medicaments par region",
         subtitle = "Part des consultations avec medicament indisponible (rouge = au-dessus de la moyenne)",
         x = NULL, y = "Taux de rupture (%)") +
    theme_sante()

  # 5) Cout moyen par diagnostic --------------------------------------------
  figs$cout_diagnostic <- ggplot(k$q4_cout_par_diagnostic,
                                  aes(x = reorder(diagnosis, cout_moyen), y = cout_moyen)) +
    geom_col(fill = sante_palette$secondary, width = 0.7) +
    geom_text(aes(label = paste0(cout_moyen, " $")), hjust = -0.15, size = 3.3, color = sante_palette$dark) +
    coord_flip(clip = "off") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
    labs(title = "Cout moyen du traitement par pathologie",
         subtitle = "Cout moyen (unite monetaire du dataset) par diagnostic",
         x = NULL, y = "Cout moyen") +
    theme_sante()

  # 6) Couverture d'assurance par region -------------------------------------
  figs$assurance_region <- ggplot(k$q5_assurance_region,
                                   aes(x = reorder(region, taux_couverture_pct), y = taux_couverture_pct)) +
    geom_col(fill = sante_palette$info, width = 0.7) +
    geom_text(aes(label = paste0(taux_couverture_pct, "%")), hjust = -0.15, size = 3.3, color = sante_palette$dark) +
    coord_flip(clip = "off") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18)), labels = function(x) paste0(x, "%")) +
    labs(title = "Couverture d'assurance sante par region",
         subtitle = "Part des consultations couvertes par une assurance",
         x = NULL, y = "Taux de couverture (%)") +
    theme_sante()

  # 7) Distribution des ages par genre (pyramide simplifiee) ----------------
  age_genre <- df %>%
    filter(gender != "Non renseigne") %>%
    count(age_group, gender)
  figs$pyramide_age <- ggplot(age_genre, aes(x = age_group, y = ifelse(gender == "Homme", -n, n), fill = gender)) +
    geom_col(width = 0.7) +
    coord_flip() +
    scale_y_continuous(labels = function(x) comma(abs(x))) +
    scale_fill_manual(values = c("Homme" = sante_palette$info, "Femme" = sante_palette$purple), name = NULL) +
    labs(title = "Repartition des patients par age et par genre",
         subtitle = "Nombre de consultations (hommes a gauche, femmes a droite)",
         x = NULL, y = "Nombre de consultations") +
    theme_sante()

  # 8) Heatmap region x diagnostic ------------------------------------------
  figs$heatmap_region_diag <- ggplot(k$q1_morbidite_region_diag,
                                      aes(x = diagnosis, y = region, fill = nb_consultations)) +
    geom_tile(color = "white", linewidth = 0.6) +
    scale_fill_sante_seq(name = "Consultations") +
    labs(title = "Charge de morbidite par region et pathologie",
         subtitle = "Nombre de consultations (plus fonce = plus eleve)",
         x = NULL, y = NULL) +
    theme_sante() +
    theme(axis.text.x = element_text(angle = 40, hjust = 1), panel.grid = element_blank())

  # 9) Repartition par type de consultation ---------------------------------
  figs$type_consultation <- ggplot(k$q7_type_consultation,
                                    aes(x = "", y = nb_consultations, fill = consultation_type_fr)) +
    geom_col(width = 1, color = "white") +
    coord_polar(theta = "y") +
    scale_fill_sante_qual(name = "Type de consultation") +
    labs(title = "Repartition des consultations par type",
         subtitle = "Urgence, suivi, consultation externe, prenatal, vaccination") +
    theme_sante() +
    theme(axis.text = element_blank(), axis.title = element_blank(),
          panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
          panel.border = element_blank(), axis.ticks = element_blank())

  # 10) Rupture de stock vs cout moyen --------------------------------------
  figs$stockout_vs_cout <- ggplot(k$q9_stockout_vs_cout, aes(x = statut, y = cout_moyen, fill = statut)) +
    geom_col(width = 0.55, show.legend = FALSE) +
    geom_text(aes(label = paste0(cout_moyen, " $")), vjust = -0.5, size = 4, color = sante_palette$dark) +
    scale_fill_manual(values = c("Rupture de stock" = sante_palette$danger, "Medicament disponible" = sante_palette$secondary)) +
    labs(title = "Impact de la rupture de stock sur le cout du traitement",
         subtitle = "Cout moyen selon la disponibilite du medicament",
         x = NULL, y = "Cout moyen") +
    theme_sante()

  figs
}

if (sys.nframe() == 0) {
  raw   <- import_raw_data()
  clean <- clean_dataset(raw)
  final <- transform_dataset(clean)
  kpis  <- run_business_analysis(final)

  figures <- build_figures(final, kpis)

  cat("=== VISUALISATION ===\n")
  for (nom in names(figures)) {
    save_fig(figures[[nom]], nom)
    cat("  ->", nom, ".png\n")
  }
  cat("\nTotal :", length(figures), "graphiques sauvegardes dans output/figures/\n")
}
