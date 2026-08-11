# ==============================================================================
# run_pipeline.R
# Orchestrateur du pipeline complet d'analyse.
#
# Chaque script R/0X_*.R expose une fonction reutilisable (import_raw_data(),
# clean_dataset(), transform_dataset(), run_business_analysis(),
# build_figures(), run_descriptive_stats()) et un bloc de diagnostic autonome
# qui ne s'execute que si le script est lance directement (Rscript R/0X_*.R).
# Ce script APPELLE ces fonctions et gere lui-meme toutes les sauvegardes :
# c'est le point d'entree unique et fiable pour regenerer tout le pipeline.
#
# Usage :
#   Rscript run_pipeline.R
# A lancer depuis la racine du projet (le dossier contenant ce fichier).
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
})

cat(strrep("=", 78), "\n")
cat("PIPELINE D'ANALYSE - Sante Cameroun\n")
cat(strrep("=", 78), "\n\n")
t0 <- proc.time()

source("R/00_theme.R")
source("R/01_import.R")
source("R/02_exploration.R")
source("R/03_cleaning.R")
source("R/04_transformation.R")
source("R/05_analyse_business.R")
source("R/06_visualisation.R")
source("R/07_stats_descriptives.R")

dir.create("data/interim", showWarnings = FALSE, recursive = TRUE)
dir.create("data/clean",   showWarnings = FALSE, recursive = TRUE)
dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)
dir.create("output/figures", showWarnings = FALSE, recursive = TRUE)

# --- 1) Import ---------------------------------------------------------------
cat(">>> 1. Import\n")
raw <- import_raw_data()
saveRDS(raw, "data/interim/consultations_raw.rds")
cat(sprintf("    %d lignes importees.\n", nrow(raw)))

# --- 2) Exploration ------------------------------------------------------------
cat(">>> 2. Exploration\n")
rapport <- explore_dataset(raw)
writeLines(rapport, "output/02_exploration_rapport.txt")
na_df <- tibble(
  colonne = names(raw),
  n_manquants = sapply(raw, function(x) sum(is.na(x) | (is.character(x) & trimws(x) == ""))),
  pct_manquants = round(100 * n_manquants / nrow(raw), 2)
)
write_csv(na_df, "output/02_valeurs_manquantes.csv")
cat("    Rapport d'exploration sauvegarde.\n")

# --- 3) Nettoyage --------------------------------------------------------------
cat(">>> 3. Nettoyage des donnees\n")
clean <- clean_dataset(raw)
write_csv(clean, "data/clean/consultations_clean.csv")
saveRDS(clean, "data/clean/consultations_clean.rds")
writeLines(attr(clean, "cleaning_log"), "output/03_journal_nettoyage.txt")
cat(sprintf("    %d lignes fiables (doublons + incoherences corriges).\n", nrow(clean)))

# --- 4) Transformation ----------------------------------------------------------
cat(">>> 4. Transformation\n")
final <- transform_dataset(clean)
write_csv(final, "data/clean/consultations_final.csv")
saveRDS(final, "data/clean/consultations_final.rds")
cat(sprintf("    %d variables au total (%d nouvelles).\n", ncol(final), ncol(final) - ncol(clean)))

# --- 5) Analyse business -------------------------------------------------------
cat(">>> 5. Analyse business (10 questions metier)\n")
kpis <- run_business_analysis(final)
for (nom in names(kpis)) write_csv(kpis[[nom]], file.path("output/tables", paste0(nom, ".csv")))
saveRDS(kpis, "output/tables/business_kpis.rds")
cat(sprintf("    %d tableaux produits.\n", length(kpis)))

# --- 6) Visualisation -----------------------------------------------------------
cat(">>> 6. Visualisation\n")
figures <- build_figures(final, kpis)
for (nom in names(figures)) {
  ggsave(file.path("output/figures", paste0(nom, ".png")), figures[[nom]],
         width = 8, height = 5, dpi = 150, bg = "white")
}
cat(sprintf("    %d graphiques sauvegardes.\n", length(figures)))

# --- 7) Statistiques descriptives ------------------------------------------------
cat(">>> 7. Statistiques descriptives\n")
stats <- run_descriptive_stats(final)
write_csv(stats$stats_numeriques, "output/tables/07_stats_numeriques.csv")
write_csv(stats$stats_age_par_diagnostic, "output/tables/07_stats_age_par_diagnostic.csv")
write_csv(stats$crosstab_region_genre, "output/tables/07_crosstab_region_genre.csv")
for (nom in names(stats$distributions)) {
  write_csv(stats$distributions[[nom]], file.path("output/tables", paste0("07_distribution_", nom, ".csv")))
}
saveRDS(stats, "output/tables/descriptive_stats.rds")
cat("    Statistiques descriptives sauvegardees.\n")

cat("\n", strrep("=", 78), "\n", sep = "")
cat(sprintf("Pipeline termine en %.1f secondes. Lignes finales : %d\n",
            (proc.time() - t0)["elapsed"], nrow(final)))
cat("Prochaines etapes :\n")
cat("  - Dashboard  : shiny::runApp('shiny_app')\n")
cat("  - Rapport    : rmarkdown::render('report/rapport_final.Rmd')\n")
cat(strrep("=", 78), "\n")
