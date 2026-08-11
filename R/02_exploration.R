# ==============================================================================
# 02_exploration.R
# ETAPE 2 : EXPLORATION (EDA)
# Objectif : comprendre les donnees avant d'agir -> structure, valeurs
# manquantes, doublons, categories incoherentes, valeurs aberrantes.
# Sortie : output/02_exploration_rapport.txt + output/02_valeurs_manquantes.csv
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

source("R/01_import.R")
dir.create("output", showWarnings = FALSE, recursive = TRUE)

explore_dataset <- function(df) {
  lignes <- list()
  add <- function(...) lignes[[length(lignes) + 1]] <<- paste0(...)

  add(strrep("=", 78))
  add("RAPPORT D'EXPLORATION - Consultations sante publique (Cameroun)")
  add(strrep("=", 78))
  add("Dimensions : ", nrow(df), " lignes x ", ncol(df), " colonnes")
  add("")

  add("--- Valeurs manquantes / vides par colonne ---")
  na_tab <- sapply(df, function(x) sum(is.na(x) | (is.character(x) & trimws(x) == "")))
  na_pct <- round(100 * na_tab / nrow(df), 1)
  for (i in seq_along(na_tab)) {
    add(sprintf("  %-22s %6d manquants (%.1f%%)", names(na_tab)[i], na_tab[i], na_pct[i]))
  }
  add("")

  add("--- Doublons ---")
  add("  Lignes strictement dupliquees : ", sum(duplicated(df)))
  add("  patient_id + date dupliques   : ", sum(duplicated(paste(df$patient_id, df$consultation_date))))
  add("")

  add("--- Categories incoherentes (avant nettoyage) ---")
  for (col in c("region", "gender", "medication_available", "consultation_type", "insurance_status")) {
    vals <- sort(unique(df[[col]]))
    add(sprintf("  %s (%d valeurs) : %s", col, length(vals), paste(vals, collapse = " | ")))
  }
  add("")

  add("--- Valeurs numeriques suspectes ---")
  add(sprintf("  patient_age    : min=%s max=%s (<0: %d, >100: %d)",
              min(df$patient_age, na.rm=TRUE), max(df$patient_age, na.rm=TRUE),
              sum(df$patient_age < 0, na.rm=TRUE), sum(df$patient_age > 100, na.rm=TRUE)))
  add(sprintf("  treatment_cost : min=%s max=%s (<0: %d, NA: %d)",
              min(df$treatment_cost, na.rm=TRUE), max(df$treatment_cost, na.rm=TRUE),
              sum(df$treatment_cost < 0, na.rm=TRUE), sum(is.na(df$treatment_cost))))
  add("")

  add("--- Formats de date detectes ---")
  fmt_iso <- sum(grepl("^\\d{4}-\\d{2}-\\d{2}$", df$consultation_date))
  fmt_eu  <- sum(grepl("^\\d{2}/\\d{2}/\\d{4}$", df$consultation_date))
  add(sprintf("  AAAA-MM-JJ : %d lignes", fmt_iso))
  add(sprintf("  JJ/MM/AAAA : %d lignes", fmt_eu))
  add(sprintf("  Autre / non reconnu : %d lignes", nrow(df) - fmt_iso - fmt_eu))

  paste(unlist(lignes), collapse = "\n")
}

if (sys.nframe() == 0) {
  raw <- import_raw_data()
  rapport <- explore_dataset(raw)
  cat(rapport, "\n")
  writeLines(rapport, "output/02_exploration_rapport.txt")

  # Table des manquants exportable (pour le dashboard "Qualite des donnees")
  na_df <- tibble(
    colonne = names(raw),
    n_manquants = sapply(raw, function(x) sum(is.na(x) | (is.character(x) & trimws(x) == ""))),
    pct_manquants = round(100 * n_manquants / nrow(raw), 2)
  )
  write_csv(na_df, "output/02_valeurs_manquantes.csv")
  cat("\n-> Sauvegarde : output/02_exploration_rapport.txt, output/02_valeurs_manquantes.csv\n")
}
