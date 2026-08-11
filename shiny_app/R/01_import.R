# ==============================================================================
# 01_import.R
# ETAPE 1 : IMPORT
# Objectif : charger les donnees brutes de consultations dans plusieurs
# centres de sante du Cameroun, et verifier que l'import est conforme
# (dimensions, types de colonnes attendus).
# ==============================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
})

RAW_PATH <- "data/sante_cameroun_raw.csv"

import_raw_data <- function(path = RAW_PATH) {
  if (!file.exists(path)) {
    stop("Fichier introuvable : ", path,
         "\nTelechargez le dataset source et placez-le dans data/sante_cameroun_raw.csv")
  }

  df <- read_csv(
    path,
    col_types = cols(
      patient_id            = col_character(),
      consultation_date     = col_character(),  # formats mixtes -> parses en 03_cleaning.R
      region                = col_character(),
      district              = col_character(),
      facility_name         = col_character(),
      patient_age           = col_double(),
      gender                = col_character(),
      diagnosis             = col_character(),
      treatment_cost        = col_double(),
      medication_available  = col_character(),
      consultation_type     = col_character(),
      insurance_status      = col_character()
    ),
    na = c("", "NA", "N/A", "na")
  )

  df
}

if (sys.nframe() == 0) {
  raw <- import_raw_data()
  cat("=== IMPORT ===\n")
  cat("Lignes  :", nrow(raw), "\n")
  cat("Colonnes:", ncol(raw), "\n")
  cat("Noms des colonnes :\n")
  print(names(raw))

  dir.create("data/interim", showWarnings = FALSE, recursive = TRUE)
  saveRDS(raw, "data/interim/consultations_raw.rds")
  cat("\n-> Sauvegarde : data/interim/consultations_raw.rds\n")
}
