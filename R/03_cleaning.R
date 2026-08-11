# ==============================================================================
# 03_cleaning.R
# ETAPE 3 : DATA CLEANING
# Objectif : passer d'un dataset "sale" a un dataset fiable, en documentant
# chaque correction (traçabilite = bonne pratique d'analyste).
#
# Problemes traites :
#   - valeurs manquantes (region, gender, diagnosis, treatment_cost, insurance)
#   - doublons (lignes strictement dupliquees)
#   - fautes de frappe / casse incoherente (region, gender)
#   - categories incoherentes (region standardisee via la table region<->district)
#   - dates dans deux formats (ISO et JJ/MM/AAAA)
#   - valeurs aberrantes (age negatif ou >100 ans, couts negatifs ou extremes)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(lubridate)
  library(readr)
  library(tidyr)
})

source("R/01_import.R")
dir.create("data/clean", showWarnings = FALSE, recursive = TRUE)
dir.create("output", showWarnings = FALSE, recursive = TRUE)

# ------------------------------------------------------------------------------
# Table de reference : district -> region officielle (10 regions du Cameroun)
# Le district est propre (pas de fautes de frappe) -> on s'en sert comme source
# de verite pour corriger/imputer la region, plutot que de deviner a partir
# d'un texte truffe de variantes ("CENTER", "Ctr", "sud ouest", "SW"...).
# ------------------------------------------------------------------------------
district_region_map <- tribble(
  ~district,      ~region,
  "Ngaoundéré",   "Adamaoua",
  "Meiganga",     "Adamaoua",
  "Tibati",       "Adamaoua",
  "Yaoundé I",    "Centre",
  "Yaoundé II",   "Centre",
  "Mbalmayo",     "Centre",
  "Bertoua",      "Est",
  "Batouri",      "Est",
  "Yokadouma",    "Est",
  "Maroua",       "Extrême-Nord",
  "Kousseri",     "Extrême-Nord",
  "Mokolo",       "Extrême-Nord",
  "Douala I",     "Littoral",
  "Douala II",    "Littoral",
  "Nkongsamba",   "Littoral",
  "Garoua",       "Nord",
  "Guider",       "Nord",
  "Pitoa",        "Nord",
  "Bamenda",      "Nord-Ouest",
  "Kumbo",        "Nord-Ouest",
  "Wum",          "Nord-Ouest",
  "Bafoussam",    "Ouest",
  "Dschang",      "Ouest",
  "Mbouda",       "Ouest",
  "Ebolowa",      "Sud",
  "Kribi",        "Sud",
  "Sangmélima",   "Sud",
  "Buea",         "Sud-Ouest",
  "Limbe",        "Sud-Ouest",
  "Kumba",        "Sud-Ouest"
)

# ------------------------------------------------------------------------------
# Fonctions de nettoyage unitaires
# ------------------------------------------------------------------------------

# Convertit "" / espaces / "NA" textuel en vrai NA sur toutes les colonnes texte
blank_to_na <- function(df) {
  df %>% mutate(across(where(is.character), ~ na_if(str_trim(.x), "")))
}

# genre standardise: Homme / Femme / NA
clean_gender <- function(x) {
  x <- str_to_lower(str_trim(x))
  case_when(
    x %in% c("m", "male", "masculin")   ~ "Homme",
    x %in% c("f", "female", "feminin")  ~ "Femme",
    TRUE ~ NA_character_
  )
}

# parse une date qui peut etre "AAAA-MM-JJ" ou "JJ/MM/AAAA"
parse_mixed_date <- function(x) {
  iso <- ymd(x, quiet = TRUE)
  eu  <- dmy(x, quiet = TRUE)
  coalesce(iso, eu)
}

# detecte les bornes d'outliers (Tukey, k=3 = outliers "extremes")
tukey_bounds <- function(x, k = 3) {
  q <- unname(quantile(x, probs = c(0.25, 0.75), na.rm = TRUE))
  iqr <- q[2] - q[1]
  c(low = q[1] - k * iqr, high = q[2] + k * iqr)
}

# ------------------------------------------------------------------------------
# Pipeline de nettoyage
# ------------------------------------------------------------------------------
clean_dataset <- function(raw) {

  log <- list()
  step <- function(msg) { log[[length(log) + 1]] <<- msg; message(msg) }

  n0 <- nrow(raw)
  step(sprintf("Depart : %d lignes", n0))

  df <- raw %>% blank_to_na()

  # 1) Doublons stricts -------------------------------------------------------
  n_dup <- sum(duplicated(df))
  df <- df %>% distinct()
  step(sprintf("Doublons stricts supprimes : %d (restant : %d lignes)", n_dup, nrow(df)))

  # 2) Dates --------------------------------------------------------------
  df <- df %>% mutate(consultation_date = parse_mixed_date(consultation_date))
  n_bad_date <- sum(is.na(df$consultation_date))
  step(sprintf("Dates non interpretables : %d", n_bad_date))

  # 3) Region : standardisation texte puis correction via district ------------
  region_std <- function(x) {
    y <- str_to_lower(str_trim(x))
    y <- str_replace_all(y, "[-_ ]+", " ")
    case_when(
      y %in% c("centre", "center", "ctr")        ~ "Centre",
      y %in% c("littoral", "litoral")             ~ "Littoral",
      y %in% c("sud ouest", "sw")                 ~ "Sud-Ouest",
      TRUE ~ str_to_title(x)
    )
  }
  region_saisie_std <- region_std(df$region)
  region_reference  <- district_region_map$region[match(df$district, district_region_map$district)]

  n_region_na_avant <- sum(is.na(df$region))
  n_region_incoherente <- sum(!is.na(region_saisie_std) & region_saisie_std != region_reference)

  # Le district (propre, sans fautes de frappe) fait foi : on realigne
  # systematiquement la region dessus, ce qui corrige en une seule passe
  # les manquants ET les incoherences ("CENTER", "Ctr", "sud ouest", "SW"...).
  df <- df %>% mutate(region = region_reference)
  step(sprintf("Region : %d valeurs manquantes + %d incoherentes -> realignees sur le district (source fiable a 100%%)",
               n_region_na_avant, n_region_incoherente))

  # 4) Genre --------------------------------------------------------------
  n_gender_na_avant <- sum(is.na(df$gender))
  df <- df %>% mutate(gender = clean_gender(gender))
  n_gender_na_apres <- sum(is.na(df$gender))
  df <- df %>% mutate(gender = replace_na(gender, "Non renseigne"))
  step(sprintf("Genre standardise (Homme/Femme) ; manquants : %d -> 'Non renseigne'", n_gender_na_apres))

  # 5) Diagnostic --------------------------------------------------------
  n_diag_na <- sum(is.na(df$diagnosis))
  df <- df %>% mutate(diagnosis = replace_na(diagnosis, "Non renseigne"))
  step(sprintf("Diagnostic manquant : %d -> 'Non renseigne'", n_diag_na))

  # 6) Age : bornes plausibles [0, 100] -----------------------------------
  n_age_invalid <- sum(df$patient_age < 0 | df$patient_age > 100, na.rm = TRUE)
  df <- df %>% mutate(patient_age = if_else(patient_age < 0 | patient_age > 100, NA_real_, patient_age))
  med_age <- median(df$patient_age, na.rm = TRUE)
  df <- df %>% mutate(
    age_impute = is.na(patient_age),
    patient_age = if_else(is.na(patient_age), med_age, patient_age)
  )
  step(sprintf("Age : %d valeurs hors [0,100] -> imputees par la mediane (%.0f ans)", n_age_invalid, med_age))

  # 7) Cout du traitement : negatifs + outliers extremes -------------------
  df <- df %>% mutate(treatment_cost = if_else(treatment_cost < 0, NA_real_, treatment_cost))
  bounds <- tukey_bounds(df$treatment_cost, k = 3)
  n_outlier_cost <- sum(df$treatment_cost > bounds["high"], na.rm = TRUE)
  df <- df %>% mutate(treatment_cost = if_else(treatment_cost > bounds["high"], NA_real_, treatment_cost))

  n_cost_na <- sum(is.na(df$treatment_cost))
  df <- df %>%
    group_by(diagnosis) %>%
    mutate(
      cost_impute = is.na(treatment_cost),
      treatment_cost = if_else(is.na(treatment_cost), median(treatment_cost, na.rm = TRUE), treatment_cost)
    ) %>%
    ungroup() %>%
    mutate(treatment_cost = round(if_else(is.na(treatment_cost), median(treatment_cost, na.rm = TRUE), treatment_cost), 2))
  step(sprintf("Cout traitement : valeurs negatives -> NA, %d outliers extremes (> %.1f) -> NA, %d valeurs manquantes imputees (mediane par diagnostic)",
               n_outlier_cost, bounds["high"], n_cost_na))

  # 8) Statut assurance -----------------------------------------------------
  n_ins_na <- sum(is.na(df$insurance_status))
  df <- df %>% mutate(insurance_status = replace_na(insurance_status, "Non renseigne"))
  step(sprintf("Statut assurance manquant : %d -> 'Non renseigne'", n_ins_na))

  # 9) Type de structure de sante (extrait du nom de la structure) ---------
  df <- df %>% mutate(
    facility_type = case_when(
      str_detect(facility_name, "Hôpital Régional")        ~ "Hopital regional",
      str_detect(facility_name, "District Hospital")       ~ "Hopital de district",
      str_detect(facility_name, "Centre Médical Intégré")  ~ "Centre medical integre",
      str_detect(facility_name, "Centre de Santé Urbain")  ~ "Centre de sante urbain",
      str_detect(facility_name, "Clinique Communautaire")  ~ "Clinique communautaire",
      TRUE ~ "Autre"
    )
  )

  # 10) Doublons "masques" -----------------------------------------------
  # Certains doublons n'etaient pas detectables au depart car caches par des
  # incoherences de saisie (ex: "Male" vs "male"). Une fois les categories
  # standardisees, ces lignes deviennent strictement identiques : on les
  # supprime maintenant, dans une 2e passe de deduplication.
  n_avant_masques <- nrow(df)
  df <- df %>% distinct()
  n_dup_masques <- n_avant_masques - nrow(df)
  step(sprintf("Doublons masques par des incoherences de saisie, reveles apres standardisation : %d (restant : %d lignes)",
               n_dup_masques, nrow(df)))

  attr(df, "cleaning_log") <- unlist(log)
  df
}

if (sys.nframe() == 0) {
  raw <- import_raw_data()
  clean <- clean_dataset(raw)

  cat("\n=== VERIFICATION POST-NETTOYAGE ===\n")
  cat("Lignes finales   :", nrow(clean), "\n")
  cat("Doublons restants:", sum(duplicated(clean)), "\n")
  cat("NA restants par colonne :\n")
  print(colSums(is.na(clean)))
  cat("Regions (nettoyees) :\n"); print(sort(unique(clean$region)))
  cat("Genres (nettoyes)   :\n"); print(sort(unique(clean$gender)))

  write_csv(clean, "data/clean/consultations_clean.csv")
  saveRDS(clean, "data/clean/consultations_clean.rds")
  writeLines(attr(clean, "cleaning_log"), "output/03_journal_nettoyage.txt")
  cat("\n-> Sauvegarde : data/clean/consultations_clean.{csv,rds}, output/03_journal_nettoyage.txt\n")
}
