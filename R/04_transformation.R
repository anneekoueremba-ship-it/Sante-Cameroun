# ==============================================================================
# 04_transformation.R
# ETAPE 4 : TRANSFORMATION
# Objectif : creer les variables necessaires a l'analyse business et aux
# visualisations (tranches d'age, periode, categories de cout, etc.)
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
  library(readr)
  library(stringr)
})

source("R/01_import.R")
source("R/03_cleaning.R")
dir.create("data/clean", showWarnings = FALSE, recursive = TRUE)

mois_fr <- c("Janvier","Fevrier","Mars","Avril","Mai","Juin",
             "Juillet","Aout","Septembre","Octobre","Novembre","Decembre")
jours_fr <- c("Lundi","Mardi","Mercredi","Jeudi","Vendredi","Samedi","Dimanche")

transform_dataset <- function(clean) {

  df <- clean %>%
    mutate(
      # --- Temporel ---------------------------------------------------
      year          = year(consultation_date),
      month_num     = month(consultation_date),
      month_label   = factor(mois_fr[month_num], levels = mois_fr),
      quarter       = paste0("T", quarter(consultation_date)),
      day_of_week   = factor(jours_fr[wday(consultation_date, week_start = 1)], levels = jours_fr),
      is_weekend    = day_of_week %in% c("Samedi","Dimanche"),
      # Saisons simplifiees (Cameroun : convention nationale approximative -
      # saison des pluies grosso modo mi-mars a mi-novembre, saison seche le
      # reste de l'annee). A affiner region par region pour une etude fine.
      saison        = if_else(month_num %in% c(3:11), "Saison des pluies", "Saison seche"),

      # --- Demographie --------------------------------------------------
      age_group     = case_when(
        patient_age < 5   ~ "0-4 ans",
        patient_age < 15  ~ "5-14 ans",
        patient_age < 25  ~ "15-24 ans",
        patient_age < 45  ~ "25-44 ans",
        patient_age < 65  ~ "45-64 ans",
        TRUE              ~ "65 ans et +"
      ),
      age_group     = factor(age_group, levels = c("0-4 ans","5-14 ans","15-24 ans",
                                                     "25-44 ans","45-64 ans","65 ans et +")),

      # --- Sante ----------------------------------------------------
      diagnosis_category = case_when(
        diagnosis %in% c("Paludisme","Tuberculose","Infection Respiratoire","Diarrhée","Typhoïde") ~ "Maladie transmissible",
        diagnosis %in% c("Diabète","Hypertension")   ~ "Maladie chronique",
        diagnosis %in% c("Anémie","Malnutrition")    ~ "Trouble nutritionnel",
        TRUE ~ "Non renseigne"
      ),
      is_stockout   = medication_available == "Stockout",
      is_insured    = insurance_status == "Insured",

      consultation_type_fr = case_when(
        consultation_type == "Emergency"   ~ "Urgence",
        consultation_type == "Follow-up"   ~ "Suivi",
        consultation_type == "Outpatient"  ~ "Consultation externe",
        consultation_type == "Prenatal"    ~ "Prenatal",
        consultation_type == "Vaccination" ~ "Vaccination",
        TRUE ~ consultation_type
      ),

      # --- Cout --------------------------------------------------------
      cost_category = case_when(
        treatment_cost < quantile(treatment_cost, 1/3) ~ "Faible",
        treatment_cost < quantile(treatment_cost, 2/3) ~ "Moyen",
        TRUE ~ "Eleve"
      ),
      cost_category = factor(cost_category, levels = c("Faible","Moyen","Eleve"))
    )

  # --- Historique patient (visites repetees) -----------------------------
  visites <- df %>% count(patient_id, name = "nb_consultations")
  df <- df %>%
    left_join(visites, by = "patient_id") %>%
    mutate(patient_recurrent = nb_consultations > 1)

  df
}

if (sys.nframe() == 0) {
  raw   <- import_raw_data()
  clean <- clean_dataset(raw)
  final <- transform_dataset(clean)

  cat("=== TRANSFORMATION ===\n")
  cat("Lignes :", nrow(final), " | Colonnes :", ncol(final), "\n")
  cat("Nouvelles variables :\n")
  print(setdiff(names(final), names(clean)))

  write_csv(final, "data/clean/consultations_final.csv")
  saveRDS(final, "data/clean/consultations_final.rds")
  cat("\n-> Sauvegarde : data/clean/consultations_final.{csv,rds}\n")
}
