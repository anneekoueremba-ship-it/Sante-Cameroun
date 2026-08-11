# ==============================================================================
# 05_analyse_business.R
# ETAPE 5 : ANALYSE BUSINESS
# Objectif : repondre aux questions metier du ministere de la sante, pas
# seulement produire des tableaux.
#
# Questions traitees :
#   Q1 - Quelle est la charge de morbidite par region et par pathologie ?
#   Q2 - Comment les consultations evoluent-elles dans le temps (saisonnalite) ?
#   Q3 - Quel est le taux de rupture de medicaments, et ou est-il le plus critique ?
#   Q4 - Quel est le cout moyen du traitement par pathologie / assurance / region ?
#   Q5 - Quelle est la couverture d'assurance selon la region et l'age ?
#   Q6 - Quel est le profil demographique (age/genre) par pathologie ?
#   Q7 - Quelle est la charge par type de consultation (urgence, suivi, etc.) ?
#   Q8 - Quelles sont les structures de sante les plus sollicitees ?
#   Q9 - La rupture de stock est-elle associee a un cout de traitement plus eleve ?
#   Q10- Quelles sont les zones/populations les plus vulnerables (a prioriser) ?
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
})

source("R/01_import.R")
source("R/03_cleaning.R")
source("R/04_transformation.R")

dir.create("output/tables", showWarnings = FALSE, recursive = TRUE)

run_business_analysis <- function(df) {

  # Q1 - Morbidite par region x diagnostic ----------------------------------
  q1_morbidite_region_diag <- df %>%
    filter(diagnosis != "Non renseigne") %>%
    count(region, diagnosis, name = "nb_consultations") %>%
    group_by(region) %>%
    mutate(part_region = round(100 * nb_consultations / sum(nb_consultations), 1)) %>%
    ungroup() %>%
    arrange(region, desc(nb_consultations))

  q1_top_diagnostic_national <- df %>%
    filter(diagnosis != "Non renseigne") %>%
    count(diagnosis, name = "nb_consultations") %>%
    mutate(part_pct = round(100 * nb_consultations / sum(nb_consultations), 1)) %>%
    arrange(desc(nb_consultations))

  # Q2 - Evolution temporelle -------------------------------------------
  q2_evolution_mensuelle <- df %>%
    count(year, month_num, month_label, name = "nb_consultations") %>%
    arrange(year, month_num)

  q2_evolution_paludisme <- df %>%
    filter(diagnosis == "Paludisme") %>%
    count(month_num, month_label, saison, name = "nb_consultations") %>%
    arrange(month_num)

  # Q3 - Rupture de medicaments -------------------------------------------
  q3_stockout_region <- df %>%
    group_by(region) %>%
    summarise(
      nb_consultations = n(),
      nb_stockout = sum(is_stockout),
      taux_stockout_pct = round(100 * mean(is_stockout), 1),
      .groups = "drop"
    ) %>%
    arrange(desc(taux_stockout_pct))

  q3_stockout_diagnostic <- df %>%
    filter(diagnosis != "Non renseigne") %>%
    group_by(diagnosis) %>%
    summarise(taux_stockout_pct = round(100 * mean(is_stockout), 1), nb = n(), .groups = "drop") %>%
    arrange(desc(taux_stockout_pct))

  q3_stockout_type_structure <- df %>%
    group_by(facility_type) %>%
    summarise(taux_stockout_pct = round(100 * mean(is_stockout), 1), nb = n(), .groups = "drop") %>%
    arrange(desc(taux_stockout_pct))

  # Q4 - Cout moyen ---------------------------------------------------------
  q4_cout_par_diagnostic <- df %>%
    filter(diagnosis != "Non renseigne") %>%
    group_by(diagnosis) %>%
    summarise(cout_moyen = round(mean(treatment_cost), 2),
              cout_median = round(median(treatment_cost), 2),
              .groups = "drop") %>%
    arrange(desc(cout_moyen))

  q4_cout_par_assurance <- df %>%
    group_by(insurance_status) %>%
    summarise(cout_moyen = round(mean(treatment_cost), 2), n = n(), .groups = "drop")

  q4_cout_par_region <- df %>%
    group_by(region) %>%
    summarise(cout_moyen = round(mean(treatment_cost), 2), .groups = "drop") %>%
    arrange(desc(cout_moyen))

  # Q5 - Couverture assurance -----------------------------------------------
  q5_assurance_region <- df %>%
    group_by(region) %>%
    summarise(taux_couverture_pct = round(100 * mean(is_insured), 1), .groups = "drop") %>%
    arrange(taux_couverture_pct)

  q5_assurance_age <- df %>%
    group_by(age_group) %>%
    summarise(taux_couverture_pct = round(100 * mean(is_insured), 1), .groups = "drop")

  # Q6 - Profil demographique par diagnostic --------------------------------
  q6_age_genre_diagnostic <- df %>%
    filter(diagnosis != "Non renseigne") %>%
    group_by(diagnosis) %>%
    summarise(
      age_moyen = round(mean(patient_age), 1),
      part_femmes_pct = round(100 * mean(gender == "Femme"), 1),
      .groups = "drop"
    ) %>%
    arrange(desc(age_moyen))

  # Q7 - Charge par type de consultation -------------------------------------
  q7_type_consultation <- df %>%
    count(consultation_type_fr, name = "nb_consultations") %>%
    mutate(part_pct = round(100 * nb_consultations / sum(nb_consultations), 1)) %>%
    arrange(desc(nb_consultations))

  # Q8 - Structures les plus sollicitees ------------------------------------
  q8_top_structures <- df %>%
    count(facility_name, district, region, facility_type, name = "nb_consultations") %>%
    arrange(desc(nb_consultations)) %>%
    slice_head(n = 15)

  # Q9 - Rupture de stock vs cout --------------------------------------------
  q9_stockout_vs_cout <- df %>%
    group_by(is_stockout) %>%
    summarise(cout_moyen = round(mean(treatment_cost), 2), n = n(), .groups = "drop") %>%
    mutate(statut = if_else(is_stockout, "Rupture de stock", "Medicament disponible"))

  # Q10 - Indice de vulnerabilite --------------------------------------------
  # Population a risque = non assuree + diagnostic transmissible + rupture de stock
  q10_vulnerabilite_region <- df %>%
    mutate(vulnerable = !is_insured & diagnosis_category == "Maladie transmissible" & is_stockout) %>%
    group_by(region) %>%
    summarise(
      nb_consultations = n(),
      nb_vulnerables = sum(vulnerable),
      taux_vulnerabilite_pct = round(100 * mean(vulnerable), 2),
      .groups = "drop"
    ) %>%
    arrange(desc(taux_vulnerabilite_pct))

  list(
    q1_morbidite_region_diag     = q1_morbidite_region_diag,
    q1_top_diagnostic_national   = q1_top_diagnostic_national,
    q2_evolution_mensuelle       = q2_evolution_mensuelle,
    q2_evolution_paludisme       = q2_evolution_paludisme,
    q3_stockout_region           = q3_stockout_region,
    q3_stockout_diagnostic       = q3_stockout_diagnostic,
    q3_stockout_type_structure   = q3_stockout_type_structure,
    q4_cout_par_diagnostic       = q4_cout_par_diagnostic,
    q4_cout_par_assurance        = q4_cout_par_assurance,
    q4_cout_par_region           = q4_cout_par_region,
    q5_assurance_region          = q5_assurance_region,
    q5_assurance_age             = q5_assurance_age,
    q6_age_genre_diagnostic      = q6_age_genre_diagnostic,
    q7_type_consultation         = q7_type_consultation,
    q8_top_structures            = q8_top_structures,
    q9_stockout_vs_cout          = q9_stockout_vs_cout,
    q10_vulnerabilite_region     = q10_vulnerabilite_region
  )
}

if (sys.nframe() == 0) {
  raw   <- import_raw_data()
  clean <- clean_dataset(raw)
  final <- transform_dataset(clean)

  resultats <- run_business_analysis(final)

  cat("=== ANALYSE BUSINESS ===\n")
  cat("Nombre de tableaux produits :", length(resultats), "\n\n")

  cat("--- Top 3 diagnostics (national) ---\n")
  print(head(resultats$q1_top_diagnostic_national, 3))

  cat("\n--- Taux de rupture de stock par region (top 3) ---\n")
  print(head(resultats$q3_stockout_region, 3))

  cat("\n--- Regions les plus vulnerables (top 3) ---\n")
  print(head(resultats$q10_vulnerabilite_region, 3))

  for (nom in names(resultats)) {
    write_csv(resultats[[nom]], file.path("output/tables", paste0(nom, ".csv")))
  }
  saveRDS(resultats, "output/tables/business_kpis.rds")
  cat("\n-> Sauvegarde de", length(resultats), "tableaux dans output/tables/\n")
}
