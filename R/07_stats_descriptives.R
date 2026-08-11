# ==============================================================================
# 07_stats_descriptives.R
# ETAPE 7 : STATISTIQUES DESCRIPTIVES
# Objectif : resumer les donnees (moyenne, mediane, variance, distribution)
# pour comprendre les tendances generales, independamment des questions
# business specifiques.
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

describe_numeric <- function(x) {
  tibble(
    n         = sum(!is.na(x)),
    moyenne   = round(mean(x, na.rm = TRUE), 2),
    mediane   = round(median(x, na.rm = TRUE), 2),
    ecart_type= round(sd(x, na.rm = TRUE), 2),
    variance  = round(var(x, na.rm = TRUE), 2),
    min       = round(min(x, na.rm = TRUE), 2),
    q1        = round(quantile(x, 0.25, na.rm = TRUE), 2),
    q3        = round(quantile(x, 0.75, na.rm = TRUE), 2),
    max       = round(max(x, na.rm = TRUE), 2)
  )
}

run_descriptive_stats <- function(df) {

  # --- Variables numeriques : age et cout -----------------------------
  stats_numeriques <- bind_rows(
    describe_numeric(df$patient_age)    %>% mutate(variable = "Age du patient", .before = 1),
    describe_numeric(df$treatment_cost) %>% mutate(variable = "Cout du traitement", .before = 1)
  )

  # --- Age / cout par groupe -------------------------------------------
  stats_age_par_diagnostic <- df %>%
    filter(diagnosis != "Non renseigne") %>%
    group_by(diagnosis) %>%
    summarise(across(patient_age, list(moyenne = ~round(mean(.x),1), mediane = ~median(.x),
                                        ecart_type = ~round(sd(.x),1)), .names = "{fn}"), .groups = "drop")

  stats_cout_global <- df %>%
    summarise(across(treatment_cost, list(moyenne = ~round(mean(.x),2), mediane = ~median(.x),
                                           ecart_type = ~round(sd(.x),2)), .names = "{fn}"))

  # --- Distributions (frequences) des variables categorielles -----------------
  freq_table <- function(col) {
    df %>% count(.data[[col]], name = "n") %>%
      mutate(pct = round(100 * n / sum(n), 1)) %>%
      arrange(desc(n)) %>%
      rename(modalite = 1)
  }

  distributions <- list(
    region             = freq_table("region"),
    gender             = freq_table("gender"),
    diagnosis          = freq_table("diagnosis"),
    consultation_type_fr = freq_table("consultation_type_fr"),
    insurance_status   = freq_table("insurance_status"),
    medication_available = freq_table("medication_available"),
    age_group          = freq_table("age_group"),
    facility_type      = freq_table("facility_type")
  )

  # --- Tableau croise region x genre -------------------------------------
  crosstab_region_genre <- df %>%
    count(region, gender) %>%
    pivot_wider(names_from = gender, values_from = n, values_fill = 0)

  list(
    stats_numeriques         = stats_numeriques,
    stats_age_par_diagnostic = stats_age_par_diagnostic,
    stats_cout_global        = stats_cout_global,
    distributions            = distributions,
    crosstab_region_genre    = crosstab_region_genre
  )
}

if (sys.nframe() == 0) {
  raw   <- import_raw_data()
  clean <- clean_dataset(raw)
  final <- transform_dataset(clean)

  stats <- run_descriptive_stats(final)

  cat("=== STATISTIQUES DESCRIPTIVES ===\n\n")
  cat("--- Age et cout (resume) ---\n")
  print(stats$stats_numeriques)

  cat("\n--- Distribution des regions ---\n")
  print(stats$distributions$region)

  write_csv(stats$stats_numeriques, "output/tables/07_stats_numeriques.csv")
  write_csv(stats$stats_age_par_diagnostic, "output/tables/07_stats_age_par_diagnostic.csv")
  write_csv(stats$crosstab_region_genre, "output/tables/07_crosstab_region_genre.csv")
  for (nom in names(stats$distributions)) {
    write_csv(stats$distributions[[nom]], file.path("output/tables", paste0("07_distribution_", nom, ".csv")))
  }
  saveRDS(stats, "output/tables/descriptive_stats.rds")
  cat("\n-> Sauvegarde des statistiques descriptives dans output/tables/\n")
}
