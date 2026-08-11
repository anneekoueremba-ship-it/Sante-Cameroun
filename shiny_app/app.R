# ==============================================================================
# app.R - Dashboard "Sante Cameroun"
# ETAPE 8 du workflow : interface interactive avec Shiny.
# Charte graphique : domaine sante publique - bleu-teal medical, vert clinique,
# alertes ambre/corail. Design clean, moderne, professionnel (bslib + Bootstrap 5).
# ==============================================================================

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(bsicons)
  library(shinyWidgets)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(plotly)
  library(DT)
  library(scales)
  library(readr)
  library(lubridate)
})

# ------------------------------------------------------------------------------
# Resolution de chemins : l'app peut etre lancee depuis shiny_app/ (cas normal
# avec shiny::runApp("shiny_app")) ou depuis la racine du projet.
# ------------------------------------------------------------------------------
proj_path <- function(rel) {
  candidates <- c(file.path("..", rel), rel, file.path(".", rel))
  hit <- candidates[file.exists(candidates)]
  if (length(hit) == 0) return(file.path("..", rel))
  hit[1]
}

source(proj_path("R/00_theme.R"))

# ------------------------------------------------------------------------------
# Chargement des donnees (pipeline complet si les fichiers n'existent pas encore)
# ------------------------------------------------------------------------------
data_path <- proj_path("data/clean/consultations_final.rds")

if (file.exists(data_path)) {
  df_all <- readRDS(data_path)
} else {
  message("Donnees nettoyees introuvables -> execution du pipeline complet...")
  source(proj_path("R/01_import.R"))
  source(proj_path("R/03_cleaning.R"))
  source(proj_path("R/04_transformation.R"))
  raw    <- import_raw_data(proj_path("data/sante_cameroun_raw.csv"))
  clean  <- clean_dataset(raw)
  df_all <- transform_dataset(clean)
}

log_path       <- proj_path("output/03_journal_nettoyage.txt")
missing_path   <- proj_path("output/02_valeurs_manquantes.csv")
cleaning_log   <- if (file.exists(log_path)) readLines(log_path, warn = FALSE) else character(0)
missing_before <- if (file.exists(missing_path)) read_csv(missing_path, show_col_types = FALSE) else NULL

DATE_MIN <- min(df_all$consultation_date, na.rm = TRUE)
DATE_MAX <- max(df_all$consultation_date, na.rm = TRUE)

insurance_choices <- c("Assure" = "Insured", "Non assure" = "Uninsured", "Non renseigne" = "Non renseigne")
gender_choices    <- sort(unique(df_all$gender))

fmt_pct <- function(x) paste0(format(round(x, 1), nsmall = 1), " %")
fmt_num <- function(x) comma(x, accuracy = 1)
fmt_money <- function(x) paste0(format(round(x, 2), nsmall = 2), " $")

# ==============================================================================
# UI
# ==============================================================================

theme_sante_app <- bs_theme(
  version     = 5,
  bg          = "#F5F8F9",
  fg          = "#1F2A37",
  primary     = "#0E7C86",
  secondary   = "#2CA58D",
  success     = "#2CA58D",
  info        = "#4C93B0",
  warning     = "#F2A541",
  danger      = "#D64550",
  base_font   = font_collection("Poppins", "Segoe UI", "system-ui", "sans-serif"),
  heading_font= font_collection("Poppins", "Segoe UI", "system-ui", "sans-serif"),
  "border-radius" = "0.9rem",
  "navbar-padding-y" = "0.65rem"
)

# KPI maison (icone a gauche, texte a droite) : plus fiable qu'un value_box
# bslib a cette taille compacte (grille de 4-5 KPI sur une ligne), sans risque
# de chevauchement icone/texte ni de troncature verticale. Voir .kpi-card en CSS.
kpi_card <- function(title, value, subtitle = NULL, icon_name, color = "primary") {
  div(class = paste0("kpi-card kpi-", color),
      div(class = "kpi-icon", bs_icon(icon_name)),
      div(class = "kpi-text",
          div(class = "kpi-title", title),
          div(class = "kpi-value", value),
          if (!is.null(subtitle)) div(class = "kpi-subtitle", subtitle)
      )
  )
}

filtres_sidebar <- sidebar(
  title = NULL, width = 300, open = "desktop",
  div(class = "sidebar-title", bs_icon("sliders"), "Filtres"),

  div(class = "filter-label", "Periode de consultation"),
  dateRangeInput("f_dates", NULL, start = DATE_MIN, end = DATE_MAX,
                 min = DATE_MIN, max = DATE_MAX, language = "fr", separator = " -> "),

  div(class = "filter-label", "Region"),
  pickerInput("f_region", NULL, choices = sort(unique(df_all$region)),
              selected = sort(unique(df_all$region)), multiple = TRUE,
              options = pickerOptions(actionsBox = TRUE, size = 10, selectedTextFormat = "count > 3",
                                       liveSearch = TRUE, noneSelectedText = "Aucune region")),

  div(class = "filter-label", "Pathologie (diagnostic)"),
  pickerInput("f_diagnosis", NULL, choices = sort(unique(df_all$diagnosis)),
              selected = sort(unique(df_all$diagnosis)), multiple = TRUE,
              options = pickerOptions(actionsBox = TRUE, size = 10, selectedTextFormat = "count > 3",
                                       liveSearch = TRUE)),

  div(class = "filter-label", "Type de consultation"),
  pickerInput("f_type", NULL, choices = sort(unique(df_all$consultation_type_fr)),
              selected = sort(unique(df_all$consultation_type_fr)), multiple = TRUE,
              options = pickerOptions(actionsBox = TRUE, size = 10, selectedTextFormat = "count > 3")),

  div(class = "filter-label", "Statut d'assurance"),
  pickerInput("f_insurance", NULL, choices = insurance_choices,
              selected = unname(insurance_choices), multiple = TRUE,
              options = pickerOptions(actionsBox = TRUE)),

  div(class = "filter-label", "Genre"),
  pickerInput("f_gender", NULL, choices = gender_choices,
              selected = gender_choices, multiple = TRUE,
              options = pickerOptions(actionsBox = TRUE)),

  br(),
  actionButton("f_reset", "Reinitialiser les filtres", icon = icon("rotate-left"),
               class = "btn-outline-secondary btn-sm w-100")
)

ui <- page_navbar(
  title = tagList(bs_icon("heart-pulse-fill"), "Sante Cameroun"),
  id = "nav",
  theme = theme_sante_app,
  sidebar = filtres_sidebar,
  # fillable=FALSE : chaque onglet contient plusieurs rangees de cartes (KPI +
  # 2 rangees de graphiques) qui depassent la hauteur d'un ecran. En mode
  # fillable=TRUE, bslib tente de tout faire tenir sans scroll et "ecrase"
  # (flex-shrink) les premieres rangees a hauteur quasi nulle -> plotly.js
  # echoue a dessiner ses axes ("axis scaling") sur un conteneur de 0px.
  # En flux normal (fillable=FALSE), la page defile et chaque carte garde sa
  # hauteur explicite.
  fillable = FALSE,
  header = tags$head(
    tags$link(rel = "stylesheet", href = "custom.css"),
    # Filet de securite : au tout premier chargement, certaines cards bslib
    # "fill" n'ont pas encore de taille resolue quand plotly dessine ses
    # premiers graphiques a axes (0 px -> erreur interne plotly.js). Un resize
    # global force plotly a recalculer/redessiner une fois le layout stabilise.
    tags$script(HTML(
      "window.addEventListener('load', function() {
         setTimeout(function() { window.dispatchEvent(new Event('resize')); }, 400);
         setTimeout(function() { window.dispatchEvent(new Event('resize')); }, 1200);
       });"
    ))
  ),

  # ---------------------------------------------------------------------- Vue d'ensemble
  nav_panel(
    title = "Vue d'ensemble", icon = bs_icon("speedometer2"),
    div(class = "section-title", "Indicateurs cles"),
    div(class = "section-subtitle", "Chiffres agreges selon les filtres actifs (panneau de gauche)"),
    layout_column_wrap(
      width = "200px", fill = FALSE, height = "130px",
      uiOutput("kpi_total"), uiOutput("kpi_patients"), uiOutput("kpi_cout"),
      uiOutput("kpi_stockout"), uiOutput("kpi_assurance")
    ),
    layout_columns(
      col_widths = c(8, 4),
      card(full_screen = TRUE, height = "380px", card_header("Evolution mensuelle des consultations"),
           plotlyOutput("plot_evolution", height = "100%")),
      card(full_screen = TRUE, height = "380px", card_header("Pathologies les plus frequentes"),
           plotlyOutput("plot_top_diag", height = "100%"))
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(full_screen = TRUE, height = "420px", card_header("Charge de morbidite : region x pathologie"),
           plotlyOutput("plot_heatmap", height = "100%")),
      card(full_screen = TRUE, height = "420px", card_header("Repartition par type de consultation"),
           plotlyOutput("plot_donut_type", height = "100%"))
    )
  ),

  # ---------------------------------------------------------------------- Demographie
  nav_panel(
    title = "Demographie", icon = bs_icon("people-fill"),
    div(class = "section-title", "Profil demographique des patients"),
    layout_column_wrap(
      width = "220px", fill = FALSE, height = "130px",
      uiOutput("kpi_age_moyen"), uiOutput("kpi_pct_femmes"), uiOutput("kpi_recurrents")
    ),
    layout_columns(
      col_widths = c(7, 5),
      card(full_screen = TRUE, height = "460px", card_header("Repartition par age et par genre"),
           plotlyOutput("plot_pyramide", height = "100%")),
      card(full_screen = TRUE, height = "460px", card_header("Age moyen par pathologie"),
           plotlyOutput("plot_age_diag", height = "100%"))
    ),
    card(card_header("Tableau croise : region x genre"), DTOutput("table_crosstab"))
  ),

  # ---------------------------------------------------------------------- Pathologies
  nav_panel(
    title = "Pathologies", icon = bs_icon("clipboard2-pulse-fill"),
    div(class = "section-title", "Analyse des pathologies"),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, height = "420px", card_header("Nombre de consultations par diagnostic"),
           plotlyOutput("plot_top_diag2", height = "100%")),
      card(full_screen = TRUE, height = "420px", card_header("Cout moyen du traitement par diagnostic"),
           plotlyOutput("plot_cout_diag", height = "100%"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, height = "400px", card_header("Repartition transmissible / chronique / nutritionnel"),
           plotlyOutput("plot_diag_categorie", height = "100%")),
      card(full_screen = TRUE, height = "400px", card_header("Saisonnalite du paludisme"),
           plotlyOutput("plot_saison_palu", height = "100%"))
    )
  ),

  # ---------------------------------------------------------------------- Ressources & Acces
  nav_panel(
    title = "Ressources & Acces", icon = bs_icon("capsule"),
    div(class = "section-title", "Disponibilite des medicaments et acces financier"),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, height = "420px", card_header("Taux de rupture de medicaments par region"),
           plotlyOutput("plot_stockout_region", height = "100%")),
      card(full_screen = TRUE, height = "420px", card_header("Taux de rupture par type de structure"),
           plotlyOutput("plot_stockout_facility", height = "100%"))
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(full_screen = TRUE, height = "420px", card_header("Couverture d'assurance par region"),
           plotlyOutput("plot_assurance_region", height = "100%")),
      card(full_screen = TRUE, height = "420px", card_header("Impact de la rupture de stock sur le cout"),
           plotlyOutput("plot_stockout_cout", height = "100%"))
    )
  ),

  # ---------------------------------------------------------------------- Qualite des donnees
  nav_panel(
    title = "Qualite des donnees", icon = bs_icon("shield-check"),
    div(class = "section-title", "Transparence sur le nettoyage des donnees"),
    div(class = "section-subtitle", "Le dataset source contenait volontairement des problemes de qualite : cette page documente les corrections appliquees."),
    layout_column_wrap(
      width = "220px", fill = FALSE, height = "130px",
      uiOutput("kpi_lignes_brutes"), uiOutput("kpi_doublons"),
      uiOutput("kpi_lignes_finales"), uiOutput("kpi_pct_impute")
    ),
    layout_columns(
      col_widths = c(6, 6),
      card(card_header("Valeurs manquantes AVANT nettoyage"), DTOutput("table_missing_before")),
      card(card_header("Journal des corrections appliquees"),
           tags$pre(style = "white-space: pre-wrap; font-size: 0.82rem; color:#1F2A37;",
                    paste(cleaning_log, collapse = "\n")))
    )
  ),

  # ---------------------------------------------------------------------- Donnees
  nav_panel(
    title = "Donnees", icon = bs_icon("table"),
    div(class = "section-title", "Donnees detaillees (nettoyees et enrichies)"),
    div(class = "section-subtitle", "Filtrees selon le panneau de gauche. Export possible en CSV."),
    downloadButton("dl_csv", "Telecharger (CSV)", class = "btn-primary btn-sm mb-3"),
    card(DTOutput("table_donnees"))
  ),

  # ---------------------------------------------------------------------- A propos
  nav_panel(
    title = "A propos", icon = bs_icon("info-circle-fill"),
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("Contexte et methodologie"),
        p("Ce dashboard restitue l'analyse d'un dataset simule de consultations dans des ",
          "centres de sante au Cameroun, dans le cadre d'une collaboration avec un ministere de la sante."),
        p("Le dataset contenait volontairement des problemes courants en conditions reelles : valeurs manquantes, ",
          "doublons (parfois masques par des incoherences de saisie), fautes de frappe, categories incoherentes, ",
          "dates dans deux formats differents, et valeurs aberrantes (ages ou couts impossibles)."),
        div(class = "section-title", "Workflow complet applique"),
        div(class = "workflow-step", div(class="workflow-num","1"), div(strong("Import"), " — Chargement du CSV source (10 300 lignes).")),
        div(class = "workflow-step", div(class="workflow-num","2"), div(strong("Exploration"), " — Diagnostic des problemes de qualite avant toute action.")),
        div(class = "workflow-step", div(class="workflow-num","3"), div(strong("Nettoyage"), " — Doublons, valeurs manquantes, categories, dates, valeurs aberrantes.")),
        div(class = "workflow-step", div(class="workflow-num","4"), div(strong("Transformation"), " — Tranches d'age, saisons, categories de cout, indicateurs derives.")),
        div(class = "workflow-step", div(class="workflow-num","5"), div(strong("Analyse business"), " — 10 questions metier (morbidite, rupture de stock, cout, assurance...).")),
        div(class = "workflow-step", div(class="workflow-num","6"), div(strong("Visualisation"), " — Graphiques ggplot2 avec charte graphique sante dediee.")),
        div(class = "workflow-step", div(class="workflow-num","7"), div(strong("Statistiques descriptives"), " — Moyennes, medianes, distributions.")),
        div(class = "workflow-step", div(class="workflow-num","8"), div(strong("Dashboard"), " — Cette interface Shiny interactive.")),
        div(class = "workflow-step", div(class="workflow-num","9"), div(strong("Reporting"), " — Rapport complet (R Markdown) pour le ministere.")),
        div(class = "workflow-step", div(class="workflow-num","10"), div(strong("Recommandations"), " — Actions prioritaires, voir ci-contre."))
      ),
      card(
        card_header("Recommandations prioritaires"),
        div(class = "reco-card urgent",
            strong("Renforcer l'approvisionnement en medicaments"),
            p(class="mb-0", "Les regions et pathologies a fort taux de rupture doivent etre priorisees dans la chaine logistique.")),
        div(class = "reco-card urgent",
            strong("Etendre la couverture d'assurance"),
            p(class="mb-0", "Les regions a faible taux de couverture concentrent un risque financier pour les patients.")),
        div(class = "reco-card moyen",
            strong("Anticiper la saisonnalite du paludisme"),
            p(class="mb-0", "Pre-positionner les traitements antipaludiques avant le pic de saison des pluies.")),
        div(class = "reco-card moyen",
            strong("Cibler les populations vulnerables"),
            p(class="mb-0", "Combinaison non-assure + maladie transmissible + rupture de stock = priorite d'intervention.")),
        div(class = "reco-card",
            strong("Fiabiliser la collecte de donnees"),
            p(class="mb-0", "Standardiser les formulaires de saisie (genre, region, dates) pour reduire le nettoyage necessaire.")),
        hr(),
        p(class = "text-muted small", "Rapport complet avec analyse detaillee : voir report/rapport_final.html")
      )
    ),
    tags$footer(class = "app-footer",
                paste0("Dashboard Sante Cameroun - Analyse R & Shiny - ", format(Sys.Date(), "%Y")))
  )
)

# ==============================================================================
# SERVER
# ==============================================================================

server <- function(input, output, session) {

  observeEvent(input$f_reset, {
    updateDateRangeInput(session, "f_dates", start = DATE_MIN, end = DATE_MAX)
    updatePickerInput(session, "f_region", selected = sort(unique(df_all$region)))
    updatePickerInput(session, "f_diagnosis", selected = sort(unique(df_all$diagnosis)))
    updatePickerInput(session, "f_type", selected = sort(unique(df_all$consultation_type_fr)))
    updatePickerInput(session, "f_insurance", selected = unname(insurance_choices))
    updatePickerInput(session, "f_gender", selected = gender_choices)
  })

  df_filtered <- reactive({
    req(input$f_dates)
    df_all %>%
      filter(
        consultation_date >= input$f_dates[1],
        consultation_date <= input$f_dates[2],
        region %in% input$f_region,
        diagnosis %in% input$f_diagnosis,
        consultation_type_fr %in% input$f_type,
        insurance_status %in% input$f_insurance,
        gender %in% input$f_gender
      )
  })

  no_data_plot <- function(msg = "Aucune donnee pour ces filtres") {
    ggplot() + annotate("text", x = 0, y = 0, label = msg, color = sante_palette$gray, size = 5) +
      theme_void()
  }

  # ---------------------------------------------------------------- KPIs
  output$kpi_total <- renderUI({
    d <- df_filtered()
    kpi_card(title = "Consultations", value = fmt_num(nrow(d)),
             subtitle = sprintf("%s patients uniques", fmt_num(n_distinct(d$patient_id))),
             icon_name = "clipboard2-pulse", color = "primary")
  })
  output$kpi_patients <- renderUI({
    d <- df_filtered()
    kpi_card(title = "Patients uniques", value = fmt_num(n_distinct(d$patient_id)),
             subtitle = sprintf("%s consult. recurrentes", fmt_num(sum(d$patient_recurrent))),
             icon_name = "person-badge", color = "info")
  })
  output$kpi_cout <- renderUI({
    d <- df_filtered()
    kpi_card(title = "Cout moyen du traitement", value = if (nrow(d)) fmt_money(mean(d$treatment_cost)) else "-",
             subtitle = "Par consultation", icon_name = "cash-coin", color = "secondary")
  })
  output$kpi_stockout <- renderUI({
    d <- df_filtered()
    taux <- if (nrow(d)) 100 * mean(d$is_stockout) else 0
    kpi_card(title = "Taux de rupture de stock", value = fmt_pct(taux),
             subtitle = "Medicament indisponible", icon_name = "exclamation-triangle",
             color = if (taux > 20) "danger" else "warning")
  })
  output$kpi_assurance <- renderUI({
    d <- df_filtered()
    taux <- if (nrow(d)) 100 * mean(d$is_insured) else 0
    kpi_card(title = "Couverture d'assurance", value = fmt_pct(taux),
             subtitle = "Consultations couvertes", icon_name = "shield-check", color = "secondary")
  })

  output$kpi_age_moyen <- renderUI({
    d <- df_filtered()
    kpi_card(title = "Age moyen", value = if (nrow(d)) paste(round(mean(d$patient_age)), "ans") else "-",
             icon_name = "calendar-heart", color = "primary")
  })
  output$kpi_pct_femmes <- renderUI({
    d <- df_filtered()
    kpi_card(title = "Part de femmes", value = if (nrow(d)) fmt_pct(100 * mean(d$gender == "Femme")) else "-",
             icon_name = "gender-female", color = "secondary")
  })
  output$kpi_recurrents <- renderUI({
    d <- df_filtered()
    kpi_card(title = "Patients recurrents", value = if (nrow(d)) fmt_pct(100 * mean(d$patient_recurrent)) else "-",
             icon_name = "arrow-repeat", color = "info")
  })

  output$kpi_lignes_brutes <- renderUI(kpi_card(title = "Lignes brutes (source)", value = "10 300", icon_name = "database", color = "primary"))
  output$kpi_doublons <- renderUI(kpi_card(title = "Doublons supprimes", value = "296", icon_name = "copy", color = "danger"))
  output$kpi_lignes_finales <- renderUI(kpi_card(title = "Lignes finales (fiables)", value = fmt_num(nrow(df_all)), icon_name = "check-circle", color = "secondary"))
  output$kpi_pct_impute <- renderUI({
    pct <- round(100 * mean(df_all$age_impute | df_all$cost_impute), 1)
    kpi_card(title = "Valeurs imputees", value = fmt_pct(pct), icon_name = "magic", color = "warning")
  })

  # ---------------------------------------------------------------- Graphiques : Vue d'ensemble
  # NB : les graphiques interactifs sont construits directement avec plot_ly()
  # (et non via ggplotly()) : la combinaison ggplot2 4.x / plotly 4.12 provoque
  # une erreur cliente ("axis scaling") sur les graphiques a axes lors de la
  # conversion. Les exports ggplot2 statiques (rapport, dossier output/figures)
  # ne sont pas concernes et gardent la charte graphique "sante" habituelle.

  
  output$plot_evolution <- renderPlotly({
    d <- df_filtered()
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% count(year, month_num, month_label, name = "n") %>% arrange(year, month_num)
    plot_ly(agg, x = ~month_label, y = ~n, type = "scatter", mode = "lines+markers",
            line = list(color = sante_palette$primary, width = 3),
            marker = list(color = sante_palette$primary_dark, size = 8),
            text = ~paste0(month_label, " : ", comma(n), " consultations"), hoverinfo = "text") %>%
      layout(xaxis = list(title = "", categoryorder = "array", categoryarray = agg$month_label),
             yaxis = list(title = "Consultations", rangemode = "tozero"),
             margin = list(t = 10)) %>%
      config(displayModeBar = FALSE)
  })

  bar_diag_plot <- function(d) {
    d <- d %>% filter(diagnosis != "Non renseigne")
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% count(diagnosis, name = "n") %>% arrange(n)
    plot_ly(agg, x = ~n, y = ~factor(diagnosis, levels = diagnosis), type = "bar", orientation = "h",
            marker = list(color = sante_palette$primary), textposition = "none",
            text = ~paste0(diagnosis, " : ", comma(n)), hoverinfo = "text") %>%
      layout(xaxis = list(title = "Consultations"), yaxis = list(title = ""),
             margin = list(t = 10, l = 150)) %>%
      config(displayModeBar = FALSE)
  }
  output$plot_top_diag  <- renderPlotly({ bar_diag_plot(df_filtered()) })
  output$plot_top_diag2 <- renderPlotly({ bar_diag_plot(df_filtered()) })

  output$plot_heatmap <- renderPlotly({
    d <- df_filtered() %>% filter(diagnosis != "Non renseigne")
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg  <- d %>% count(region, diagnosis, name = "n")
    wide <- agg %>% tidyr::pivot_wider(names_from = diagnosis, values_from = n, values_fill = 0)
    regions <- wide$region
    mat <- as.matrix(wide[, -1, drop = FALSE])
    plot_ly(x = colnames(mat), y = regions, z = mat, type = "heatmap",
            colors = grDevices::colorRampPalette(sante_seq_palette)(256),
            hovertemplate = "%{y} / %{x} : %{z}<extra></extra>",
            colorbar = list(title = "N")) %>%
      layout(xaxis = list(title = "", tickangle = -40), yaxis = list(title = ""),
             margin = list(t = 10)) %>%
      config(displayModeBar = FALSE)
  })

  output$plot_donut_type <- renderPlotly({
    d <- df_filtered()
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% count(consultation_type_fr, name = "n") %>% mutate(pct = round(100*n/sum(n),1))
    plot_ly(agg, labels = ~consultation_type_fr, values = ~n, type = "pie", hole = 0.55,
            marker = list(colors = sante_qual_palette, line = list(color = "#FFFFFF", width = 2)),
            textinfo = "label+percent", hoverinfo = "text",
            text = ~paste0(consultation_type_fr, " : ", comma(n), " (", pct, "%)")) %>%
      layout(showlegend = TRUE, margin = list(t = 10),
             legend = list(orientation = "h", y = -0.1)) %>%
      config(displayModeBar = FALSE)
  })

  # ---------------------------------------------------------------- Demographie
  output$plot_pyramide <- renderPlotly({
    d <- df_filtered() %>% filter(gender != "Non renseigne")
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% count(age_group, gender)
    plot_ly(agg, x = ~n, y = ~age_group, color = ~gender,
            colors = c("Homme" = sante_palette$info, "Femme" = sante_palette$purple),
            type = "bar", orientation = "h", textposition = "none",
            text = ~paste0(age_group, " - ", gender, " : ", n), hoverinfo = "text") %>%
      layout(barmode = "group", xaxis = list(title = "Consultations"), yaxis = list(title = ""),
             legend = list(title = list(text = "")), margin = list(t = 10)) %>%
      config(displayModeBar = FALSE)
  })

  output$plot_age_diag <- renderPlotly({
    d <- df_filtered() %>% filter(diagnosis != "Non renseigne")
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% group_by(diagnosis) %>% summarise(age_moyen = round(mean(patient_age),1), .groups="drop") %>% arrange(age_moyen)
    plot_ly(agg, x = ~age_moyen, y = ~factor(diagnosis, levels = diagnosis), type = "bar", orientation = "h",
            marker = list(color = sante_palette$secondary), textposition = "none",
            text = ~paste0(diagnosis, " : ", age_moyen, " ans"), hoverinfo = "text") %>%
      layout(xaxis = list(title = "Age moyen (ans)"), yaxis = list(title = ""),
             margin = list(t = 10, l = 150)) %>%
      config(displayModeBar = FALSE)
  })

  output$table_crosstab <- renderDT({
    d <- df_filtered()
    validate(need(nrow(d) > 0, "Aucune donnee"))
    tab <- d %>% count(region, gender) %>% pivot_wider(names_from = gender, values_from = n, values_fill = 0)
    datatable(tab, rownames = FALSE, options = list(pageLength = 10, dom = "tip"))
  })

  # ---------------------------------------------------------------- Pathologies
  output$plot_cout_diag <- renderPlotly({
    d <- df_filtered() %>% filter(diagnosis != "Non renseigne")
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% group_by(diagnosis) %>% summarise(cout = round(mean(treatment_cost),2), .groups="drop") %>% arrange(cout)
    plot_ly(agg, x = ~cout, y = ~factor(diagnosis, levels = diagnosis), type = "bar", orientation = "h",
            marker = list(color = sante_palette$secondary), textposition = "none",
            text = ~paste0(diagnosis, " : ", cout, " $"), hoverinfo = "text") %>%
      layout(xaxis = list(title = "Cout moyen"), yaxis = list(title = ""),
             margin = list(t = 10, l = 150)) %>%
      config(displayModeBar = FALSE)
  })

  output$plot_diag_categorie <- renderPlotly({
    d <- df_filtered()
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% count(diagnosis_category, name = "n") %>% mutate(pct = round(100*n/sum(n),1))
    plot_ly(agg, labels = ~diagnosis_category, values = ~n, type = "pie", hole = 0.55,
            marker = list(colors = sante_qual_palette, line = list(color = "#FFFFFF", width = 2)),
            textinfo = "label+percent", hoverinfo = "text",
            text = ~paste0(diagnosis_category, " : ", comma(n), " (", pct, "%)")) %>%
      layout(showlegend = TRUE, margin = list(t = 10), legend = list(orientation = "h", y = -0.1)) %>%
      config(displayModeBar = FALSE)
  })

  output$plot_saison_palu <- renderPlotly({
    d <- df_filtered() %>% filter(diagnosis == "Paludisme")
    validate(need(nrow(d) > 0, "Aucune donnee (paludisme) pour ces filtres"))
    agg <- d %>% count(month_num, month_label, saison, name = "n") %>% arrange(month_num)
    plot_ly(agg, x = ~month_label, y = ~n, color = ~saison,
            colors = c("Saison seche" = sante_palette$accent, "Saison des pluies" = sante_palette$primary),
            type = "bar", textposition = "none", text = ~paste0(month_label, " : ", n), hoverinfo = "text") %>%
      layout(xaxis = list(title = "", categoryorder = "array", categoryarray = agg$month_label),
             yaxis = list(title = "Consultations (paludisme)"),
             legend = list(title = list(text = "")), margin = list(t = 10)) %>%
      config(displayModeBar = FALSE)
  })

  # ---------------------------------------------------------------- Ressources & Acces
  output$plot_stockout_region <- renderPlotly({
    d <- df_filtered()
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% group_by(region) %>% summarise(taux = round(100*mean(is_stockout),1), .groups="drop") %>% arrange(taux)
    cols <- ifelse(agg$taux > mean(agg$taux), sante_palette$danger, sante_palette$secondary)
    plot_ly(agg, x = ~taux, y = ~factor(region, levels = region), type = "bar", orientation = "h",
            marker = list(color = cols), textposition = "none",
            text = ~paste0(region, " : ", taux, "%"), hoverinfo = "text") %>%
      layout(xaxis = list(title = "Taux de rupture (%)"), yaxis = list(title = ""),
             margin = list(t = 10, l = 110)) %>%
      config(displayModeBar = FALSE)
  })

  output$plot_stockout_facility <- renderPlotly({
    d <- df_filtered()
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% group_by(facility_type) %>% summarise(taux = round(100*mean(is_stockout),1), .groups="drop") %>% arrange(taux)
    plot_ly(agg, x = ~taux, y = ~factor(facility_type, levels = facility_type), type = "bar", orientation = "h",
            marker = list(color = sante_palette$info), textposition = "none",
            text = ~paste0(facility_type, " : ", taux, "%"), hoverinfo = "text") %>%
      layout(xaxis = list(title = "Taux de rupture (%)"), yaxis = list(title = ""),
             margin = list(t = 10, l = 170)) %>%
      config(displayModeBar = FALSE)
  })

  output$plot_assurance_region <- renderPlotly({
    d <- df_filtered()
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% group_by(region) %>% summarise(taux = round(100*mean(is_insured),1), .groups="drop") %>% arrange(taux)
    plot_ly(agg, x = ~taux, y = ~factor(region, levels = region), type = "bar", orientation = "h",
            marker = list(color = sante_palette$primary), textposition = "none",
            text = ~paste0(region, " : ", taux, "%"), hoverinfo = "text") %>%
      layout(xaxis = list(title = "Couverture (%)"), yaxis = list(title = ""),
             margin = list(t = 10, l = 110)) %>%
      config(displayModeBar = FALSE)
  })

  output$plot_stockout_cout <- renderPlotly({
    d <- df_filtered()
    validate(need(nrow(d) > 0, "Aucune donnee pour ces filtres"))
    agg <- d %>% arrange(is_stockout) %>% group_by(is_stockout) %>%
      summarise(cout = round(mean(treatment_cost),2), .groups="drop") %>%
      mutate(statut = if_else(is_stockout, "Rupture de stock", "Medicament disponible"))
    plot_ly(agg, x = ~factor(statut, levels = statut), y = ~cout, type = "bar", textposition = "none",
            marker = list(color = if_else(agg$is_stockout, sante_palette$danger, sante_palette$secondary)),
            text = ~paste0(statut, " : ", cout, " $"), hoverinfo = "text") %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "Cout moyen"), margin = list(t = 10)) %>%
      config(displayModeBar = FALSE)
  })

  # ---------------------------------------------------------------- Qualite des donnees
  output$table_missing_before <- renderDT({
    validate(need(!is.null(missing_before), "Rapport indisponible"))
    datatable(missing_before, rownames = FALSE, options = list(pageLength = 12, dom = "tip"))
  })

  # ---------------------------------------------------------------- Donnees
  cols_affichage <- c("patient_id","consultation_date","region","district","facility_name",
                       "patient_age","gender","diagnosis","treatment_cost","medication_available",
                       "consultation_type_fr","insurance_status")

  output$table_donnees <- renderDT({
    d <- df_filtered() %>% select(any_of(cols_affichage))
    datatable(d, rownames = FALSE, filter = "top",
              options = list(pageLength = 15, scrollX = TRUE, dom = "ltip"))
  })

  output$dl_csv <- downloadHandler(
    filename = function() paste0("consultations_filtrees_", Sys.Date(), ".csv"),
    content = function(file) write_csv(df_filtered(), file)
  )

  # Les value boxes (renderUI) vivent dans des grilles bslib "fill" dont la
  # hauteur peut etre 0 le temps du tout premier layout : sans ce garde-fou,
  # Shiny les considere "caches" (suspendWhenHidden par defaut) et ne les
  # calcule jamais tant qu'un evenement de visibilite ne le redeclenche pas.
  kpi_outputs <- c("kpi_total","kpi_patients","kpi_cout","kpi_stockout","kpi_assurance",
                    "kpi_age_moyen","kpi_pct_femmes","kpi_recurrents",
                    "kpi_lignes_brutes","kpi_doublons","kpi_lignes_finales","kpi_pct_impute")
  for (nm in kpi_outputs) outputOptions(output, nm, suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
