# Analyse de données avec R — Santé Cameroun

[![R](https://img.shields.io/badge/R-%E2%89%A5%204.3-276DC3?logo=r&logoColor=white)](https://www.r-project.org/)
[![Shiny](https://img.shields.io/badge/Shiny-dashboard-blue?logo=rstudio&logoColor=white)](https://shiny.posit.co/)

De la donnée brute au dashboard final : analyse complète des consultations
dans les centres de santé du Cameroun, dans le cadre d'une collaboration
simulée avec un ministère de la santé.

Le dataset source contient volontairement des problèmes de qualité
représentatifs d'une collecte de terrain réelle (valeurs manquantes,
doublons — parfois masqués par des incohérences de saisie —, fautes de
frappe, catégories incohérentes, dates dans deux formats, valeurs
aberrantes). Ce projet suit le workflow complet d'un data analyst :

```
Import -> Exploration -> Data cleaning -> Transformation -> Analyse business
   -> Visualisation -> Statistiques descriptives -> Dashboard -> Reporting
   -> Recommandations
```

## Aperçu du dashboard

| Vue d'ensemble | Démographie |
|---|---|
| ![Vue d'ensemble](docs/dashboard_apercu.png) | ![Démographie](docs/dashboard_demographie.png) |

| Pathologies | Ressources & Accès |
|---|---|
| ![Pathologies](docs/dashboard_pathologies.png) | ![Ressources & Accès](docs/dashboard_ressources.png) |

| Qualité des données | Données |
|---|---|
| ![Qualité des données](docs/dashboard_qualite.png) | ![Données](docs/dashboard_donnees.png) |

Un panneau de filtres (période, région, pathologie, type de consultation,
statut d'assurance, genre) s'applique à l'ensemble des 7 onglets.

## Résultats clés

Chiffres calculés par le pipeline (`R/05_analyse_business.R`,
`output/tables/business_kpis.rds`) sur les 10 004 consultations
retenues après nettoyage.

- **10 300 → 10 004 lignes fiables** : 232 doublons stricts supprimés,
  puis 64 doublons supplémentaires révélés après standardisation des
  catégories (fautes de frappe, valeurs incohérentes) — soit **296
  doublons** au total et **6,0 %** de valeurs imputées ou réalignées
  au global.
- **Anémie, malnutrition et infections respiratoires** dominent les
  motifs de consultation au niveau national, mais le classement se
  redistribue fortement par région (ex. le paludisme est le 1er motif
  à l'Est avec 13,9 % des consultations, contre 9,4 % dans le
  Sud-Ouest).
- **18,0 % des consultations** sont touchées par une rupture de stock
  de médicaments, avec un écart nord-régional marqué : **20,1 %** à
  l'Est contre **15,3 %** dans le Nord-Ouest.
- Le **diabète** (29,72 $) et la **tuberculose** (27,98 $) sont les
  pathologies les plus coûteuses à traiter, contre 8,08 $ pour une
  diarrhée — un rapport de près de 1 à 4.
- **33,4 % de couverture d'assurance** seulement, avec un léger
  gradient par âge (34,9 % pour les 45-64 ans, 29,7 % pour les 65 ans
  et plus, la tranche la plus vulnérable).
- La rupture de stock n'a **pas d'effet visible sur le coût facturé**
  au patient (17,43 $ en rupture vs 17,38 $ sans rupture) : le surcoût
  de la pénurie est probablement supporté ailleurs dans le parcours de
  soins (temps, déplacement, perte de suivi), pas sur la facture.
- Le paludisme suit une **saisonnalité nette**, avec un pic en
  novembre (101 cas) pendant la saison des pluies contre un plancher
  en août (76 cas).

Le détail des 10 questions métier (tables `output/tables/q1_*.csv` à
`q10_*.csv`) et les recommandations associées sont documentés dans le
rapport final (`report/rapport_final.html`).

## Structure du projet

```
.
├── data/
│   ├── sante_cameroun_raw.csv        # Dataset source (brut, "sale")
│   ├── interim/                      # Donnees importees, non nettoyees
│   └── clean/                        # Donnees nettoyees + enrichies (CSV + RDS)
├── R/
│   ├── 00_theme.R                    # Charte graphique (palette + theme ggplot2)
│   ├── 01_import.R                   # Etape 1 : import
│   ├── 02_exploration.R              # Etape 2 : exploration (EDA)
│   ├── 03_cleaning.R                 # Etape 3 : nettoyage des donnees
│   ├── 04_transformation.R           # Etape 4 : creation de variables
│   ├── 05_analyse_business.R         # Etape 5 : 10 questions metier
│   ├── 06_visualisation.R            # Etape 6 : graphiques ggplot2
│   └── 07_stats_descriptives.R       # Etape 7 : statistiques descriptives
├── shiny_app/                        # Etape 8 : dashboard interactif (deployable seul)
│   ├── app.R
│   ├── manifest.json                 # Genere par rsconnect, pour Posit Cloud/Connect
│   ├── www/custom.css                # Charte graphique du dashboard
│   ├── data/, R/, output/            # Copie autonome des donnees necessaires au deploiement
├── report/
│   ├── rapport_final.Rmd             # Etape 9-10 : reporting + recommandations
│   ├── report.css
│   └── rapport_final.html            # Rapport genere (voir ci-dessous)
├── docs/                              # Captures d'ecran utilisees dans ce README
├── output/                           # Sorties du pipeline (tables, figures, journaux)
├── run_pipeline.R                    # Lance les etapes 1 a 7 en une commande
└── install_packages.R                # Installe les packages R necessaires
```

## Prérequis

- **R** ≥ 4.3 (testé avec R 4.6.1)
- **Pandoc** ≥ 1.12.3 pour générer le rapport R Markdown (inclus avec RStudio ;
  sinon télécharger sur [pandoc.org](https://pandoc.org/installing.html))
- Packages R : voir `install_packages.R`

## Installation

```r
# Depuis la racine du projet
source("install_packages.R")
```

## Exécution

### 1. Lancer le pipeline d'analyse complet

```bash
Rscript run_pipeline.R
```

Cela exécute dans l'ordre l'import, l'exploration, le nettoyage, la
transformation, l'analyse business, la visualisation et les statistiques
descriptives. Toutes les sorties sont écrites dans `data/clean/` et
`output/`.

### 2. Lancer le dashboard interactif

```r
shiny::runApp("shiny_app")
```

Ou, sous Windows, double-cliquer sur `LANCER_LE_DASHBOARD.bat`.

Le dashboard recharge automatiquement le pipeline si les données nettoyées
n'existent pas encore (`data/clean/consultations_final.rds`).

### 3. Générer le rapport final

```r
rmarkdown::render("report/rapport_final.Rmd")
```

Le rapport R Markdown ré-exécute lui-même le pipeline (import → analyse
business → statistiques) pour rester toujours synchronisé avec le code :
aucun chiffre n'y est recopié à la main.

## Dashboard : contenu

- **Vue d'ensemble** : indicateurs clés, évolution mensuelle, top pathologies,
  charge de morbidité par région, répartition par type de consultation.
- **Démographie** : pyramide âge/genre, âge moyen par pathologie.
- **Pathologies** : fréquence, coût, catégories (transmissible / chronique /
  nutritionnel), saisonnalité du paludisme.
- **Ressources & Accès** : taux de rupture de médicaments, couverture
  d'assurance, impact de la rupture sur le coût.
- **Qualité des données** : transparence complète sur le nettoyage effectué.
- **Données** : table détaillée filtrable, export CSV.
- **À propos** : méthodologie et recommandations.

Un panneau de filtres (période, région, pathologie, type de consultation,
statut d'assurance, genre) s'applique à l'ensemble du dashboard.

## Déploiement sur Posit Cloud / Posit Connect

`shiny_app/` est un dossier **autonome** : il embarque sa propre copie de
`data/`, `R/` et `output/` en plus de `app.R`, afin de pouvoir être publié
seul, sans dépendre du reste du dépôt.

- **Posit Cloud / Posit Connect Cloud (déploiement Git-backed)** : dans les
  réglages de la publication, pointer le **répertoire de l'application**
  (« Primary Directory ») sur `shiny_app`. `shiny_app/manifest.json` (généré
  via `rsconnect::writeManifest()`) décrit le point d'entrée (`app.R`), les
  fichiers à embarquer et les 84 dépendances R détectées : le déploiement se
  fait alors directement depuis GitHub, sans ouvrir RStudio.
- **Depuis RStudio / Posit Workbench** : bouton **Publish** en ouvrant
  `shiny_app/app.R`, ou :

  ```r
  rsconnect::deployApp("shiny_app")
  ```

- **Régénérer le manifest** après une mise à jour des données ou du pipeline
  (`run_pipeline.R` modifie `data/clean/` et `output/`, mais pas leur copie
  dans `shiny_app/`) :

  ```r
  file.copy("data/clean/consultations_final.rds", "shiny_app/data/clean/consultations_final.rds", overwrite = TRUE)
  file.copy("data/sante_cameroun_raw.csv", "shiny_app/data/sante_cameroun_raw.csv", overwrite = TRUE)
  file.copy(c("output/02_valeurs_manquantes.csv", "output/03_journal_nettoyage.txt"), "shiny_app/output/", overwrite = TRUE)
  rsconnect::writeManifest("shiny_app")
  ```

## Notes techniques

- Les graphiques interactifs du dashboard sont construits directement avec
  `plotly::plot_ly()` (et non via `ggplotly()`) : la combinaison
  `ggplot2` 4.x / `plotly` 4.12 provoque une erreur cliente sur les
  graphiques à axes lors de la conversion. Les exports statiques
  (`output/figures/`, utilisés dans le rapport) restent en `ggplot2` avec
  la charte graphique dédiée.
- `page_navbar(fillable = FALSE)` : chaque onglet contient plusieurs
  rangées de graphiques qui dépassent la hauteur d'un écran ; le mode
  `fillable = TRUE` de bslib comprime alors les premières rangées à une
  hauteur quasi nulle, ce qui casse le rendu des graphiques à axes.
- `shiny_app/` conserve une copie locale de `data/`, `R/` et `output/` pour
  rester déployable de façon autonome (voir *Déploiement*) : en local,
  `proj_path()` dans `app.R` continue de privilégier la racine du projet
  (`../data`, etc.), la copie n'est utilisée que lorsque l'app tourne seule
  sur un serveur sans dossier parent.
