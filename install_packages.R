options(repos = c(CRAN = "https://cloud.r-project.org"))

pkgs <- c(
  "tidyverse",   # dplyr, tidyr, readr, stringr, lubridate, ggplot2, purrr
  "janitor",     # nettoyage noms de colonnes, doublons
  "shiny",
  "bslib",       # thème moderne pour shiny
  "bsicons",
  "shinyWidgets",
  "DT",
  "plotly",
  "scales",
  "rmarkdown",
  "knitr",
  "reactable",
  "htmltools"
)

to_install <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(to_install) > 0) {
  install.packages(to_install, dependencies = TRUE)
} else {
  message("Tous les packages sont deja installes.")
}

cat("=== VERIFICATION ===\n")
for (p in pkgs) {
  ok <- requireNamespace(p, quietly = TRUE)
  cat(sprintf("%-15s %s\n", p, ifelse(ok, "OK", "MANQUANT")))
}
