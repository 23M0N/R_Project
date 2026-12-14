# =============================================================================
# global.R - Configuration globale de l'application Shiny
# Projet : impact des heures d'étude sur les résultats des étudiants
# =============================================================================
# Ce fichier est chargé automatiquement par Shiny avant ui.R et server.R.
# Il charge les dépendances, la configuration MySQL et les scripts métier du
# dossier R/. Aucune donnée simulée ni fonction bouchon n'est définie ici.
# =============================================================================

# --- 1. Packages requis ------------------------------------------------------

packages_requis <- c(
  "shiny", "bslib", "DBI", "RMariaDB", "dplyr", "tidyr", "ggplot2",
  "plotly", "DT", "rstatix", "broom", "rmarkdown", "base64enc"
)

packages_absents <- packages_requis[
  !vapply(packages_requis, requireNamespace, logical(1), quietly = TRUE)
]

if (length(packages_absents) > 0) {
  stop(
    "Packages R manquants : ",
    paste(packages_absents, collapse = ", "),
    ".\nInstallez-les avec : install.packages(c(",
    paste(sprintf('"%s"', packages_absents), collapse = ", "),
    "))",
    call. = FALSE
  )
}

invisible(lapply(packages_requis, function(pkg) {
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}))

# --- 2. Configuration de la base de données MySQL ---------------------------
# Les valeurs proviennent exclusivement du fichier .Renviron (non versionné)
# ou de l'environnement d'exécution. Aucune valeur de repli n'est codée en dur :
# une configuration incomplète est signalée explicitement au moment de la
# connexion par R/01_collecte_fusion.R.

db_config <- list(
  host     = Sys.getenv("DB_HOST"),
  port     = Sys.getenv("DB_PORT"),
  dbname   = Sys.getenv("DB_NAME"),
  user     = Sys.getenv("DB_USER"),
  password = Sys.getenv("DB_PASSWORD")
)

# --- 3. Chargement sécurisé des scripts métier ------------------------------
# Chaque script est sourcé uniquement s'il existe et n'est pas vide.

scripts_metier <- file.path(
  "R",
  c(
    "01_collecte_fusion.R",
    "02_preparation.R",
    "03_descriptif.R",
    "04_inference.R",
    "05_export_rapport.R"
  )
)

for (script in scripts_metier) {
  if (!file.exists(script)) {
    next
  }

  taille <- file.info(script)$size

  if (!isTRUE(taille > 0)) {
    next
  }

  tryCatch(
    source(script, encoding = "UTF-8", local = FALSE),
    error = function(e) {
      warning(
        sprintf(
          "Impossible de charger le script %s : %s",
          script, conditionMessage(e)
        ),
        call. = FALSE
      )
    }
  )
}
