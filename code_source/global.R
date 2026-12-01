# =============================================================================
# global.R - Configuration globale de l'application Shiny
# Projet : impact des heures d'étude sur les résultats des étudiants
# =============================================================================
# Ce fichier est chargé automatiquement par Shiny avant ui.R et server.R.
# Il charge les dépendances, la configuration MySQL, les scripts métier du
# dossier R/ et fournit un jeu de données simulé tant que les fonctions
# métier ne sont pas encore implémentées.
# =============================================================================

# --- 1. Packages requis ------------------------------------------------------

packages_requis <- c(
  "shiny", "bslib", "DBI", "RMariaDB", "dplyr", "tidyr", "ggplot2",
  "plotly", "DT", "rstatix", "broom", "rmarkdown"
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
# Les valeurs proviennent du fichier .Renviron (non versionné).

db_config <- list(
  host     = Sys.getenv("DB_HOST", unset = "127.0.0.1"),
  port     = as.integer(Sys.getenv("DB_PORT", unset = "3306")),
  dbname   = Sys.getenv("DB_NAME", unset = "projet_r_etude"),
  user     = Sys.getenv("DB_USER", unset = "root"),
  password = Sys.getenv("DB_PASSWORD", unset = "")
)

# --- 3. Chargement sécurisé des scripts métier ------------------------------
# Seuls les scripts R/01_*.R à R/05_*.R non vides sont sourcés.

if (dir.exists("R")) {
  scripts_metier <- sort(
    list.files(
      path = "R",
      pattern = "^0[1-5]_.*\\.R$",
      full.names = TRUE
    )
  )

  for (script in scripts_metier) {
    taille <- file.info(script)$size

    if (isTRUE(taille > 0)) {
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
  }
}

# --- 4. Simulation temporaire (mock) ----------------------------------------
# Tant que les fonctions métier n'existent pas, des versions simulées sont
# définies automatiquement. Dès qu'un script de R/ fournit la vraie fonction,
# la version simulée correspondante n'est plus créée.

fonctions_metier <- c(
  "charger_et_fusionner",
  "preparer_donnees",
  "calculer_indicateurs",
  "generer_graphique_descriptif",
  "executer_inference"
)

fonctions_manquantes <- fonctions_metier[
  !vapply(fonctions_metier, exists, logical(1), mode = "function", inherits = TRUE)
]

utiliser_donnees_simulees <- length(fonctions_manquantes) > 0

# Ajoute les variables dérivées attendues par l'application.
mock_ajouter_variables_derivees <- function(donnees) {
  donnees$niveau_etude_hebdo <- as.character(
    cut(
      donnees$heures_etude,
      breaks = c(-Inf, 8, 15, Inf),
      labels = c("Faible", "Moyen", "Élevé"),
      right = FALSE
    )
  )

  donnees$assiduite <- as.character(
    cut(
      donnees$taux_presence,
      breaks = c(-Inf, 70, 85, Inf),
      labels = c("Faible", "Moyenne", "Élevée"),
      right = FALSE
    )
  )

  donnees[
    ,
    c(
      "id_etudiant", "filiere", "genre", "boursier",
      "heures_etude", "taux_presence", "note_moyenne", "resultat",
      "niveau_etude_hebdo", "assiduite"
    )
  ]
}

# Génère 250 étudiants cohérents avec la problématique :
# plus un étudiant travaille et assiste aux cours, meilleure est sa note.
mock_simuler_etudiants <- function(n = 250, seed = 2027) {
  set.seed(seed)

  filiere <- sample(
    c("Génie Informatique", "Génie Industriel"),
    size = n, replace = TRUE, prob = c(0.55, 0.45)
  )
  genre <- sample(
    c("Homme", "Femme"),
    size = n, replace = TRUE, prob = c(0.62, 0.38)
  )
  boursier <- sample(
    c("Oui", "Non"),
    size = n, replace = TRUE, prob = c(0.35, 0.65)
  )

  heures_etude <- round(
    pmin(pmax(stats::rnorm(n, mean = 12.5, sd = 4.5), 1), 30),
    digits = 1
  )

  taux_presence <- round(
    pmin(pmax(50 + 2.4 * heures_etude + stats::rnorm(n, 0, 8), 40), 100),
    digits = 1
  )

  note_moyenne <- round(
    pmin(
      pmax(
        0.5 + 0.35 * heures_etude + 0.08 * taux_presence +
          stats::rnorm(n, 0, 1.8),
        0
      ),
      20
    ),
    digits = 2
  )

  resultat <- ifelse(note_moyenne >= 10, "Admis", "Ajourné")

  donnees <- data.frame(
    id_etudiant   = sprintf("ETU%03d", seq_len(n)),
    filiere       = filiere,
    genre         = genre,
    boursier      = boursier,
    heures_etude  = heures_etude,
    taux_presence = taux_presence,
    note_moyenne  = note_moyenne,
    resultat      = resultat,
    stringsAsFactors = FALSE
  )

  mock_ajouter_variables_derivees(donnees)
}

# --- 4.1. Collecte / fusion -------------------------------------------------

if (!exists("charger_et_fusionner", mode = "function", inherits = TRUE)) {
  charger_et_fusionner <- function(config = db_config, ...) {
    message(
      "[Simulation] Jeu de données simulé utilisé : ",
      nrow(mock_simuler_etudiants()), " étudiants."
    )
    mock_simuler_etudiants()
  }
}

# --- 4.2. Préparation des données -------------------------------------------

if (!exists("preparer_donnees", mode = "function", inherits = TRUE)) {
  preparer_donnees <- function(donnees, ...) {
    colonnes_requises <- c(
      "id_etudiant", "filiere", "genre", "boursier",
      "heures_etude", "taux_presence", "note_moyenne", "resultat"
    )

    colonnes_absentes <- setdiff(colonnes_requises, names(donnees))

    if (length(colonnes_absentes) > 0) {
      stop(
        "Colonnes manquantes dans le jeu de données : ",
        paste(colonnes_absentes, collapse = ", "),
        call. = FALSE
      )
    }

    donnees <- as.data.frame(donnees, stringsAsFactors = FALSE)

    donnees$heures_etude  <- as.numeric(donnees$heures_etude)
    donnees$taux_presence <- as.numeric(donnees$taux_presence)
    donnees$note_moyenne  <- as.numeric(donnees$note_moyenne)
    donnees$resultat      <- as.character(donnees$resultat)

    mock_ajouter_variables_derivees(donnees)
  }
}

# --- 4.3. Indicateurs descriptifs -------------------------------------------

if (!exists("calculer_indicateurs", mode = "function", inherits = TRUE)) {
  calculer_indicateurs <- function(donnees, ...) {
    donnees <- preparer_donnees(donnees)

    correlation <- suppressWarnings(
      stats::cor(
        donnees$heures_etude,
        donnees$note_moyenne,
        use = "complete.obs"
      )
    )

    par_filiere <- donnees %>%
      dplyr::group_by(filiere) %>%
      dplyr::summarise(
        n = dplyr::n(),
        heures_etude_moyennes = mean(heures_etude, na.rm = TRUE),
        taux_presence_moyen = mean(taux_presence, na.rm = TRUE),
        note_moyenne = mean(note_moyenne, na.rm = TRUE),
        taux_reussite = mean(resultat == "Admis", na.rm = TRUE),
        .groups = "drop"
      )

    par_niveau_etude <- donnees %>%
      dplyr::group_by(niveau_etude_hebdo) %>%
      dplyr::summarise(
        n = dplyr::n(),
        note_moyenne = mean(note_moyenne, na.rm = TRUE),
        taux_reussite = mean(resultat == "Admis", na.rm = TRUE),
        .groups = "drop"
      )

    list(
      n_etudiants = nrow(donnees),
      heures_etude_moyennes = mean(donnees$heures_etude, na.rm = TRUE),
      taux_presence_moyen = mean(donnees$taux_presence, na.rm = TRUE),
      note_moyenne_globale = mean(donnees$note_moyenne, na.rm = TRUE),
      taux_reussite = mean(donnees$resultat == "Admis", na.rm = TRUE),
      correlation_heures_note = correlation,
      par_filiere = par_filiere,
      par_niveau_etude = par_niveau_etude
    )
  }
}

# --- 4.4. Graphique descriptif ----------------------------------------------

if (!exists("generer_graphique_descriptif", mode = "function", inherits = TRUE)) {
  generer_graphique_descriptif <- function(donnees, ...) {
    donnees <- preparer_donnees(donnees)

    ggplot2::ggplot(
      donnees,
      ggplot2::aes(
        x = heures_etude,
        y = note_moyenne,
        color = resultat
      )
    ) +
      ggplot2::geom_point(alpha = 0.65, size = 2) +
      ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#2c3e50") +
      ggplot2::geom_hline(
        yintercept = 10, linetype = "dashed", color = "grey40"
      ) +
      ggplot2::scale_color_manual(
        values = c("Admis" = "#2e7d32", "Ajourné" = "#c62828")
      ) +
      ggplot2::labs(
        title = "Impact des heures d'étude sur la note moyenne",
        x = "Heures d'étude par semaine",
        y = "Note moyenne (/20)",
        color = "Résultat"
      ) +
      ggplot2::theme_minimal(base_size = 13)
  }
}

# --- 4.5. Inférence statistique ---------------------------------------------

if (!exists("executer_inference", mode = "function", inherits = TRUE)) {
  executer_inference <- function(donnees, ...) {
    donnees <- preparer_donnees(donnees)

    resultats <- list(methode = "Données simulées (mock)")

    resultats$correlation <- tryCatch(
      broom::tidy(
        stats::cor.test(
          donnees$heures_etude,
          donnees$note_moyenne,
          method = "pearson"
        )
      ),
      error = function(e) NULL
    )

    donnees_test <- donnees
    donnees_test$resultat <- factor(
      donnees_test$resultat,
      levels = c("Admis", "Ajourné")
    )

    resultats$comparaison_groupes <- tryCatch(
      rstatix::t_test(
        donnees_test,
        heures_etude ~ resultat,
        var.equal = FALSE
      ),
      error = function(e) NULL
    )

    resultats$taille_effet <- tryCatch(
      rstatix::cohens_d(donnees_test, heures_etude ~ resultat),
      error = function(e) NULL
    )

    resultats$regression <- tryCatch(
      broom::tidy(
        stats::lm(
          note_moyenne ~ heures_etude + taux_presence,
          data = donnees
        )
      ),
      error = function(e) NULL
    )

    resultats
  }
}
