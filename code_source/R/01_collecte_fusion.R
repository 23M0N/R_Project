# =============================================================================
# 01_collecte_fusion.R - Collecte MySQL et fusion avec le CSV de suivi
# Projet : impact des heures d'étude sur les résultats des étudiants - Groupe 13
# =============================================================================
# Ce module expose une seule fonction utilisée par server.R :
#   charger_et_fusionner(db_config, chemin_csv)
#
# Contrat de retour :
#   list(
#     data    = <data.frame fusionné>,
#     merged  = <idem, alias>,
#     sql_raw = <table MySQL brute>,
#     csv_raw = <table CSV brute>,
#     mode    = "MySQL connecté" | "Mode démo (MySQL indisponible)"
#   )
#
# Le fichier n'exécute aucun code au chargement (pas de file.choose(), pas de
# connexion automatique) afin de rester compatible avec global.R / Shiny.
# =============================================================================

# --- Helpers internes --------------------------------------------------------

#' Cherche le premier fichier existant parmi plusieurs chemins candidats.
trouver_fichier <- function(candidats) {
  for (candidat in candidats) {
    if (!is.null(candidat) && length(candidat) == 1 && !is.na(candidat) &&
        nzchar(candidat) && file.exists(candidat)) {
      return(normalizePath(candidat, winslash = "/", mustWork = TRUE))
    }
  }
  NULL
}

#' Détecte le séparateur CSV (, ; ou tabulation) à partir des premières lignes.
detecter_separateur <- function(lignes) {
  candidats <- c(",", ";", "\t")
  scores <- vapply(candidats, function(sep) {
    lignes_test <- utils::head(lignes, 10)
    if (length(lignes_test) == 0) return(0)
    champs <- tryCatch(
      utils::count.fields(
        textConnection(lignes_test),
        sep = sep,
        quote = "\"",
        comment.char = ""
      ),
      error = function(e) rep(NA_real_, length(lignes_test))
    )
    champs <- champs[!is.na(champs)]
    if (length(champs) == 0) return(0)
    stats::median(champs)
  }, numeric(1))
  candidats[which.max(scores)]
}

#' Lit un CSV de suivi de façon robuste (séparateur, encodage, BOM, noms).
lire_csv_suivi <- function(chemin) {
  if (is.null(chemin) || !file.exists(chemin)) {
    stop("Fichier CSV introuvable : ", chemin, call. = FALSE)
  }

  lignes <- tryCatch(
    readLines(chemin, n = 20, warn = FALSE, encoding = "UTF-8"),
    error = function(e) character(0)
  )
  separateur <- if (length(lignes) > 0) detecter_separateur(lignes) else ","

  encodages <- c("UTF-8-BOM", "UTF-8", "latin1")
  derniere_erreur <- NULL
  donnees <- NULL

  for (encodage in encodages) {
    tentative <- tryCatch(
      utils::read.csv(
        chemin,
        sep = separateur,
        header = TRUE,
        stringsAsFactors = FALSE,
        check.names = FALSE,
        fileEncoding = encodage,
        strip.white = TRUE,
        na.strings = c("", "NA", "N/A", "null", "NULL", "NaN")
      ),
      error = function(e) {
        derniere_erreur <<- e
        NULL
      }
    )

    if (!is.null(tentative) && ncol(tentative) > 0) {
      donnees <- tentative
      break
    }
  }

  if (is.null(donnees)) {
    stop(
      "Lecture impossible du fichier CSV",
      if (!is.null(derniere_erreur)) paste0(" : ", conditionMessage(derniere_erreur)) else ".",
      call. = FALSE
    )
  }

  # Nettoie le BOM et les espaces éventuels dans les noms de colonnes.
  noms <- trimws(names(donnees))
  noms[1] <- sub("^\uFEFF", "", noms[1])
  noms <- gsub("\u00A0", " ", noms)

  # Rend la clé de jointure insensible à la casse du nom de colonne.
  idx_cle <- which(tolower(noms) == "id_etudiant")
  if (length(idx_cle) > 0) noms[idx_cle[1]] <- "id_etudiant"
  names(donnees) <- noms

  if (!"id_etudiant" %in% names(donnees)) {
    stop(
      "Le fichier CSV doit contenir la colonne 'id_etudiant'.",
      call. = FALSE
    )
  }

  donnees
}

#' Tente de récupérer la table etudiants depuis MySQL.
lire_table_mysql <- function(db_config) {
  if (!requireNamespace("DBI", quietly = TRUE) ||
      !requireNamespace("RMariaDB", quietly = TRUE)) {
    stop("Packages DBI / RMariaDB indisponibles.", call. = FALSE)
  }
  if (is.null(db_config) || !is.list(db_config)) {
    stop("Configuration MySQL absente.", call. = FALSE)
  }

  connexion <- DBI::dbConnect(
    RMariaDB::MariaDB(),
    host     = db_config$host %||% "127.0.0.1",
    port     = as.integer(db_config$port %||% 3306),
    dbname   = db_config$dbname %||% "projet_r_etude",
    user     = db_config$user %||% "root",
    password = db_config$password %||% ""
  )
  on.exit(try(DBI::dbDisconnect(connexion), silent = TRUE), add = TRUE)

  DBI::dbGetQuery(connexion, "SELECT * FROM etudiants")
}

#' Charge le jeu MySQL de secours (snapshot local) si la base est indisponible.
lire_snapshot_mysql <- function() {
  chemin <- trouver_fichier(c(
    "../data/etudiants_mysql.csv",
    "data/etudiants_mysql.csv",
    file.path("..", "data", "etudiants_mysql.csv"),
    "etudiants_mysql.csv"
  ))
  if (is.null(chemin)) {
    stop(
      "MySQL est indisponible et aucun snapshot local 'data/etudiants_mysql.csv' ",
      "n'a été trouvé.",
      call. = FALSE
    )
  }
  lire_csv_suivi(chemin)
}

#' Normalise la clé de jointure pour éviter les échecs de correspondance.
normaliser_cle <- function(x) {
  toupper(trimws(as.character(x)))
}

# Petit opérateur nul-coalescent local (évite une dépendance supplémentaire).
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) y else x
}

# --- Fonction principale -----------------------------------------------------

#' Charge la table MySQL fixe, lit le CSV choisi et réalise l'inner_join.
#'
#' @param db_config Liste de configuration MySQL (host, port, dbname, user,
#'   password) fournie par global.R.
#' @param chemin_csv Chemin du CSV de suivi importé par l'utilisateur, ou NULL
#'   pour utiliser le fichier par défaut du projet.
#' @return Liste `data`, `merged`, `sql_raw`, `csv_raw`, `mode`.
charger_et_fusionner <- function(db_config = NULL, chemin_csv = NULL) {
  # 1. Résolution du CSV de suivi (import utilisateur ou fichier par défaut).
  if (is.null(chemin_csv) || !nzchar(chemin_csv)) {
    chemin_csv <- trouver_fichier(c(
      "../database/suivi_scolarite.csv",
      "database/suivi_scolarite.csv",
      "../data/suivi_scolarite.csv",
      "data/suivi_scolarite.csv",
      "suivi_scolarite.csv"
    ))
    if (is.null(chemin_csv)) {
      stop(
        "Aucun fichier CSV de suivi n'est disponible. Importez un fichier ",
        "ou placez 'suivi_scolarite.csv' dans database/.",
        call. = FALSE
      )
    }
  } else if (!file.exists(chemin_csv)) {
    # Si le chemin fourni n'existe plus, tente les emplacements connus.
    chemin_repli <- trouver_fichier(c(
      chemin_csv,
      file.path("..", "database", basename(chemin_csv)),
      file.path("..", "data", basename(chemin_csv)),
      file.path("data", basename(chemin_csv))
    ))
    if (is.null(chemin_repli)) {
      stop("Fichier CSV introuvable : ", chemin_csv, call. = FALSE)
    }
    chemin_csv <- chemin_repli
  }

  # 2. Table MySQL fixe. En cas d'indisponibilité, bascule sur le snapshot
  #    local documenté dans data/ (l'application reste utilisable en démo).
  mode <- "MySQL connecté"
  donnees_mysql <- tryCatch(
    lire_table_mysql(db_config),
    error = function(e) {
      mode <<- "Mode démo (MySQL indisponible)"
      lire_snapshot_mysql()
    }
  )

  # 3. Lecture du CSV sélectionné.
  donnees_csv <- lire_csv_suivi(chemin_csv)

  if (!"id_etudiant" %in% names(donnees_mysql)) {
    stop("La table MySQL 'etudiants' ne contient pas la colonne 'id_etudiant'.", call. = FALSE)
  }

  # 4. Contrôles de qualité sur la clé avant fusion.
  donnees_mysql$id_etudiant <- normaliser_cle(donnees_mysql$id_etudiant)
  donnees_csv$id_etudiant <- normaliser_cle(donnees_csv$id_etudiant)

  if (anyDuplicated(donnees_mysql$id_etudiant)) {
    stop("Des doublons ont été détectés sur 'id_etudiant' dans la table MySQL.", call. = FALSE)
  }
  if (anyDuplicated(donnees_csv$id_etudiant)) {
    stop("Des doublons ont été détectés sur 'id_etudiant' dans le fichier CSV.", call. = FALSE)
  }

  # 5. Fusion relationnelle (inner_join) sur la clé étudiante.
  donnees_fusionnees <- dplyr::inner_join(
    donnees_mysql,
    donnees_csv,
    by = "id_etudiant"
  )

  if (nrow(donnees_fusionnees) == 0) {
    stop(
      "Aucun identifiant commun entre la base MySQL et le fichier CSV importé. ",
      "Vérifiez la colonne 'id_etudiant'.",
      call. = FALSE
    )
  }

  list(
    data    = donnees_fusionnees,
    merged  = donnees_fusionnees,
    sql_raw = donnees_mysql,
    csv_raw = donnees_csv,
    mode    = mode
  )
}
