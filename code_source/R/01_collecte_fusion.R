# =============================================================================
# 01_collecte_fusion.R - Collecte MySQL et fusion avec le CSV de mesures
# Projet : impact des heures d'étude sur les résultats des étudiants - Groupe 13
# =============================================================================
# Ce module expose une fonction utilisée par server.R :
#   charger_et_fusionner(db_config, chemin_csv)
#
# Contrat de retour :
#   list(
#     data    = <data.frame fusionné> ou NULL en attente du CSV,
#     merged  = <idem, alias>,
#     sql_raw = <table MySQL brute des profils>,
#     csv_raw = <table CSV brute des mesures> ou NULL,
#     mode    = "MySQL connecté" | "MySQL connecté — CSV complet importé",
#     statut  = "ok" | "attente_csv" | "csv_complet",
#     message = <message d'attente éventuel>
#   )
#
# La connexion MySQL est stricte : aucun jeu de démonstration, aucune copie
# locale et aucun fichier CSV de démonstration n'est utilisé en repli. Si la
# connexion échoue, la fonction s'arrête avec un message explicite.
#
# Le fichier n'exécute aucun code au chargement (pas de file.choose(), pas de
# connexion automatique) afin de rester compatible avec global.R / Shiny.
# =============================================================================

# --- Helpers internes --------------------------------------------------------

# Colonnes attendues de part et d'autre de la fusion.
colonnes_profil <- c("filiere", "genre", "boursier")
colonnes_mesure <- c("heures_etude", "taux_presence", "note_moyenne", "resultat")

#' Lit la configuration MySQL exclusivement depuis les variables d'environnement.
#' Aucun hôte, port, base ou utilisateur n'est codé en dur dans le code source.
config_mysql_depuis_env <- function() {
  list(
    host     = Sys.getenv("DB_HOST"),
    port     = Sys.getenv("DB_PORT"),
    dbname   = Sys.getenv("DB_NAME"),
    user     = Sys.getenv("DB_USER"),
    password = Sys.getenv("DB_PASSWORD")
  )
}

#' Vérifie que la configuration MySQL est complète avant toute connexion.
verifier_config_mysql <- function(db_config) {
  if (is.null(db_config) || !is.list(db_config)) {
    db_config <- config_mysql_depuis_env()
  }

  champs_requis <- c(
    host   = "DB_HOST",
    port   = "DB_PORT",
    dbname = "DB_NAME",
    user   = "DB_USER"
  )

  valeurs <- vapply(names(champs_requis), function(champ) {
    valeur <- db_config[[champ]]
    if (is.null(valeur) || length(valeur) == 0) "" else trimws(as.character(valeur)[1])
  }, character(1))

  manquants <- unname(champs_requis[!nzchar(valeurs)])
  if (length(manquants) > 0) {
    stop(
      "Configuration MySQL incomplète. Renseignez ",
      paste(manquants, collapse = ", "),
      " dans le fichier .Renviron (ou dans l'environnement de l'application), ",
      "puis redémarrez la session R.",
      call. = FALSE
    )
  }

  port <- suppressWarnings(as.integer(valeurs[["port"]]))
  if (is.na(port) || port < 1L || port > 65535L) {
    stop(
      "Configuration MySQL invalide : DB_PORT doit être un entier entre 1 et 65535.",
      call. = FALSE
    )
  }

  list(
    host     = valeurs[["host"]],
    port     = port,
    dbname   = valeurs[["dbname"]],
    user     = valeurs[["user"]],
    password = {
      mot_de_passe <- db_config[["password"]]
      if (is.null(mot_de_passe) || length(mot_de_passe) == 0) {
        ""
      } else {
        as.character(mot_de_passe)[1]
      }
    }
  )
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

#' Lit un CSV de mesures de façon robuste (séparateur, encodage, BOM, noms).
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

#' Récupère la table etudiants depuis MySQL.
#'
#' La configuration est validée puis utilisée telle quelle : aucune valeur de
#' repli locale n'est appliquée silencieusement.
lire_table_mysql <- function(db_config = NULL) {
  if (!requireNamespace("DBI", quietly = TRUE) ||
      !requireNamespace("RMariaDB", quietly = TRUE)) {
    stop("Packages DBI / RMariaDB indisponibles.", call. = FALSE)
  }

  config <- verifier_config_mysql(db_config)

  connexion <- tryCatch(
    DBI::dbConnect(
      RMariaDB::MariaDB(),
      host     = config$host,
      port     = config$port,
      dbname   = config$dbname,
      user     = config$user,
      password = config$password
    ),
    error = function(e) e
  )

  if (inherits(connexion, "error")) {
    stop(
      "Connexion MySQL impossible (hôte : ", config$host,
      ", base : ", config$dbname, "). Vérifiez DB_HOST, DB_PORT, DB_NAME, ",
      "DB_USER et DB_PASSWORD dans .Renviron. Message du serveur : ",
      conditionMessage(connexion),
      call. = FALSE
    )
  }
  on.exit(try(DBI::dbDisconnect(connexion), silent = TRUE), add = TRUE)

  resultat <- tryCatch(
    DBI::dbGetQuery(connexion, "SELECT * FROM etudiants"),
    error = function(e) e
  )

  if (inherits(resultat, "error")) {
    stop(
      "Lecture de la table 'etudiants' impossible : ",
      conditionMessage(resultat),
      call. = FALSE
    )
  }

  resultat
}

#' Indique si un CSV importé contient déjà le profil ET les mesures.
csv_complet <- function(donnees_csv) {
  all(c("id_etudiant", colonnes_profil, colonnes_mesure) %in% names(donnees_csv))
}

#' Normalise la clé de jointure pour éviter les échecs de correspondance.
normaliser_cle <- function(x) {
  toupper(trimws(as.character(x)))
}

# --- Fonction principale -----------------------------------------------------

#' Charge les profils MySQL et fusionne avec le CSV de mesures fourni.
#'
#' La connexion MySQL est toujours établie en premier. Si aucun CSV n'est
#' fourni, la fonction renvoie uniquement les profils MySQL avec le statut
#' "attente_csv" : l'application peut ainsi démarrer et afficher un état
#' d'attente sans planter.
#'
#' Un CSV peut être soit un simple fichier de mesures, soit un jeu complet
#' (profil + mesures). Dans le premier cas, la fusion se fait par `inner_join`
#' sur `id_etudiant` ; dans le second, le CSV constitue le jeu analysé.
#' Le CSV peut être brut : les doublons et autres anomalies sont conservés à ce
#' stade, puis supprimés et journalisés par `nettoyer_donnees()`.
#'
#' @param db_config Liste de configuration MySQL (host, port, dbname, user,
#'   password) fournie par global.R. Si NULL, les variables d'environnement
#'   DB_* sont relues.
#' @param chemin_csv Chemin du CSV de mesures importé par l'utilisateur, ou NULL
#'   pour ne charger que les profils MySQL.
#' @return Liste `data`, `merged`, `sql_raw`, `csv_raw`, `mode`, `statut`,
#'   `message`.
charger_et_fusionner <- function(db_config = NULL, chemin_csv = NULL) {
  # 1. Connexion MySQL stricte : toute erreur interrompt explicitement le
  #    pipeline. Aucun jeu de démonstration n'est utilisé en repli.
  donnees_mysql <- lire_table_mysql(db_config)

  if (!"id_etudiant" %in% names(donnees_mysql)) {
    stop(
      "La table MySQL 'etudiants' ne contient pas la colonne 'id_etudiant'.",
      call. = FALSE
    )
  }

  donnees_mysql$id_etudiant <- normaliser_cle(donnees_mysql$id_etudiant)
  if (anyDuplicated(donnees_mysql$id_etudiant)) {
    stop(
      "Des doublons ont été détectés sur 'id_etudiant' dans la table MySQL.",
      call. = FALSE
    )
  }

  # 2. Aucun CSV importé : l'application reste connectée et attend les mesures.
  if (is.null(chemin_csv) ||
      length(chemin_csv) != 1 ||
      is.na(chemin_csv) ||
      !nzchar(trimws(as.character(chemin_csv)))) {
    return(list(
      data    = NULL,
      merged  = NULL,
      sql_raw = donnees_mysql,
      csv_raw = NULL,
      mode    = "MySQL connecté",
      statut  = "attente_csv",
      message = paste0(
        "Connexion MySQL établie (", nrow(donnees_mysql), " profils). ",
        "Importez un fichier CSV de mesures pour lancer la fusion."
      )
    ))
  }

  chemin_csv <- as.character(chemin_csv)[1]
  if (!file.exists(chemin_csv)) {
    stop("Fichier CSV introuvable : ", chemin_csv, call. = FALSE)
  }

  # 3. Lecture du CSV sélectionné.
  donnees_csv <- lire_csv_suivi(chemin_csv)

  # 3a. Cas d'un CSV complet (profil + mesures) : il constitue à lui seul le
  #     jeu de données analysé. La connexion MySQL a déjà été validée ci-dessus.
  #     Les doublons sont volontairement conservés ici : le nettoyage
  #     (02_preparation.R) les supprime et les journalise.
  if (csv_complet(donnees_csv)) {
    donnees_csv$id_etudiant <- normaliser_cle(donnees_csv$id_etudiant)
    donnees_completes <- as.data.frame(donnees_csv, stringsAsFactors = FALSE)
    return(list(
      data    = donnees_completes,
      merged  = donnees_completes,
      sql_raw = donnees_mysql,
      csv_raw = donnees_completes,
      mode    = "MySQL connecté — CSV complet importé",
      statut  = "csv_complet",
      message = NULL
    ))
  }

  # 3b. Sinon le CSV doit contenir au minimum la clé et les mesures.
  manquantes <- setdiff(c("id_etudiant", colonnes_mesure), names(donnees_csv))
  if (length(manquantes) > 0) {
    stop(
      "Le CSV importé doit contenir 'id_etudiant' et les colonnes de mesure : ",
      paste(colonnes_mesure, collapse = ", "),
      ". Colonnes manquantes : ", paste(manquantes, collapse = ", "), ".",
      call. = FALSE
    )
  }

  # 4. Normalisation de la clé avant fusion. Les doublons éventuels sont
  #    conservés : ils seront supprimés par nettoyer_donnees() après validation
  #    des mesures. Cela permet de garder la première ligne réellement valide.
  donnees_csv$id_etudiant <- normaliser_cle(donnees_csv$id_etudiant)

  # 5. Fusion relationnelle (inner_join) sur la clé étudiante.
  #    On ne garde que les colonnes utiles de chaque source pour éviter les
  #    suffixes .x / .y si le CSV contient déjà des colonnes de profil.
  colonnes_profil_presentes <- intersect(colonnes_profil, names(donnees_mysql))
  profils <- donnees_mysql[, c("id_etudiant", colonnes_profil_presentes), drop = FALSE]
  mesures <- donnees_csv[, c("id_etudiant", colonnes_mesure), drop = FALSE]
  donnees_fusionnees <- dplyr::inner_join(profils, mesures, by = "id_etudiant")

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
    mode    = "MySQL connecté",
    statut  = "ok",
    message = NULL
  )
}
