# =============================================================================
# server.R - Logique serveur de l'application Shiny
# Projet : impact des heures d'étude sur les résultats des étudiants
# Groupe 13 - CI1
# =============================================================================
# Commit 3 : chargement / fusion / préparation des données
#            (onglets 1 et 2)
#
# Les fonctions métier sont fournies par R/01 à R/05 lorsqu'elles existent ;
# sinon, les versions simulées de global.R sont utilisées automatiquement.
# =============================================================================

# =============================================================================
# Helpers internes
# =============================================================================

# Retourne la première valeur non NULL parmi les arguments.
srv_premier_non_null <- function(...) {
  valeurs <- list(...)
  for (valeur in valeurs) {
    if (!is.null(valeur)) {
      return(valeur)
    }
  }
  NULL
}

# Conversion défensive en numérique (gère les facteurs et les chaînes).
srv_numerique <- function(x) {
  suppressWarnings(as.numeric(as.character(x)))
}

# Formate un entier avec un séparateur de milliers.
srv_format_entier <- function(x) {
  x <- suppressWarnings(as.integer(x))
  if (is.na(x)) {
    x <- 0L
  }
  formatC(x, format = "d", big.mark = " ")
}

# Extrait les identifiants uniques et non vides d'une table.
srv_ids_uniques <- function(table) {
  if (is.null(table) || !is.data.frame(table) ||
      !"id_etudiant" %in% names(table)) {
    return(character(0))
  }
  ids <- trimws(as.character(table$id_etudiant))
  unique(ids[!is.na(ids) & nzchar(ids)])
}

# Sélectionne un sous-ensemble de colonnes si elles existent.
srv_sous_table <- function(table, colonnes) {
  if (is.null(table) || !is.data.frame(table)) {
    return(NULL)
  }
  colonnes <- intersect(colonnes, names(table))
  if (length(colonnes) == 0) {
    return(NULL)
  }
  table[, colonnes, drop = FALSE]
}

# Normalise une table éventuellement renvoyée sous forme de liste.
srv_normaliser_table <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  if (is.data.frame(x)) {
    return(x)
  }
  tryCatch(
    as.data.frame(x, stringsAsFactors = FALSE),
    error = function(e) NULL
  )
}

# Normalise le résultat de charger_et_fusionner().
# Formats acceptés :
#   - data.frame : jeu fusionné (les tables brutes sont reconstituées) ;
#   - liste avec sql_raw / csv_raw / merged (ou synonymes).
srv_extraire_chargement <- function(resultat) {
  if (is.data.frame(resultat)) {
    fusion <- as.data.frame(resultat, stringsAsFactors = FALSE)
    return(
      list(
        sql_raw = srv_sous_table(
          fusion,
          c("id_etudiant", "filiere", "genre", "boursier")
        ),
        csv_raw = srv_sous_table(
          fusion,
          c(
            "id_etudiant", "heures_etude", "taux_presence",
            "note_moyenne", "resultat"
          )
        ),
        merged = fusion,
        mode = NULL
      )
    )
  }

  if (!is.list(resultat)) {
    stop(
      "charger_et_fusionner() doit renvoyer un data.frame ou une liste.",
      call. = FALSE
    )
  }

  fusion <- srv_premier_non_null(
    resultat$merged,
    resultat$fusionnee,
    resultat$donnees_fusionnees,
    resultat$donnees
  )
  sql_raw <- srv_premier_non_null(
    resultat$sql_raw,
    resultat$sql,
    resultat$mysql_raw,
    resultat$mysql
  )
  csv_raw <- srv_premier_non_null(
    resultat$csv_raw,
    resultat$csv,
    resultat$donnees_csv
  )
  mode <- srv_premier_non_null(resultat$mode, resultat$source)

  # Repli si la fonction renvoie uniquement les deux sources.
  if (is.null(fusion) && !is.null(sql_raw) && !is.null(csv_raw)) {
    sql_df <- as.data.frame(sql_raw, stringsAsFactors = FALSE)
    csv_df <- as.data.frame(csv_raw, stringsAsFactors = FALSE)
    if ("id_etudiant" %in% names(sql_df) &&
        "id_etudiant" %in% names(csv_df)) {
      fusion <- merge(
        sql_df,
        csv_df,
        by = "id_etudiant",
        all = FALSE
      )
    }
  }

  if (is.null(fusion)) {
    stop(
      "charger_et_fusionner() n'a pas renvoyé de table fusionnée.",
      call. = FALSE
    )
  }

  fusion <- as.data.frame(fusion, stringsAsFactors = FALSE)
  sql_raw <- srv_normaliser_table(sql_raw)
  csv_raw <- srv_normaliser_table(csv_raw)

  if (is.null(sql_raw)) {
    sql_raw <- srv_sous_table(
      fusion,
      c("id_etudiant", "filiere", "genre", "boursier")
    )
  }
  if (is.null(csv_raw)) {
    csv_raw <- srv_sous_table(
      fusion,
      c(
        "id_etudiant", "heures_etude", "taux_presence",
        "note_moyenne", "resultat"
      )
    )
  }

  list(
    sql_raw = sql_raw,
    csv_raw = csv_raw,
    merged = fusion,
    mode = mode
  )
}

# Détermine le mode actif : Simulation ou MySQL connecté.
srv_mode_actif <- function(mode_resultat = NULL) {
  if (!is.null(mode_resultat) && length(mode_resultat) > 0) {
    mode <- as.character(mode_resultat)[1]

    if (!is.na(mode)) {
      mode_minuscule <- tolower(mode)

      if (grepl("mysql|connect|base", mode_minuscule)) {
        return("MySQL connecté")
      }
      if (grepl("simul|mock", mode_minuscule)) {
        return("Simulation")
      }
      return(mode)
    }
  }

  simule <- FALSE
  if (exists("utiliser_donnees_simulees", mode = "logical", inherits = TRUE)) {
    simule <- isTRUE(
      get("utiliser_donnees_simulees", inherits = TRUE)
    )
  }

  if (simule) "Simulation" else "MySQL connecté"
}

# Normalise le résultat de preparer_donnees().
# Formats acceptés :
#   - data.frame : jeu préparé (journal et règles calculés par le serveur) ;
#   - liste avec clean / log_exclusions / regles (ou synonymes).
srv_extraire_preparation <- function(resultat) {
  if (is.data.frame(resultat)) {
    return(
      list(
        clean = as.data.frame(resultat, stringsAsFactors = FALSE),
        journal = NULL,
        regles = NULL
      )
    )
  }

  if (!is.list(resultat)) {
    stop(
      "preparer_donnees() doit renvoyer un data.frame ou une liste.",
      call. = FALSE
    )
  }

  clean <- srv_premier_non_null(
    resultat$clean,
    resultat$donnees_clean,
    resultat$donnees,
    resultat$data
  )
  journal <- srv_premier_non_null(
    resultat$log_exclusions,
    resultat$journal_exclusions,
    resultat$exclusions,
    resultat$journal
  )
  regles <- srv_premier_non_null(
    resultat$regles,
    resultat$regles_nettoyage,
    resultat$dictionnaire
  )

  if (is.null(clean)) {
    stop(
      "preparer_donnees() n'a pas renvoyé de jeu de données nettoyé.",
      call. = FALSE
    )
  }

  list(
    clean = as.data.frame(clean, stringsAsFactors = FALSE),
    journal = srv_normaliser_table(journal),
    regles = srv_normaliser_table(regles)
  )
}

# Structure vide du journal des exclusions.
srv_journal_vide <- function() {
  data.frame(
    id_etudiant = character(),
    filiere = character(),
    heures_etude = numeric(),
    note_moyenne = numeric(),
    motif = character(),
    stringsAsFactors = FALSE
  )
}

# Construit des lignes de journal à partir d'une table source.
srv_journal_depuis_lignes <- function(source, indices, motifs) {
  if (length(indices) == 0) {
    return(srv_journal_vide())
  }

  indices <- as.integer(indices)

  data.frame(
    id_etudiant = as.character(source$id_etudiant[indices]),
    filiere = if ("filiere" %in% names(source)) {
      as.character(source$filiere[indices])
    } else {
      NA_character_
    },
    heures_etude = if ("heures_etude" %in% names(source)) {
      srv_numerique(source$heures_etude[indices])
    } else {
      NA_real_
    },
    note_moyenne = if ("note_moyenne" %in% names(source)) {
      srv_numerique(source$note_moyenne[indices])
    } else {
      NA_real_
    },
    motif = as.character(motifs),
    stringsAsFactors = FALSE
  )
}

# Applique un contrôle qualité de sécurité au jeu préparé.
# Le journal identifie chaque ligne écartée et le motif associé.
srv_controler_qualite <- function(candidat, brut = NULL) {
  if (is.null(candidat) || !is.data.frame(candidat)) {
    stop("Le jeu préparé doit être un data.frame.", call. = FALSE)
  }

  candidat <- as.data.frame(candidat, stringsAsFactors = FALSE)

  colonnes_requises <- c(
    "id_etudiant", "filiere", "genre", "boursier",
    "heures_etude", "taux_presence", "note_moyenne", "resultat"
  )

  colonnes_absentes <- setdiff(colonnes_requises, names(candidat))
  if (length(colonnes_absentes) > 0) {
    stop(
      "Colonnes manquantes dans le jeu préparé : ",
      paste(colonnes_absentes, collapse = ", "),
      call. = FALSE
    )
  }

  # Conversions défensives.
  for (colonne in c("heures_etude", "taux_presence", "note_moyenne")) {
    candidat[[colonne]] <- srv_numerique(candidat[[colonne]])
  }
  for (colonne in c("id_etudiant", "filiere", "genre", "boursier", "resultat")) {
    candidat[[colonne]] <- trimws(as.character(candidat[[colonne]]))
  }

  # Variables dérivées de sécurité si le script R/02 ne les fournit pas.
  if (!"niveau_etude_hebdo" %in% names(candidat)) {
    candidat$niveau_etude_hebdo <- as.character(
      cut(
        candidat$heures_etude,
        breaks = c(-Inf, 8, 15, Inf),
        labels = c("Faible", "Moyen", "Élevé"),
        right = FALSE
      )
    )
  }
  if (!"assiduite" %in% names(candidat)) {
    candidat$assiduite <- as.character(
      cut(
        candidat$taux_presence,
        breaks = c(-Inf, 70, 85, Inf),
        labels = c("Faible", "Moyenne", "Élevée"),
        right = FALSE
      )
    )
  }

  nb_lignes <- nrow(candidat)
  motifs <- vector("list", nb_lignes)

  ajouter_motif <- function(indices, texte) {
    indices <- which(indices)
    for (i in indices) {
      motifs[[i]] <<- unique(c(motifs[[i]], texte))
    }
  }

  ids <- trimws(as.character(candidat$id_etudiant))
  ajouter_motif(
    is.na(ids) | !nzchar(ids),
    "Identifiant étudiant manquant"
  )
  ajouter_motif(
    duplicated(ids),
    "Doublon sur id_etudiant (première occurrence conservée)"
  )

  verifier_numerique <- function(colonne, minimum, maximum) {
    x <- candidat[[colonne]]
    ajouter_motif(
      is.na(x),
      sprintf("Valeur manquante ou non numérique : %s", colonne)
    )
    ajouter_motif(
      !is.na(x) & (x < minimum | x > maximum),
      sprintf(
        "Valeur aberrante : %s hors [%s ; %s]",
        colonne, minimum, maximum
      )
    )
  }

  verifier_numerique("heures_etude", 0, 40)
  verifier_numerique("taux_presence", 0, 100)
  verifier_numerique("note_moyenne", 0, 20)

  verifier_modalite <- function(colonne, valeurs_autorisees) {
    x <- trimws(as.character(candidat[[colonne]]))
    ajouter_motif(
      is.na(x) | !(x %in% valeurs_autorisees),
      sprintf("Modalité invalide ou manquante : %s", colonne)
    )
  }

  verifier_modalite(
    "filiere",
    c("Génie Informatique", "Génie Industriel")
  )
  verifier_modalite("genre", c("Homme", "Femme"))
  verifier_modalite("boursier", c("Oui", "Non"))
  verifier_modalite("resultat", c("Admis", "Ajourné"))

  exclure <- vapply(motifs, length, integer(1)) > 0

  journal <- srv_journal_depuis_lignes(
    source = candidat,
    indices = which(exclure),
    motifs = vapply(
      motifs[exclure],
      paste,
      character(1),
      collapse = " ; "
    )
  )

  # Lignes disparues avant le contrôle qualité (exclusions de R/02).
  if (!is.null(brut) && is.data.frame(brut) &&
      "id_etudiant" %in% names(brut)) {
    ids_brut <- trimws(as.character(brut$id_etudiant))
    ids_valides <- ids_brut[!is.na(ids_brut) & nzchar(ids_brut)]
    ids_absents <- setdiff(unique(ids_valides), ids)

    if (length(ids_absents) > 0) {
      indices_absents <- match(ids_absents, ids_brut)
      journal <- rbind(
        journal,
        srv_journal_depuis_lignes(
          source = brut,
          indices = indices_absents,
          motifs = rep(
            "Exclue par preparer_donnees() : identifiant absent du jeu préparé",
            length(indices_absents)
          )
        )
      )
    }
  }

  list(
    clean = candidat[!exclure, , drop = FALSE],
    journal = journal
  )
}

# Construit le dictionnaire des règles de nettoyage et des variables dérivées.
srv_construire_regles <- function(brut, clean, journal = NULL) {
  regles_vides <- data.frame(
    controle = character(),
    champ = character(),
    regle = character(),
    resultat = character(),
    stringsAsFactors = FALSE
  )

  if (is.null(brut) || !is.data.frame(brut)) {
    return(regles_vides)
  }

  n_init <- nrow(brut)
  n_clean <- if (is.null(clean)) 0L else nrow(clean)
  n_journal <- if (is.null(journal) || !is.data.frame(journal)) {
    0L
  } else {
    nrow(journal)
  }

  # Doublons.
  n_doublons <- if ("id_etudiant" %in% names(brut)) {
    ids <- trimws(as.character(brut$id_etudiant))
    sum(duplicated(ids))
  } else {
    0L
  }

  # Valeurs manquantes sur les champs du contrat.
  colonnes_cles <- intersect(
    c(
      "id_etudiant", "filiere", "genre", "boursier",
      "heures_etude", "taux_presence", "note_moyenne", "resultat"
    ),
    names(brut)
  )
  n_manquantes <- if (length(colonnes_cles) == 0) {
    0L
  } else {
    sum(!stats::complete.cases(brut[, colonnes_cles, drop = FALSE]))
  }

  # Valeurs non convertibles en numérique.
  n_non_numeriques <- 0L
  for (colonne in intersect(
    c("heures_etude", "taux_presence", "note_moyenne"),
    names(brut)
  )) {
    x_chr <- trimws(as.character(brut[[colonne]]))
    x_num <- srv_numerique(brut[[colonne]])
    n_non_numeriques <- n_non_numeriques + sum(
      !is.na(x_chr) & nzchar(x_chr) & is.na(x_num)
    )
  }

  # Valeurs aberrantes.
  aberrante <- rep(FALSE, n_init)
  if ("heures_etude" %in% names(brut)) {
    x <- srv_numerique(brut$heures_etude)
    aberrante <- aberrante | (!is.na(x) & (x < 0 | x > 40))
  }
  if ("taux_presence" %in% names(brut)) {
    x <- srv_numerique(brut$taux_presence)
    aberrante <- aberrante | (!is.na(x) & (x < 0 | x > 100))
  }
  if ("note_moyenne" %in% names(brut)) {
    x <- srv_numerique(brut$note_moyenne)
    aberrante <- aberrante | (!is.na(x) & (x < 0 | x > 20))
  }
  n_aberrantes <- sum(aberrante)

  # Modalités hors contrat.
  modalite_invalide <- rep(FALSE, n_init)
  verifier_modalite <- function(colonne, valeurs) {
    if (!colonne %in% names(brut)) {
      return(invisible(NULL))
    }
    x <- trimws(as.character(brut[[colonne]]))
    modalite_invalide <<- modalite_invalide | is.na(x) | !(x %in% valeurs)
    invisible(NULL)
  }

  verifier_modalite(
    "filiere",
    c("Génie Informatique", "Génie Industriel")
  )
  verifier_modalite("genre", c("Homme", "Femme"))
  verifier_modalite("boursier", c("Oui", "Non"))
  verifier_modalite("resultat", c("Admis", "Ajourné"))
  n_modalites <- sum(modalite_invalide)

  # Cohérence indicative entre la note et le résultat.
  n_incoherences <- 0L
  if (all(c("note_moyenne", "resultat") %in% names(brut))) {
    note <- srv_numerique(brut$note_moyenne)
    resultat <- trimws(as.character(brut$resultat))
    valide <- !is.na(note) & !is.na(resultat)
    n_incoherences <- sum(
      valide & (
        (note >= 10 & resultat != "Admis") |
          (note < 10 & resultat != "Ajourné")
      )
    )
  }

  data.frame(
    controle = c(
      "Types de données",
      "Doublons",
      "Valeurs manquantes",
      "Valeurs aberrantes",
      "Modalités",
      "Cohérence résultat / note",
      "Variable dérivée",
      "Variable dérivée",
      "Périmètre de la jointure",
      "Exclusions"
    ),
    champ = c(
      "heures_etude, taux_presence, note_moyenne",
      "id_etudiant",
      "Colonnes du contrat",
      "heures_etude [0 ; 40], taux_presence [0 ; 100], note_moyenne [0 ; 20]",
      "filiere, genre, boursier, resultat",
      "resultat vs note_moyenne",
      "niveau_etude_hebdo",
      "assiduite",
      "id_etudiant",
      "Toutes règles"
    ),
    regle = c(
      "Conversion en numérique ; rejet si valeur non convertible",
      "Unicité de l'identifiant ; première occurrence conservée",
      "Rejet des lignes avec valeur manquante sur un champ clé",
      "Rejet des valeurs hors bornes",
      "Rejet des modalités hors contrat",
      "Contrôle indicatif : Admis si note >= 10, sinon Ajourné",
      "heures_etude < 8 : Faible ; 8 <= heures_etude < 15 : Moyen ; >= 15 : Élevé",
      "taux_presence < 70 : Faible ; 70 <= taux_presence < 85 : Moyenne ; >= 85 : Élevée",
      "inner_join MySQL x CSV ; seuls les identifiants présents dans les deux sources sont conservés",
      "Lignes non retenues après application des contrôles"
    ),
    resultat = c(
      sprintf("%d valeur(s) non convertible(s)", n_non_numeriques),
      sprintf("%d doublon(s) détecté(s)", n_doublons),
      sprintf("%d ligne(s) concernée(s)", n_manquantes),
      sprintf("%d ligne(s) concernée(s)", n_aberrantes),
      sprintf("%d ligne(s) concernée(s)", n_modalites),
      sprintf("%d incohérence(s) détectée(s)", n_incoherences),
      "Variable créée",
      "Variable créée",
      sprintf("%d étudiant(s) retenu(s) sur %d", n_clean, n_init),
      sprintf(
        "%d ligne(s) exclue(s) ; %d motif(s) documenté(s)",
        max(0L, n_init - n_clean),
        n_journal
      )
    ),
    stringsAsFactors = FALSE
  )
}

# Options communes des tableaux DT (recherche + pagination).
srv_options_dt <- function() {
  list(
    pageLength = 10,
    lengthMenu = list(
      c(5, 10, 25, 50, -1),
      c("5", "10", "25", "50", "Tout")
    ),
    searching = TRUE,
    paging = TRUE,
    scrollX = TRUE,
    autoWidth = FALSE,
    order = list(),
    language = list(
      search = "Rechercher :",
      lengthMenu = "Afficher _MENU_ lignes",
      info = "Affichage de _START_ à _END_ sur _TOTAL_ lignes",
      infoEmpty = "Aucune donnée",
      zeroRecords = "Aucune ligne à afficher",
      paginate = list(
        first = "Premier",
        previous = "Précédent",
        `next` = "Suivant",
        last = "Dernier"
      )
    )
  )
}

# Rendu DT standard avec message de repli si la table est vide.
srv_table_dt <- function(table, message_vide = "Aucune donnée disponible.") {
  if (is.null(table) || !is.data.frame(table) || nrow(table) == 0) {
    table <- data.frame(
      Information = message_vide,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  } else {
    table <- as.data.frame(table, stringsAsFactors = FALSE)
  }

  DT::datatable(
    table,
    rownames = FALSE,
    class = "table table-striped table-hover table-sm",
    options = srv_options_dt()
  )
}

# Carte KPI réutilisable (le style principal vient de www/style.css).
srv_carte_kpi <- function(titre, valeur, detail = NULL,
                          icone = NULL, accent = "#2c7fb8") {
  shiny::div(
    class = "kpi-card",
    style = paste0("border-left-color: ", accent, ";"),
    shiny::div(
      class = "d-flex justify-content-between align-items-start gap-2",
      shiny::div(class = "kpi-label", titre),
      if (!is.null(icone)) {
        shiny::span(
          style = "color: #2c7fb8; font-size: 1.05rem;",
          shiny::icon(icone)
        )
      }
    ),
    shiny::div(class = "kpi-value", valeur),
    if (!is.null(detail)) {
      shiny::div(class = "kpi-detail mt-1", detail)
    }
  )
}

# =============================================================================
# Serveur
# =============================================================================

server <- function(input, output, session) {

  donnees <- shiny::reactiveValues(
    sql_raw = NULL,
    csv_raw = NULL,
    merged = NULL,
    clean = NULL,
    log_exclusions = NULL,
    regles = NULL,
    mode = "Simulation"
  )

  # ---------------------------------------------------------------------------
  # Pipeline de chargement, fusion et préparation
  # ---------------------------------------------------------------------------

  charger_pipeline <- function() {
    tryCatch(
      {
        # 1) Collecte MySQL + fusion avec le CSV (ou simulation).
        resultat_chargement <- charger_et_fusionner(
          db_config,
          "../database/suivi_scolarite.csv"
        )
        charge <- srv_extraire_chargement(resultat_chargement)

        # 2) Préparation des données (ou simulation).
        resultat_preparation <- preparer_donnees(charge$merged)
        preparation <- srv_extraire_preparation(resultat_preparation)

        # 3) Contrôle qualité : le serveur ne l'applique que si R/02 ne
        #    fournit pas déjà son propre journal d'exclusions.
        if (is.null(preparation$journal)) {
          controle <- srv_controler_qualite(
            candidat = preparation$clean,
            brut = charge$merged
          )
          clean <- controle$clean
          journal <- controle$journal
        } else {
          clean <- preparation$clean
          journal <- preparation$journal
        }

        if (is.null(journal) || !is.data.frame(journal)) {
          journal <- srv_journal_vide()
        }

        # 4) Dictionnaire des règles de nettoyage et variables dérivées.
        regles <- preparation$regles
        if (is.null(regles) || !is.data.frame(regles)) {
          regles <- srv_construire_regles(
            brut = charge$merged,
            clean = clean,
            journal = journal
          )
        }

        # 5) Publication atomique dans les valeurs réactives.
        donnees$sql_raw <- charge$sql_raw
        donnees$csv_raw <- charge$csv_raw
        donnees$merged <- charge$merged
        donnees$clean <- clean
        donnees$log_exclusions <- journal
        donnees$regles <- regles
        donnees$mode <- srv_mode_actif(charge$mode)

        shiny::showNotification(
          "Données chargées et fusionnées avec succès",
          type = "message",
          duration = 5,
          session = session
        )

        invisible(TRUE)
      },
      error = function(e) {
        shiny::showNotification(
          paste("Erreur lors du chargement :", conditionMessage(e)),
          type = "error",
          duration = 10,
          session = session
        )
        warning(
          "charger_pipeline() : ",
          conditionMessage(e),
          call. = FALSE
        )
        invisible(FALSE)
      }
    )
  }

  # Rechargement manuel.
  shiny::observeEvent(
    input$btn_charger_donnees,
    {
      charger_pipeline()
    },
    ignoreInit = TRUE
  )

  # Chargement automatique au démarrage de la session.
  charger_pipeline()

  # ===========================================================================
  # ONGLET 1 - SOURCES & FUSION
  # ===========================================================================

  output$badge_mode_donnees <- shiny::renderUI({
    simulation <- identical(donnees$mode, "Simulation")

    shiny::tags$span(
      class = paste(
        "badge-mode",
        if (simulation) "badge-simulation" else "badge-mysql"
      ),
      shiny::icon(if (simulation) "flask" else "database"),
      if (simulation) "Mode simulation" else "MySQL connecté"
    )
  })

  output$bilan_jointure <- shiny::renderUI({
    if (is.null(donnees$merged)) {
      return(
        bslib::card(
          bslib::card_body(
            "Aucune donnée chargée pour le moment. Lancez le chargement."
          )
        )
      )
    }

    n_sql <- if (is.null(donnees$sql_raw)) 0L else nrow(donnees$sql_raw)
    n_csv <- if (is.null(donnees$csv_raw)) 0L else nrow(donnees$csv_raw)
    n_merged <- nrow(donnees$merged)

    ids_sql <- srv_ids_uniques(donnees$sql_raw)
    ids_csv <- srv_ids_uniques(donnees$csv_raw)
    n_sql_sans_csv <- length(setdiff(ids_sql, ids_csv))
    n_csv_sans_sql <- length(setdiff(ids_csv, ids_sql))

    pertes <- if (n_sql_sans_csv + n_csv_sans_sql == 0) {
      "Aucune perte de correspondance : tous les identifiants sont présents dans les deux sources."
    } else {
      sprintf(
        "%d identifiant(s) MySQL et %d identifiant(s) CSV sans correspondance ont été écartés.",
        n_sql_sans_csv,
        n_csv_sans_sql
      )
    }

    shiny::tagList(
      bslib::layout_column_wrap(
        width = 1 / 3,
        srv_carte_kpi(
          "Lignes MySQL",
          srv_format_entier(n_sql),
          "Table source : profil étudiant",
          "database"
        ),
        srv_carte_kpi(
          "Lignes CSV",
          srv_format_entier(n_csv),
          "Table source : suivi académique",
          "file-csv"
        ),
        srv_carte_kpi(
          "Lignes après inner_join",
          srv_format_entier(n_merged),
          "Identifiants communs conservés",
          "link",
          "#198754"
        )
      ),
      bslib::card(
        class = "mt-3",
        bslib::card_header(
          shiny::icon("circle-info"),
          "Justification de la jointure"
        ),
        bslib::card_body(
          shiny::p(
            "La jointure ",
            shiny::tags$code("inner_join"),
            " sur ",
            shiny::tags$code("id_etudiant"),
            " ne conserve que les étudiants présents simultanément dans ",
            "MySQL et dans le CSV. Elle évite les valeurs manquantes ",
            "structurelles et garantit que chaque ligne analysée dispose ",
            "à la fois du profil de l'étudiant et de ses mesures ",
            "d'étude et de résultats."
          ),
          shiny::tags$ul(
            shiny::tags$li(
              sprintf(
                "%d lignes MySQL et %d lignes CSV produisent %d lignes fusionnées.",
                n_sql, n_csv, n_merged
              )
            ),
            shiny::tags$li(pertes),
            if (identical(donnees$mode, "Simulation")) {
              shiny::tags$li(
                "Les tables MySQL et CSV affichées sont reconstituées à ",
                "partir du jeu de données simulé de global.R."
              )
            }
          )
        )
      )
    )
  })

  output$table_sql_brute <- DT::renderDT({
    srv_table_dt(
      donnees$sql_raw,
      "Aucune table MySQL disponible."
    )
  })

  output$table_csv_brute <- DT::renderDT({
    srv_table_dt(
      donnees$csv_raw,
      "Aucune table CSV disponible."
    )
  })

  output$table_fusionnee <- DT::renderDT({
    srv_table_dt(
      donnees$merged,
      "Aucune table fusionnée disponible."
    )
  })

  # ===========================================================================
  # ONGLET 2 - PRÉPARATION & QUALITÉ
  # ===========================================================================

  output$kpi_preparation <- shiny::renderUI({
    if (is.null(donnees$merged)) {
      return(
        bslib::card(
          bslib::card_body(
            "Les indicateurs de préparation apparaîtront après le chargement."
          )
        )
      )
    }

    n_initiales <- nrow(donnees$merged)
    n_exploitables <- if (is.null(donnees$clean)) {
      0L
    } else {
      nrow(donnees$clean)
    }
    n_exclues <- max(0L, n_initiales - n_exploitables)
    seuil_atteint <- n_exploitables >= 200

    bslib::layout_column_wrap(
      width = 1 / 3,
      srv_carte_kpi(
        "Observations initiales",
        srv_format_entier(n_initiales),
        "Après fusion MySQL x CSV",
        "database"
      ),
      srv_carte_kpi(
        "Observations exclues",
        srv_format_entier(n_exclues),
        "Détail dans le journal des exclusions",
        "filter",
        "#dc3545"
      ),
      srv_carte_kpi(
        "Observations exploitables (≥ 200)",
        srv_format_entier(n_exploitables),
        shiny::span(
          class = if (seuil_atteint) {
            "badge text-bg-success"
          } else {
            "badge text-bg-warning"
          },
          if (seuil_atteint) {
            "Seuil requis ≥ 200 : atteint"
          } else {
            "Seuil requis ≥ 200 : non atteint"
          }
        ),
        "circle-check",
        if (seuil_atteint) "#198754" else "#fd7e14"
      )
    )
  })

  output$table_regles_nettoyage <- DT::renderDT({
    srv_table_dt(
      donnees$regles,
      "Aucune règle de nettoyage disponible."
    )
  })

  output$table_journal_exclusions <- DT::renderDT({
    srv_table_dt(
      donnees$log_exclusions,
      "Aucune exclusion : toutes les observations sont exploitables."
    )
  })

  output$table_donnees_clean <- DT::renderDT({
    srv_table_dt(
      donnees$clean,
      "Aucun jeu de données nettoyé disponible."
    )
  })

  # ===========================================================================
  # TODO Commit 4 : Onglet 3
  # Exploration descriptive (filtres, KPI, graphiques plotly)
  # ===========================================================================

  # ===========================================================================
  # TODO Commit 5 : Onglet 4
  # Inférence statistique
  # ===========================================================================

  # ===========================================================================
  # TODO Commit 6 : Onglet 5
  # Restitution et exports
  # ===========================================================================
}
