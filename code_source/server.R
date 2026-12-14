# =============================================================================
# server.R - Logique serveur de l'application Shiny
# Projet : impact des heures d'étude sur les résultats des étudiants - Groupe 13
# =============================================================================
# Rôle unique : orchestrer le routage entre ui.R et les fonctions de R/.
# Aucun calcul statistique, nettoyage, SQL ni construction de graphique.
# =============================================================================

# --- Helpers de présentation / orchestration ---------------------------------
srv_premier_non_null <- function(...) {
  for (valeur in list(...)) if (!is.null(valeur)) return(valeur)
  NULL
}

srv_fonction_disponible <- function(nom) {
  exists(nom, mode = "function", inherits = TRUE)
}

srv_nom_fonction_preparation <- function() {
  if (srv_fonction_disponible("nettoyer_donnees")) return("nettoyer_donnees")
  if (srv_fonction_disponible("preparer_donnees")) return("preparer_donnees")
  NULL
}

srv_format_entier <- function(x) {
  x <- suppressWarnings(as.integer(x))
  if (is.na(x)) x <- 0L
  formatC(x, format = "d", big.mark = " ")
}

srv_format_valeur <- function(x) {
  if (is.null(x) || length(x) == 0) return("—")
  x <- x[[1]]
  if (is.numeric(x)) {
    if (is.na(x)) return("—")
    # Les effectifs (243) restent des entiers : pas de ",00" sur les cartes KPI.
    if (abs(x - round(x)) < 1e-9) {
      return(format(round(x), big.mark = " ", scientific = FALSE, trim = TRUE))
    }
    return(formatC(x, format = "f", digits = 2, decimal.mark = ","))
  }
  x <- as.character(x)
  if (length(x) == 0 || is.na(x)) return("—")
  x
}

srv_ids_uniques <- function(table) {
  if (is.null(table) || !is.data.frame(table) || !"id_etudiant" %in% names(table)) {
    return(character(0))
  }
  ids <- trimws(as.character(table$id_etudiant))
  unique(ids[!is.na(ids) & nzchar(ids)])
}

srv_sous_table <- function(table, colonnes) {
  if (is.null(table) || !is.data.frame(table)) return(NULL)
  colonnes <- intersect(colonnes, names(table))
  if (length(colonnes) == 0) return(NULL)
  table[, colonnes, drop = FALSE]
}

srv_normaliser_table <- function(x) {
  if (is.null(x)) return(NULL)
  if (is.data.frame(x)) return(x)
  tryCatch(as.data.frame(x, stringsAsFactors = FALSE), error = function(e) NULL)
}

# --- Normalisation des sorties des modules métier ----------------------------
# Accepte un data.frame ou une liste dont la table principale est $data / $merged.
srv_extraire_chargement <- function(resultat) {
  if (is.data.frame(resultat)) {
    fusion <- as.data.frame(resultat, stringsAsFactors = FALSE)
    sql_raw <- csv_raw <- NULL
    mode <- NULL
    statut <- "ok"
    message <- NULL
  } else if (is.list(resultat)) {
    fusion <- srv_premier_non_null(resultat$data, resultat$merged, resultat$donnees)
    if (!is.null(fusion)) {
      fusion <- as.data.frame(fusion, stringsAsFactors = FALSE)
    }
    sql_raw <- srv_normaliser_table(srv_premier_non_null(resultat$sql_raw, resultat$sql))
    csv_raw <- srv_normaliser_table(srv_premier_non_null(resultat$csv_raw, resultat$csv))
    mode <- srv_premier_non_null(resultat$mode, resultat$source)
    statut <- srv_premier_non_null(resultat$statut, "ok")
    message <- srv_premier_non_null(resultat$message, NULL)
    if (is.null(fusion) && is.null(sql_raw)) {
      stop("charger_et_fusionner() n'a renvoyé ni données fusionnées ni profils MySQL.", call. = FALSE)
    }
  } else {
    stop("charger_et_fusionner() doit renvoyer un data.frame ou une liste.", call. = FALSE)
  }

  if (is.null(sql_raw)) sql_raw <- srv_sous_table(fusion, c("id_etudiant", "filiere", "genre", "boursier"))
  if (is.null(csv_raw)) csv_raw <- srv_sous_table(fusion, c("id_etudiant", "heures_etude", "taux_presence", "note_moyenne", "resultat"))
  list(
    sql_raw = sql_raw, csv_raw = csv_raw, merged = fusion,
    mode = mode, statut = statut, message = message
  )
}

srv_mode_actif <- function(mode_resultat = NULL) {
  if (!is.null(mode_resultat) && length(mode_resultat) > 0) {
    mode <- as.character(mode_resultat)[1]
    if (!is.na(mode) && nzchar(mode)) return(mode)
  }
  "En attente"
}

# Valeurs distinctes triées d'une colonne, sans valeurs manquantes.
srv_valeurs_distinctes <- function(table, colonne) {
  if (is.null(table) || !is.data.frame(table) || !colonne %in% names(table)) {
    return(character(0))
  }
  valeurs <- trimws(as.character(table[[colonne]]))
  valeurs <- valeurs[!is.na(valeurs) & nzchar(valeurs)]
  sort(unique(valeurs), na.last = NA)
}

# Met à jour un filtre en conservant la sélection courante si elle existe
# encore dans les nouvelles valeurs issues de MySQL.
srv_maj_filtre <- function(session, inputId, valeurs, libelle_tous, actuel = NULL) {
  choix <- c(libelle_tous, valeurs)
  selection <- if (!is.null(actuel) && length(actuel) == 1 && actuel %in% choix) {
    actuel
  } else {
    libelle_tous
  }
  shiny::updateSelectInput(session, inputId, choices = choix, selected = selection)
}

# Gère le format de retour de nettoyer_donnees() : $data, $audit, $rejets.
srv_extraire_preparation <- function(resultat) {
  if (is.data.frame(resultat)) {
    return(list(clean = as.data.frame(resultat, stringsAsFactors = FALSE), journal = NULL, regles = NULL))
  }
  if (!is.list(resultat)) stop("nettoyer_donnees() doit renvoyer un data.frame ou une liste.", call. = FALSE)
  clean <- srv_premier_non_null(resultat$data, resultat$clean, resultat$donnees)
  if (is.null(clean)) stop("nettoyer_donnees() n'a pas renvoyé de jeu de données nettoyé.", call. = FALSE)
  list(
    clean = as.data.frame(clean, stringsAsFactors = FALSE),
    journal = srv_normaliser_table(srv_premier_non_null(resultat$rejets, resultat$log_exclusions, resultat$journal)),
    regles = srv_normaliser_table(srv_premier_non_null(resultat$audit, resultat$regles, resultat$dictionnaire))
  )
}

# Convertit la sortie de calculer_indicateurs() en tableau affichable.
srv_extraire_table_indicateurs <- function(resultat) {
  if (is.null(resultat)) return(NULL)
  if (is.data.frame(resultat)) return(as.data.frame(resultat, stringsAsFactors = FALSE))
  if (!is.list(resultat)) return(NULL)

  for (candidat in list(resultat$tableau, resultat$indicateurs, resultat$table)) {
    if (is.data.frame(candidat)) return(candidat)
  }

  scalaires <- resultat[vapply(resultat, function(x) is.atomic(x) && length(x) == 1, logical(1))]
  if (length(scalaires) > 0) {
    return(data.frame(
      Indicateur = names(scalaires),
      Valeur = vapply(scalaires, function(x) as.character(x)[1], character(1)),
      stringsAsFactors = FALSE
    ))
  }

  for (candidat in resultat) {
    if (is.data.frame(candidat)) return(candidat)
  }
  NULL
}

srv_valeur_indicateur <- function(resultat, noms) {
  if (is.null(resultat) || is.data.frame(resultat) || !is.list(resultat)) return(NULL)
  for (nom in noms) {
    valeur <- resultat[[nom]]
    if (!is.null(valeur) && is.atomic(valeur) && length(valeur) == 1) return(valeur)
  }
  NULL
}

srv_convertir_graphique <- function(objet) {
  if (is.null(objet)) return(NULL)
  if (inherits(objet, "plotly")) return(objet)
  if (inherits(objet, "ggplot")) return(plotly::ggplotly(objet))
  NULL
}

# --- Composants d'interface réutilisables ------------------------------------
srv_carte_info <- function(titre, message, icone = "circle-info") {
  bslib::card(
    bslib::card_header(shiny::icon(icone), titre),
    bslib::card_body(shiny::p(class = "mb-0 text-muted", message))
  )
}

srv_carte_attente <- function(fichier) {
  srv_carte_info(
    "Module en attente de livraison",
    paste0(
      "En attente du script R/", fichier,
      ". Ce module sera actif dès qu'il sera livré et non vide."
    ),
    "hourglass-half"
  )
}

srv_options_dt <- function() {
  list(
    pageLength = 10,
    lengthMenu = list(c(5, 10, 25, 50, -1), c("5", "10", "25", "50", "Tout")),
    searching = TRUE, paging = TRUE, scrollX = TRUE, autoWidth = FALSE, order = list(),
    language = list(
      search = "Rechercher :", lengthMenu = "Afficher _MENU_ lignes",
      info = "Affichage de _START_ à _END_ sur _TOTAL_ lignes",
      infoEmpty = "Aucune donnée", zeroRecords = "Aucune ligne à afficher",
      paginate = list(first = "Premier", previous = "Précédent", `next` = "Suivant", last = "Dernier")
    )
  )
}

srv_table_dt <- function(table, message_vide = "Aucune donnée disponible.") {
  if (is.null(table) || !is.data.frame(table) || nrow(table) == 0) {
    table <- data.frame(Information = message_vide, check.names = FALSE, stringsAsFactors = FALSE)
  } else {
    table <- as.data.frame(table, stringsAsFactors = FALSE)
  }
  DT::datatable(table, rownames = FALSE, class = "table table-striped table-hover table-sm", options = srv_options_dt())
}

srv_carte_kpi <- function(titre, valeur, detail = NULL, icone = NULL, accent = "#2c7fb8") {
  shiny::div(
    class = "kpi-card", style = paste0("border-left-color: ", accent, ";"),
    shiny::div(
      class = "d-flex justify-content-between align-items-start gap-2",
      shiny::div(class = "kpi-label", titre),
      if (!is.null(icone)) shiny::span(style = "color: #2c7fb8; font-size: 1.05rem;", shiny::icon(icone))
    ),
    shiny::div(class = "kpi-value", valeur),
    if (!is.null(detail)) shiny::div(class = "kpi-detail mt-1", detail)
  )
}

# =============================================================================
# Serveur
# =============================================================================
server <- function(input, output, session) {

  donnees <- shiny::reactiveValues(
    sql_raw = NULL, csv_raw = NULL, merged = NULL, clean = NULL,
    log_exclusions = NULL, regles = NULL, mode = "En attente",
    nom_fichier_csv = "aucun fichier importé",
    statut_chargement = "initial", message_chargement = NULL,
    statut_preparation = "initial", message_preparation = NULL
  )

  # Détermine le CSV à fusionner : uniquement le fichier importé par
  # l'utilisateur. Aucun fichier de démonstration n'est utilisé par défaut.
  srv_chemin_csv <- function() {
    fichier <- input$fichier_csv_utilisateur
    if (!is.null(fichier) && !is.null(fichier$datapath) &&
        length(fichier$datapath) == 1 && nzchar(fichier$datapath)) {
      return(list(
        chemin = fichier$datapath,
        nom = if (!is.null(fichier$name) && nzchar(fichier$name)) {
          fichier$name
        } else {
          "fichier importé"
        }
      ))
    }
    list(chemin = NULL, nom = "aucun fichier importé")
  }

  # --- Pipeline de chargement, fusion et préparation -------------------------
  charger_pipeline <- function() {
    if (!srv_fonction_disponible("charger_et_fusionner")) {
      donnees$statut_chargement <- "attente"
      donnees$message_chargement <- "Fonction charger_et_fusionner() absente."
      shiny::showNotification(
        "Module en attente de livraison dans R/01_collecte_fusion.R",
        type = "warning", duration = 8, session = session
      )
      return(invisible(FALSE))
    }

    source_csv <- srv_chemin_csv()
    chemin_csv <- source_csv$chemin
    donnees$nom_fichier_csv <- source_csv$nom

    resultat_chargement <- tryCatch(
      charger_et_fusionner(db_config, chemin_csv),
      error = function(e) e
    )
    if (inherits(resultat_chargement, "error")) {
      donnees$statut_chargement <- "erreur"
      donnees$message_chargement <- conditionMessage(resultat_chargement)
      shiny::showNotification(
        paste("Erreur de collecte :", conditionMessage(resultat_chargement)),
        type = "error", duration = 10, session = session
      )
      return(invisible(FALSE))
    }

    charge <- tryCatch(srv_extraire_chargement(resultat_chargement), error = function(e) e)
    if (inherits(charge, "error")) {
      donnees$statut_chargement <- "erreur"
      donnees$message_chargement <- conditionMessage(charge)
      shiny::showNotification(
        paste("Chargement impossible :", conditionMessage(charge)),
        type = "error", duration = 10, session = session
      )
      return(invisible(FALSE))
    }

    donnees$sql_raw <- charge$sql_raw
    donnees$csv_raw <- charge$csv_raw
    donnees$merged <- charge$merged
    donnees$mode <- srv_mode_actif(charge$mode)
    donnees$statut_chargement <- charge$statut
    donnees$message_chargement <- charge$message

    # MySQL est connecté mais aucun CSV de mesures n'a encore été importé :
    # l'application reste utilisable et affiche un état d'attente.
    if (is.null(charge$merged)) {
      donnees$clean <- NULL
      donnees$log_exclusions <- NULL
      donnees$regles <- NULL
      donnees$statut_preparation <- "attente_csv"
      donnees$message_preparation <- charge$message
      shiny::showNotification(
        paste0("MySQL connecté — ", charge$message),
        type = "message", duration = 8, session = session
      )
      return(invisible(TRUE))
    }

    nom_preparation <- srv_nom_fonction_preparation()
    if (is.null(nom_preparation)) {
      donnees$statut_preparation <- "attente"
      donnees$message_preparation <- "Fonction nettoyer_donnees() / preparer_donnees() absente."
      shiny::showNotification(
        "Module en attente de livraison dans R/02_preparation.R",
        type = "warning", duration = 8, session = session
      )
      return(invisible(TRUE))
    }

    resultat_preparation <- tryCatch(
      do.call(nom_preparation, list(charge$merged)),
      error = function(e) e
    )
    if (inherits(resultat_preparation, "error")) {
      donnees$statut_preparation <- "erreur"
      donnees$message_preparation <- conditionMessage(resultat_preparation)
      shiny::showNotification(
        paste("Erreur de préparation :", conditionMessage(resultat_preparation)),
        type = "error", duration = 10, session = session
      )
      return(invisible(TRUE))
    }

    preparation <- tryCatch(srv_extraire_preparation(resultat_preparation), error = function(e) e)
    if (inherits(preparation, "error")) {
      donnees$statut_preparation <- "erreur"
      donnees$message_preparation <- conditionMessage(preparation)
      shiny::showNotification(
        paste("Préparation impossible :", conditionMessage(preparation)),
        type = "error", duration = 10, session = session
      )
      return(invisible(TRUE))
    }

    donnees$clean <- preparation$clean
    donnees$log_exclusions <- preparation$journal
    donnees$regles <- preparation$regles
    donnees$statut_preparation <- "ok"
    donnees$message_preparation <- NULL

    shiny::showNotification(
      paste0(
        "Données chargées et préparées — source : ", donnees$mode,
        " — fichier CSV actif : ", donnees$nom_fichier_csv
      ),
      type = "message", duration = 6, session = session
    )
    invisible(TRUE)
  }

  shiny::observeEvent(input$btn_charger_donnees, charger_pipeline(), ignoreInit = TRUE)
  shiny::observeEvent(
    input$fichier_csv_utilisateur,
    charger_pipeline(),
    ignoreInit = TRUE
  )

  # Chargement initial automatique. Il doit s'exécuter dans un contexte réactif :
  # un appel direct à input$ hors observe/reactive lève une erreur Shiny et
  # ferme la session (aucun résultat affiché).
  shiny::observeEvent(
    TRUE,
    charger_pipeline(),
    once = TRUE,
    ignoreInit = FALSE
  )

  # ===========================================================================
  # ONGLET 1 - SOURCES & FUSION
  # ===========================================================================
  output$badge_mode_donnees <- shiny::renderUI({
    if (!is.null(donnees$merged)) {
      return(shiny::tags$span(class = "badge-mode badge-mysql", shiny::icon("database"), donnees$mode))
    }
    if (!is.null(donnees$sql_raw)) {
      return(shiny::tags$span(class = "badge-mode badge-mysql", shiny::icon("database"), "MySQL connecté"))
    }
    if (identical(donnees$statut_chargement, "erreur")) {
      return(shiny::tags$span(class = "badge-mode", shiny::icon("triangle-exclamation"), "MySQL indisponible"))
    }
    libelle <- if (identical(donnees$statut_chargement, "attente")) "En attente R/01" else "En attente de données"
    shiny::tags$span(class = "badge-mode", shiny::icon("hourglass-half"), libelle)
  })

  output$bilan_jointure <- shiny::renderUI({
    if (is.null(donnees$merged)) {
      if (identical(donnees$statut_chargement, "attente")) return(srv_carte_attente("01_collecte_fusion.R"))
      if (identical(donnees$statut_chargement, "erreur")) {
        return(srv_carte_info("Chargement impossible", donnees$message_chargement, "triangle-exclamation"))
      }
      if (identical(donnees$statut_chargement, "attente_csv") || !is.null(donnees$sql_raw)) {
        n_profils <- if (is.null(donnees$sql_raw)) 0L else nrow(donnees$sql_raw)
        return(shiny::tagList(
          bslib::layout_column_wrap(
            width = 1 / 2,
            srv_carte_kpi(
              "Profils MySQL", srv_format_entier(n_profils),
              "Table etudiants lue depuis la base", "database"
            ),
            srv_carte_kpi(
              "Fichier de mesures", "En attente",
              "Importez un CSV de suivi pour lancer la fusion", "file-csv", "#fd7e14"
            )
          ),
          bslib::card(
            class = "mt-3",
            bslib::card_header(shiny::icon("hourglass-half"), "En attente du fichier de mesures"),
            bslib::card_body(
              shiny::p(
                srv_premier_non_null(
                  donnees$message_chargement,
                  "La connexion MySQL est établie. Importez un CSV de mesures."
                )
              ),
              shiny::p(
                class = "mb-0 text-muted",
                "Le CSV doit contenir ", shiny::tags$code("id_etudiant"),
                " et les colonnes ", shiny::tags$code("heures_etude"),
                ", ", shiny::tags$code("taux_presence"), ", ",
                shiny::tags$code("note_moyenne"), " et ", shiny::tags$code("resultat"),
                ". Il sera fusionné avec les profils MySQL par ",
                shiny::tags$code("inner_join"), "."
              )
            )
          )
        ))
      }
      return(srv_carte_info("Aucune donnée chargée", "Lancez le chargement pour afficher le bilan de la jointure."))
    }

    n_sql <- if (is.null(donnees$sql_raw)) 0L else nrow(donnees$sql_raw)
    n_csv <- if (is.null(donnees$csv_raw)) 0L else nrow(donnees$csv_raw)
    n_merged <- nrow(donnees$merged)
    ids_sql <- srv_ids_uniques(donnees$sql_raw)
    ids_csv <- srv_ids_uniques(donnees$csv_raw)
    ids_csv_bruts <- if (is.null(donnees$csv_raw) || !"id_etudiant" %in% names(donnees$csv_raw)) {
      character(0)
    } else {
      trimws(as.character(donnees$csv_raw$id_etudiant))
    }
    ids_csv_bruts <- ids_csv_bruts[!is.na(ids_csv_bruts) & nzchar(ids_csv_bruts)]
    n_doublons_csv <- sum(duplicated(toupper(ids_csv_bruts)))
    n_sql_sans_csv <- length(setdiff(ids_sql, ids_csv))
    n_csv_sans_sql <- length(setdiff(ids_csv, ids_sql))
    csv_complet_mode <- identical(donnees$statut_chargement, "csv_complet")
    pertes <- if (csv_complet_mode) {
      "CSV complet importé : les profils et les mesures proviennent du même fichier, aucune jointure n'est nécessaire."
    } else if (n_sql_sans_csv + n_csv_sans_sql == 0) {
      "Aucune perte de correspondance : tous les identifiants sont présents dans les deux sources."
    } else {
      sprintf("%d identifiant(s) MySQL et %d identifiant(s) CSV sans correspondance ont été écartés.", n_sql_sans_csv, n_csv_sans_sql)
    }

    shiny::tagList(
      bslib::layout_column_wrap(
        width = 1 / 3,
        srv_carte_kpi("Lignes profils", srv_format_entier(n_sql), "Table etudiants MySQL", "database"),
        srv_carte_kpi(
          "Lignes CSV", srv_format_entier(n_csv),
          paste0("Fichier : ", donnees$nom_fichier_csv), "file-csv"
        ),
        srv_carte_kpi(
          if (csv_complet_mode) "Lignes analysées" else "Lignes après fusion",
          srv_format_entier(n_merged),
          if (csv_complet_mode) "Jeu complet importé" else "Identifiants communs (avant nettoyage)",
          "link", "#198754"
        )
      ),
      bslib::card(
        class = "mt-3",
        bslib::card_header(shiny::icon("circle-info"), "Justification de la jointure"),
        bslib::card_body(
          shiny::p(
            if (csv_complet_mode) {
              paste0(
                "Le fichier importé contient à la fois le profil et les mesures : ",
                "il est utilisé directement, sans jointure supplémentaire."
              )
            } else {
              paste0(
                "La jointure inner_join sur id_etudiant ne conserve que les étudiants ",
                "présents simultanément dans la base de profils MySQL et dans le CSV. ",
                "Elle évite les valeurs manquantes structurelles et garantit que chaque ",
                "ligne analysée dispose à la fois du profil de l'étudiant et de ses ",
                "mesures d'étude et de résultats."
              )
            }
          ),
          shiny::tags$ul(
            shiny::tags$li(
              shiny::tags$strong("Fichier CSV actif : "),
              donnees$nom_fichier_csv
            ),
            shiny::tags$li(sprintf("%d lignes de profils MySQL et %d lignes CSV produisent %d lignes après fusion.", n_sql, n_csv, n_merged)),
            shiny::tags$li(pertes),
            shiny::tags$li(sprintf(
              "Doublons d'identifiant dans le CSV : %d ; ils sont supprimés et journalisés lors de l'étape de préparation.",
              n_doublons_csv
            ))
          )
        )
      )
    )
  })

  output$table_sql_brute <- DT::renderDT(srv_table_dt(donnees$sql_raw, "Aucune table MySQL disponible."))
  output$table_csv_brute <- DT::renderDT(srv_table_dt(donnees$csv_raw, "Aucune table CSV disponible."))
  output$table_fusionnee <- DT::renderDT(srv_table_dt(donnees$merged, "Aucune table fusionnée disponible."))

  # ===========================================================================
  # ONGLET 2 - PRÉPARATION & QUALITÉ
  # ===========================================================================
  output$kpi_preparation <- shiny::renderUI({
    if (is.null(donnees$merged)) {
      if (identical(donnees$statut_chargement, "attente")) return(srv_carte_attente("01_collecte_fusion.R"))
      if (identical(donnees$statut_chargement, "erreur")) {
        return(srv_carte_info("Chargement impossible", donnees$message_chargement, "triangle-exclamation"))
      }
      if (identical(donnees$statut_chargement, "attente_csv")) {
        return(srv_carte_info(
          "En attente du fichier de mesures",
          "MySQL est connecté. Importez un CSV de suivi pour lancer la préparation et le contrôle qualité.",
          "hourglass-half"
        ))
      }
      return(srv_carte_info("Préparation en attente", "Chargez les données avant de consulter les indicateurs."))
    }

    if (is.null(donnees$clean)) {
      if (identical(donnees$statut_preparation, "attente")) return(srv_carte_attente("02_preparation.R"))
      if (identical(donnees$statut_preparation, "erreur")) {
        return(srv_carte_info("Préparation impossible", donnees$message_preparation, "triangle-exclamation"))
      }
      return(srv_carte_info("Préparation en attente", "Le jeu de données nettoyé n'est pas encore disponible."))
    }

    n_initiales <- nrow(donnees$merged)
    n_exploitables <- nrow(donnees$clean)
    n_exclues <- max(0L, n_initiales - n_exploitables)
    seuil_atteint <- n_exploitables >= 200

    bslib::layout_column_wrap(
      width = 1 / 3,
      srv_carte_kpi("Observations initiales", srv_format_entier(n_initiales), "Après fusion MySQL x CSV", "database"),
      srv_carte_kpi("Observations exclues", srv_format_entier(n_exclues), "Détail dans le journal des exclusions", "filter", "#dc3545"),
      srv_carte_kpi(
        "Observations exploitables (≥ 200)", srv_format_entier(n_exploitables),
        shiny::span(
          class = if (seuil_atteint) "badge text-bg-success" else "badge text-bg-warning",
          if (seuil_atteint) "Seuil requis ≥ 200 : atteint" else "Seuil requis ≥ 200 : non atteint"
        ),
        "circle-check", if (seuil_atteint) "#198754" else "#fd7e14"
      )
    )
  })

  output$table_regles_nettoyage <- DT::renderDT({
    message_vide <- if (is.null(donnees$regles) && identical(donnees$statut_preparation, "attente")) {
      "Module en attente de livraison dans R/02_preparation.R."
    } else {
      "Aucune règle de nettoyage disponible."
    }
    srv_table_dt(donnees$regles, message_vide)
  })

  output$table_journal_exclusions <- DT::renderDT({
    message_vide <- if (is.null(donnees$log_exclusions) && identical(donnees$statut_preparation, "attente")) {
      "Module en attente de livraison dans R/02_preparation.R."
    } else {
      "Aucune exclusion : toutes les observations sont exploitables."
    }
    srv_table_dt(donnees$log_exclusions, message_vide)
  })

  output$table_donnees_clean <- DT::renderDT({
    message_vide <- if (is.null(donnees$clean) && identical(donnees$statut_preparation, "attente")) {
      "Module en attente de livraison dans R/02_preparation.R."
    } else {
      "Aucun jeu de données nettoyé disponible."
    }
    srv_table_dt(donnees$clean, message_vide)
  })

  # ===========================================================================
  # ONGLET 3 - EXPLORATION DESCRIPTIVE
  # ===========================================================================
  # Bornes du slider d'heures calculées à partir du jeu nettoyé.
  bornes_heures <- shiny::reactive({
    df <- donnees$clean
    if (is.null(df) || !is.data.frame(df) || !"heures_etude" %in% names(df)) {
      return(c(0, 80))
    }
    valeurs <- suppressWarnings(as.numeric(as.character(df$heures_etude)))
    valeurs <- valeurs[!is.na(valeurs)]
    if (length(valeurs) == 0) return(c(0, 80))
    bornes <- range(valeurs)
    if (bornes[1] == bornes[2]) bornes[2] <- bornes[1] + 1
    c(floor(bornes[1]), ceiling(bornes[2]))
  })

  # Les choix des filtres proviennent des valeurs distinctes réellement
  # présentes dans la table MySQL (sql_raw), et non de listes codées en dur.
  shiny::observeEvent(donnees$sql_raw, {
    table <- donnees$sql_raw
    srv_maj_filtre(
      session, "filtre_filiere",
      srv_valeurs_distinctes(table, "filiere"), "Toutes",
      shiny::isolate(input$filtre_filiere)
    )
    srv_maj_filtre(
      session, "filtre_genre",
      srv_valeurs_distinctes(table, "genre"), "Tous",
      shiny::isolate(input$filtre_genre)
    )
    srv_maj_filtre(
      session, "filtre_boursier",
      srv_valeurs_distinctes(table, "boursier"), "Tous",
      shiny::isolate(input$filtre_boursier)
    )
  }, ignoreNULL = TRUE)

  # Le slider s'adapte aux heures réellement observées dans les données.
  shiny::observeEvent(donnees$clean, {
    bornes <- bornes_heures()
    shiny::updateSliderInput(
      session, "filtre_heures",
      min = bornes[1], max = bornes[2], value = bornes
    )
  }, ignoreNULL = TRUE, ignoreInit = TRUE)

  data_filtree <- shiny::reactive({
    df <- donnees$clean
    if (is.null(df) || !is.data.frame(df)) return(NULL)

    filiere <- input$filtre_filiere
    if (!is.null(filiere) && !identical(filiere, "Toutes") && "filiere" %in% names(df)) {
      df <- df[!is.na(df$filiere) & as.character(df$filiere) == filiere, , drop = FALSE]
    }

    genre <- input$filtre_genre
    if (!is.null(genre) && !identical(genre, "Tous") && "genre" %in% names(df)) {
      df <- df[!is.na(df$genre) & as.character(df$genre) == genre, , drop = FALSE]
    }

    boursier <- input$filtre_boursier
    if (!is.null(boursier) && !identical(boursier, "Tous") && "boursier" %in% names(df)) {
      df <- df[!is.na(df$boursier) & as.character(df$boursier) == boursier, , drop = FALSE]
    }

    heures <- input$filtre_heures
    if (!is.null(heures) && length(heures) == 2 && "heures_etude" %in% names(df)) {
      heures_num <- suppressWarnings(as.numeric(as.character(df$heures_etude)))
      df <- df[!is.na(heures_num) & heures_num >= heures[1] & heures_num <= heures[2], , drop = FALSE]
    }

    df
  })

  shiny::observeEvent(input$btn_reset_filtres, {
    srv_maj_filtre(
      session, "filtre_filiere",
      srv_valeurs_distinctes(donnees$sql_raw, "filiere"), "Toutes"
    )
    srv_maj_filtre(
      session, "filtre_genre",
      srv_valeurs_distinctes(donnees$sql_raw, "genre"), "Tous"
    )
    srv_maj_filtre(
      session, "filtre_boursier",
      srv_valeurs_distinctes(donnees$sql_raw, "boursier"), "Tous"
    )
    bornes <- bornes_heures()
    shiny::updateSliderInput(
      session, "filtre_heures",
      min = bornes[1], max = bornes[2], value = bornes
    )
  })

  output$kpi_descriptifs <- shiny::renderUI({
    if (is.null(donnees$clean)) {
      if (identical(donnees$statut_preparation, "attente")) return(srv_carte_attente("02_preparation.R"))
      if (identical(donnees$statut_chargement, "attente_csv")) {
        return(srv_carte_info(
          "En attente du fichier de mesures",
          "MySQL est connecté. Importez un CSV de suivi pour afficher l'exploration descriptive.",
          "hourglass-half"
        ))
      }
      return(srv_carte_info("Données non disponibles", "Le jeu de données nettoyé doit être disponible avant l'exploration descriptive."))
    }
    if (!srv_fonction_disponible("calculer_indicateurs")) return(srv_carte_attente("03_descriptif.R"))

    df <- data_filtree()
    if (is.null(df) || nrow(df) == 0) {
      return(srv_carte_info("Aucune observation", "Aucune donnée ne correspond aux filtres sélectionnés.", "filter-circle-xmark"))
    }

    resultat <- tryCatch(calculer_indicateurs(df), error = function(e) e)
    if (inherits(resultat, "error")) {
      return(srv_carte_info("Calcul indisponible", conditionMessage(resultat), "triangle-exclamation"))
    }

    specifications <- list(
      list(noms = c("n_etudiants", "effectif", "n"), titre = "Étudiants analysés", icone = "users", accent = "#2c7fb8"),
      list(noms = c("heures_etude_moyennes", "heures_etude_moyenne", "moyenne_heures_etude", "moyenne_heures"), titre = "Heures d'étude moyennes", icone = "clock", accent = "#6f42c1", suffixe = " h"),
      list(noms = c("note_moyenne_globale", "note_moyenne", "moyenne_note"), titre = "Note moyenne", icone = "graduation-cap", accent = "#198754", suffixe = " /20"),
      list(noms = c("taux_reussite", "taux_reussite_pct", "taux_succes"), titre = "Taux de réussite", icone = "chart-line", accent = "#fd7e14", suffixe = " %"),
      list(noms = c("correlation_heures_note", "correlation", "cor"), titre = "Corrélation heures / note", icone = "link", accent = "#dc3545")
    )

    cartes <- list()
    for (specification in specifications) {
      valeur <- srv_valeur_indicateur(resultat, specification$noms)
      if (!is.null(valeur)) {
        suffixe <- srv_premier_non_null(specification$suffixe, "")
        cartes[[length(cartes) + 1]] <- srv_carte_kpi(
          specification$titre, paste0(srv_format_valeur(valeur), suffixe), NULL,
          specification$icone, specification$accent
        )
      }
    }

    if (length(cartes) == 0) {
      tableau <- srv_extraire_table_indicateurs(resultat)
      if (!is.null(tableau) && nrow(tableau) > 0 && ncol(tableau) >= 2) {
        for (i in seq_len(min(4, nrow(tableau)))) {
          cartes[[length(cartes) + 1]] <- srv_carte_kpi(
            as.character(tableau[[1]][i]), srv_format_valeur(tableau[[2]][i]),
            NULL, "chart-simple", "#2c7fb8"
          )
        }
      }
    }

    if (length(cartes) == 0) {
      return(srv_carte_info("Indicateurs indisponibles", "La fonction calculer_indicateurs() n'a renvoyé aucun indicateur exploitable."))
    }
    do.call(bslib::layout_column_wrap, c(list(width = 1 / 3), cartes))
  })

  output$table_indicateurs <- DT::renderDT({
    if (!srv_fonction_disponible("calculer_indicateurs")) {
      return(srv_table_dt(NULL, "Module en attente de livraison dans R/03_descriptif.R."))
    }
    df <- data_filtree()
    if (is.null(df) || nrow(df) == 0) {
      return(srv_table_dt(NULL, "Aucune donnée ne correspond aux filtres sélectionnés."))
    }
    resultat <- tryCatch(calculer_indicateurs(df), error = function(e) e)
    if (inherits(resultat, "error")) {
      return(srv_table_dt(NULL, paste("Calcul indisponible :", conditionMessage(resultat))))
    }
    srv_table_dt(srv_extraire_table_indicateurs(resultat), "Aucun indicateur disponible.")
  })

  graphique_descriptif <- function(type) {
    shiny::validate(shiny::need(
      srv_fonction_disponible("generer_graphique_descriptif"),
      "Module en attente de livraison dans R/03_descriptif.R."
    ))
    df <- data_filtree()
    shiny::validate(shiny::need(
      !is.null(df) && nrow(df) > 0,
      "Aucune donnée ne correspond aux filtres sélectionnés."
    ))
    objet <- tryCatch(generer_graphique_descriptif(df, type), error = function(e) e)
    # shiny::need() evalue son message avant de tester la condition (shiny >= 1.4) :
    # conditionMessage() ne doit donc etre appele que sur une vraie erreur, sinon
    # il est applique au ggplot et leve une erreur de methode S3/S7.
    if (inherits(objet, "error")) {
      shiny::validate(shiny::need(
        FALSE,
        paste("Graphique indisponible :", conditionMessage(objet))
      ))
    }
    graphique <- srv_convertir_graphique(objet)
    shiny::validate(shiny::need(
      !is.null(graphique),
      "Format de graphique non reconnu (ggplot2 ou plotly attendu)."
    ))
    graphique
  }

  output$plot_dist_heures <- plotly::renderPlotly(graphique_descriptif("dist"))
  output$plot_boxplot_notes <- plotly::renderPlotly(graphique_descriptif("boxplot"))
  output$plot_scatter_regression <- plotly::renderPlotly(graphique_descriptif("scatter"))

  # ===========================================================================
  # ONGLET 4 - INFÉRENCE STATISTIQUE
  # ===========================================================================
  formater_champ <- function(x) {
    if (is.null(x) || length(x) == 0) return("—")
    if (length(x) == 1) return(srv_format_valeur(x))
    paste(vapply(x, srv_format_valeur, character(1)), collapse = " ; ")
  }

  formater_p <- function(x) {
    if (is.null(x) || length(x) == 0) return("—")
    valeur <- suppressWarnings(as.numeric(x[[1]]))
    if (is.na(valeur)) return(srv_format_valeur(x))
    if (valeur < 0.001) return("< 0,001")
    formatC(valeur, format = "f", digits = 4, decimal.mark = ",")
  }

  res_inference <- shiny::eventReactive(
    input$btn_lancer_inference,
    {
      shiny::req(donnees$clean)

      if (!exists("executer_inference", mode = "function")) {
        shiny::showNotification(
          "Module R/04_inference.R en attente de livraison",
          type = "warning", duration = 8, session = session
        )
        return(NULL)
      }

      tryCatch(
        executer_inference(
          data = donnees$clean,
          analyse = input$choix_analyse_inf,
          alpha = input$seuil_alpha,
          var_khi2 = input$var_khi2
        ),
        error = function(e) {
          shiny::showNotification(
            paste("Erreur d'inférence :", conditionMessage(e)),
            type = "error", duration = 10, session = session
          )
          NULL
        }
      )
    },
    ignoreNULL = FALSE
  )

  output$carte_protocole_test <- shiny::renderUI({
    res <- res_inference()
    if (is.null(res)) {
      return(srv_carte_info(
        "Protocole du test",
        "Lancez l'analyse pour afficher la question, les hypothèses et la méthode.",
        "flask-vial"
      ))
    }

    bslib::card(
      bslib::card_header(shiny::icon("flask-vial"), "Protocole du test"),
      bslib::card_body(
        shiny::p(shiny::strong("Question : "), formater_champ(res$question)),
        shiny::p(shiny::strong("H0 : "), formater_champ(res$h0)),
        shiny::p(shiny::strong("H1 : "), formater_champ(res$h1)),
        shiny::p(class = "mb-0", shiny::strong("Méthode : "), formater_champ(res$methode))
      )
    )
  })

  output$carte_conditions_test <- shiny::renderUI({
    res <- res_inference()
    if (is.null(res)) {
      return(srv_carte_info(
        "Conditions d'application",
        "Les conditions seront vérifiées par R/04_inference.R après lancement du test.",
        "circle-check"
      ))
    }

    bslib::card(
      class = if (isFALSE(res$conditions_ok)) "alerte-condition" else NULL,
      bslib::card_header(shiny::icon("circle-check"), "Conditions d'application"),
      bslib::card_body(
        shiny::p(class = "mb-0", formater_champ(res$detail_conditions))
      )
    )
  })

  output$carte_decision_test <- shiny::renderUI({
    res <- res_inference()
    if (is.null(res)) {
      return(srv_carte_info(
        "Décision statistique",
        "Lancez l'analyse pour afficher la statistique, la p-value et la décision.",
        "gavel"
      ))
    }

    seuil_utilise <- suppressWarnings(as.numeric(
      srv_premier_non_null(input$seuil_alpha, 0.05)
    ))
    if (is.na(seuil_utilise) || seuil_utilise <= 0 || seuil_utilise >= 1) seuil_utilise <- 0.05
    libelle_ic <- paste0(
      "IC ", format(round(100 * (1 - seuil_utilise)), trim = TRUE), " % : "
    )

    bslib::card(
      class = if (isTRUE(res$rejet_h0)) "decision-rejet" else "decision-non-rejet",
      bslib::card_header(shiny::icon("gavel"), "Décision statistique"),
      bslib::card_body(
        shiny::p(shiny::strong("Statistique : "), formater_champ(res$statistique)),
        shiny::p(shiny::strong("p-value : "), formater_p(res$p_value)),
        shiny::p(shiny::strong(libelle_ic), formater_champ(res$ic_95)),
        shiny::p(shiny::strong("Décision : "), formater_champ(res$decision)),
        shiny::p(class = "mb-0", shiny::strong("Interprétation : "), formater_champ(res$interpretation))
      )
    )
  })

  output$plot_diagnostic_inference <- plotly::renderPlotly({
    res <- res_inference()
    shiny::validate(shiny::need(
      !is.null(res),
      "Lancez l'analyse pour afficher le diagnostic graphique."
    ))
    shiny::validate(shiny::need(
      !is.null(res$plot),
      "Aucun graphique de diagnostic fourni par R/04_inference.R."
    ))

    graphique <- srv_convertir_graphique(res$plot)
    shiny::validate(shiny::need(
      !is.null(graphique),
      "Le graphique doit être de classe plotly ou ggplot."
    ))
    graphique
  })

  # ===========================================================================
  # ONGLET 5 - RESTITUTION & EXPORTS
  # ===========================================================================
  output$dl_donnees_clean_csv <- shiny::downloadHandler(
    filename = function() {
      paste0("donnees_nettoyees_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      shiny::req(donnees$clean)
      tryCatch(
        exporter_csv_propre(donnees$clean, file),
        error = function(e) {
          shiny::showNotification(
            paste("Erreur lors de l'export CSV :", conditionMessage(e)),
            type = "error", duration = 10, session = session
          )
          stop(conditionMessage(e), call. = FALSE)
        }
      )
    }
  )

  output$dl_graphique_png <- shiny::downloadHandler(
    filename = function() {
      paste0("groupe13_graphique_", format(Sys.Date(), "%Y%m%d"), ".png")
    },
    content = function(file) {
      shiny::req(donnees$clean)
      tryCatch(
        exporter_graphique_png(
          data_filtree(),
          input$choix_graph_export,
          file
        ),
        error = function(e) {
          shiny::showNotification(
            paste("Erreur lors de l'export du graphique :", conditionMessage(e)),
            type = "error", duration = 10, session = session
          )
          stop(conditionMessage(e), call. = FALSE)
        }
      )
    }
  )

  output$dl_rapport_final <- shiny::downloadHandler(
    filename = function() {
      extension <- if (identical(tolower(input$format_rapport), "pdf")) "pdf" else "html"
      paste0("rapport_groupe13_", format(Sys.Date(), "%Y%m%d"), ".", extension)
    },
    content = function(file) {
      shiny::req(donnees$clean)
      tryCatch(
        compiler_rapport_synthetique(
          donnees$clean,
          donnees$log_exclusions,
          input$format_rapport,
          file
        ),
        error = function(e) {
          shiny::showNotification(
            paste("Erreur lors de la génération du rapport :", conditionMessage(e)),
            type = "error", duration = 10, session = session
          )
          stop(conditionMessage(e), call. = FALSE)
        }
      )
    }
  )
}
