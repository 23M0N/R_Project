# =============================================================================
# server.R - Logique serveur de l'application Shiny
# Projet : impact des heures d'étude sur les résultats des étudiants - Groupe 13
# =============================================================================
# Commit 3 : orchestration des onglets 1 et 2 (chargement / fusion / préparation).
# Le nettoyage et les règles viennent de R/02 (ou du mock de global.R).
# =============================================================================
# --- Helpers internes --------------------------------------------------------
srv_premier_non_null <- function(...) {
  for (valeur in list(...)) if (!is.null(valeur)) return(valeur)
  NULL
}
srv_format_entier <- function(x) {
  x <- suppressWarnings(as.integer(x))
  if (is.na(x)) x <- 0L
  formatC(x, format = "d", big.mark = " ")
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
# Accepte le data.frame du mock de global.R ou une liste avec $data / $merged
# (et éventuellement $sql_raw / $csv_raw / $mode).
srv_extraire_chargement <- function(resultat) {
  if (is.data.frame(resultat)) {
    fusion <- as.data.frame(resultat, stringsAsFactors = FALSE)
    sql_raw <- csv_raw <- NULL
    mode <- NULL
  } else if (is.list(resultat)) {
    fusion <- srv_premier_non_null(resultat$data, resultat$merged, resultat$donnees)
    if (is.null(fusion)) stop("charger_et_fusionner() n'a pas renvoyé de données.", call. = FALSE)
    fusion <- as.data.frame(fusion, stringsAsFactors = FALSE)
    sql_raw <- srv_normaliser_table(srv_premier_non_null(resultat$sql_raw, resultat$sql))
    csv_raw <- srv_normaliser_table(srv_premier_non_null(resultat$csv_raw, resultat$csv))
    mode <- srv_premier_non_null(resultat$mode, resultat$source)
  } else {
    stop("charger_et_fusionner() doit renvoyer un data.frame ou une liste.", call. = FALSE)
  }
  if (is.null(sql_raw)) sql_raw <- srv_sous_table(fusion, c("id_etudiant", "filiere", "genre", "boursier"))
  if (is.null(csv_raw)) csv_raw <- srv_sous_table(fusion, c("id_etudiant", "heures_etude", "taux_presence", "note_moyenne", "resultat"))
  list(sql_raw = sql_raw, csv_raw = csv_raw, merged = fusion, mode = mode)
}
# Détermine le mode actif : Simulation ou MySQL connecté.
srv_mode_actif <- function(mode_resultat = NULL) {
  if (!is.null(mode_resultat) && length(mode_resultat) > 0) {
    mode <- as.character(mode_resultat)[1]
    if (!is.na(mode)) {
      if (grepl("mysql|connect|base", tolower(mode))) return("MySQL connecté")
      if (grepl("simul|mock", tolower(mode))) return("Simulation")
      return(mode)
    }
  }
  simule <- exists("utiliser_donnees_simulees", mode = "logical", inherits = TRUE) &&
    isTRUE(get("utiliser_donnees_simulees", inherits = TRUE))
  if (simule) "Simulation" else "MySQL connecté"
}
# Accepte le data.frame du mock ou le format de nettoyer_donnees() : $data, $audit, $rejets.
srv_extraire_preparation <- function(resultat) {
  if (is.data.frame(resultat)) {
    return(list(clean = as.data.frame(resultat, stringsAsFactors = FALSE), journal = NULL, regles = NULL))
  }
  if (!is.list(resultat)) stop("preparer_donnees() doit renvoyer un data.frame ou une liste.", call. = FALSE)
  clean <- srv_premier_non_null(resultat$data, resultat$clean, resultat$donnees)
  if (is.null(clean)) stop("preparer_donnees() n'a pas renvoyé de jeu de données nettoyé.", call. = FALSE)
  list(
    clean = as.data.frame(clean, stringsAsFactors = FALSE),
    journal = srv_normaliser_table(srv_premier_non_null(resultat$rejets, resultat$journal)),
    regles = srv_normaliser_table(srv_premier_non_null(resultat$audit, resultat$regles))
  )
}
# --- Composants réutilisables ------------------------------------------------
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
    log_exclusions = NULL, regles = NULL, mode = "Simulation"
  )
  # --- Pipeline de chargement, fusion et préparation -------------------------
  charger_pipeline <- function() {
    tryCatch({
      charge <- srv_extraire_chargement(
        charger_et_fusionner(db_config, "../database/suivi_scolarite.csv")
      )
      preparation <- srv_extraire_preparation(preparer_donnees(charge$merged))
      donnees$sql_raw <- charge$sql_raw
      donnees$csv_raw <- charge$csv_raw
      donnees$merged <- charge$merged
      donnees$clean <- preparation$clean
      donnees$log_exclusions <- preparation$journal
      donnees$regles <- preparation$regles
      donnees$mode <- srv_mode_actif(charge$mode)
      shiny::showNotification("Données chargées et fusionnées avec succès", type = "message", duration = 5, session = session)
      invisible(TRUE)
    }, error = function(e) {
      shiny::showNotification(paste("Erreur lors du chargement :", conditionMessage(e)), type = "error", duration = 10, session = session)
      warning("charger_pipeline() : ", conditionMessage(e), call. = FALSE)
      invisible(FALSE)
    })
  }
  shiny::observeEvent(input$btn_charger_donnees, charger_pipeline(), ignoreInit = TRUE)
  charger_pipeline()
  # ===========================================================================
  # ONGLET 1 - SOURCES & FUSION
  # ===========================================================================
  output$badge_mode_donnees <- shiny::renderUI({
    simulation <- identical(donnees$mode, "Simulation")
    shiny::tags$span(
      class = paste("badge-mode", if (simulation) "badge-simulation" else "badge-mysql"),
      shiny::icon(if (simulation) "flask" else "database"),
      if (simulation) "Mode simulation" else "MySQL connecté"
    )
  })
  output$bilan_jointure <- shiny::renderUI({
    if (is.null(donnees$merged)) {
      return(bslib::card(bslib::card_body("Aucune donnée chargée pour le moment. Lancez le chargement.")))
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
      sprintf("%d identifiant(s) MySQL et %d identifiant(s) CSV sans correspondance ont été écartés.", n_sql_sans_csv, n_csv_sans_sql)
    }
    shiny::tagList(
      bslib::layout_column_wrap(
        width = 1 / 3,
        srv_carte_kpi("Lignes MySQL", srv_format_entier(n_sql), "Table source : profil étudiant", "database"),
        srv_carte_kpi("Lignes CSV", srv_format_entier(n_csv), "Table source : suivi académique", "file-csv"),
        srv_carte_kpi("Lignes après inner_join", srv_format_entier(n_merged), "Identifiants communs conservés", "link", "#198754")
      ),
      bslib::card(
        class = "mt-3",
        bslib::card_header(shiny::icon("circle-info"), "Justification de la jointure"),
        bslib::card_body(
          shiny::p(
            "La jointure ", shiny::tags$code("inner_join"), " sur ", shiny::tags$code("id_etudiant"),
            " ne conserve que les étudiants présents simultanément dans MySQL et dans le CSV. ",
            "Elle évite les valeurs manquantes structurelles et garantit que chaque ligne analysée ",
            "dispose à la fois du profil de l'étudiant et de ses mesures d'étude et de résultats."
          ),
          shiny::tags$ul(
            shiny::tags$li(sprintf("%d lignes MySQL et %d lignes CSV produisent %d lignes fusionnées.", n_sql, n_csv, n_merged)),
            shiny::tags$li(pertes),
            if (identical(donnees$mode, "Simulation")) {
              shiny::tags$li("Les tables MySQL et CSV affichées sont reconstituées à partir du jeu de données simulé de global.R.")
            }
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
      return(bslib::card(bslib::card_body("Les indicateurs de préparation apparaîtront après le chargement.")))
    }
    n_initiales <- nrow(donnees$merged)
    n_exploitables <- if (is.null(donnees$clean)) 0L else nrow(donnees$clean)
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
  output$table_regles_nettoyage <- DT::renderDT(srv_table_dt(donnees$regles, "Aucune règle de nettoyage disponible."))
  output$table_journal_exclusions <- DT::renderDT(srv_table_dt(donnees$log_exclusions, "Aucune exclusion : toutes les observations sont exploitables."))
  output$table_donnees_clean <- DT::renderDT(srv_table_dt(donnees$clean, "Aucun jeu de données nettoyé disponible."))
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
