# =============================================================================
# ui.R - Interface utilisateur de l'application Shiny
# Projet : impact des heures d'étude sur les résultats des étudiants
# Groupe 13 - CI1
# =============================================================================
# L'application est organisée en cinq espaces :
#   1. Sources & Fusion
#   2. Préparation & Qualité
#   3. Exploration Descriptive
#   4. Inférence Statistique
#   5. Restitution & Exports
#
# Les cartes KPI, les diagnostics de jointure et les résultats des tests sont
# rendus dynamiquement par server.R via les sorties uiOutput().
# =============================================================================

ui <- bslib::page_navbar(
  title = shiny::tagList(
    shiny::icon("chart-line"),
    " Heures d'étude & résultats — Groupe 13"
  ),
  window_title = "Heures d'étude et résultats — Groupe 13",
  theme = bslib::bs_theme(
    version = 5,
    bootswatch = "flatly"
  ),
  header = shiny::tags$head(
    shiny::tags$link(
      rel = "stylesheet",
      type = "text/css",
      href = "style.css"
    )
  ),
  fillable = FALSE,

  # ===========================================================================
  # 1. SOURCES & FUSION
  # ===========================================================================
  bslib::nav_panel(
    title = "1. Sources & Fusion",
    shiny::div(
      class = "tab-section",

      # Barre d'action : chargement MySQL + fusion du CSV
      bslib::card(
        class = "action-card mb-3",
        bslib::card_body(
          class = "d-flex flex-wrap justify-content-between align-items-center gap-3",
          shiny::div(
            shiny::h5(class = "mb-1", "Collecte et fusion des données"),
            shiny::p(
              class = "text-muted mb-0",
              "Chargez les données MySQL, fusionnez-les avec le fichier CSV ",
              "des étudiants via un inner_join sur id_etudiant."
            )
          ),
          shiny::div(
            class = "d-flex flex-wrap align-items-center gap-2",
            shiny::actionButton(
              inputId = "btn_charger_donnees",
              label = "Charger MySQL & Fusionner CSV",
              class = "btn-primary"
            ),
            shiny::uiOutput("badge_mode_donnees")
          )
        )
      ),

      # Cartes de diagnostic de la jointure
      shiny::div(
        class = "mb-3",
        shiny::uiOutput("bilan_jointure")
      ),

      # Aperçu des tables sources et de la table fusionnée
      bslib::navset_card_tab(
        title = "Aperçu des données sources et fusionnées",
        full_screen = TRUE,
        bslib::nav_panel(
          title = "MySQL (brut)",
          DT::DTOutput("table_sql_brute")
        ),
        bslib::nav_panel(
          title = "CSV (brut)",
          DT::DTOutput("table_csv_brute")
        ),
        bslib::nav_panel(
          title = "Fusion inner_join",
          DT::DTOutput("table_fusionnee")
        )
      )
    )
  ),

  # ===========================================================================
  # 2. PRÉPARATION & QUALITÉ
  # ===========================================================================
  bslib::nav_panel(
    title = "2. Préparation & Qualité",
    shiny::div(
      class = "tab-section",

      # Indicateurs du pipeline de préparation
      shiny::div(
        class = "mb-3",
        shiny::uiOutput("kpi_preparation")
      ),

      # Dictionnaire des règles et journal des exclusions
      bslib::layout_column_wrap(
        width = 1 / 2,
        bslib::card(
          bslib::card_header(
            shiny::icon("clipboard-list"),
            "Dictionnaire des règles de nettoyage"
          ),
          bslib::card_body(
            DT::DTOutput("table_regles_nettoyage")
          )
        ),
        bslib::card(
          bslib::card_header(
            shiny::icon("triangle-exclamation"),
            "Journal des exclusions"
          ),
          bslib::card_body(
            DT::DTOutput("table_journal_exclusions")
          )
        )
      ),

      # Aperçu du jeu de données nettoyé
      bslib::card(
        class = "mt-3",
        bslib::card_header(
          shiny::icon("table"),
          "Aperçu du jeu de données nettoyé"
        ),
        bslib::card_body(
          DT::DTOutput("table_donnees_clean")
        )
      )
    )
  ),

  # ===========================================================================
  # 3. EXPLORATION DESCRIPTIVE
  # ===========================================================================
  bslib::nav_panel(
    title = "3. Exploration Descriptive",
    bslib::layout_sidebar(
      fillable = FALSE,

      # Filtres d'exploration
      sidebar = bslib::sidebar(
        width = 320,
        title = "Filtres d'exploration",
        shiny::selectInput(
          inputId = "filtre_filiere",
          label = "Filière :",
          choices = c(
            "Toutes",
            "Génie Informatique",
            "Génie Industriel"
          ),
          selected = "Toutes"
        ),
        shiny::selectInput(
          inputId = "filtre_genre",
          label = "Genre :",
          choices = c("Tous", "Homme", "Femme"),
          selected = "Tous"
        ),
        shiny::selectInput(
          inputId = "filtre_boursier",
          label = "Statut boursier :",
          choices = c("Tous", "Oui", "Non"),
          selected = "Tous"
        ),
        shiny::sliderInput(
          inputId = "filtre_heures",
          label = "Plage d'heures d'étude / semaine :",
          min = 0,
          max = 30,
          value = c(0, 30),
          step = 1
        ),
        shiny::hr(),
        shiny::actionButton(
          inputId = "btn_reset_filtres",
          label = "Réinitialiser les filtres",
          class = "btn-outline-secondary btn-sm"
        )
      ),

      # KPI et tableau d'indicateurs
      shiny::div(
        class = "mb-3",
        shiny::uiOutput("kpi_descriptifs")
      ),
      bslib::card(
        bslib::card_header(
          shiny::icon("chart-bar"),
          "Indicateurs descriptifs"
        ),
        bslib::card_body(
          DT::DTOutput("table_indicateurs")
        )
      ),

      # Graphiques interactifs (plotly)
      bslib::layout_column_wrap(
        width = 1 / 2,
        class = "mt-3",
        bslib::card(
          bslib::card_header(
            shiny::icon("chart-column"),
            "Distribution des heures d'étude"
          ),
          bslib::card_body(
            plotly::plotlyOutput("plot_dist_heures", height = "360px")
          )
        ),
        bslib::card(
          bslib::card_header(
            shiny::icon("box"),
            "Notes selon le niveau d'étude hebdomadaire"
          ),
          bslib::card_body(
            plotly::plotlyOutput("plot_boxplot_notes", height = "360px")
          )
        )
      ),
      bslib::card(
        class = "mt-3",
        bslib::card_header(
          shiny::icon("chart-line"),
          "Nuage de points : note moyenne vs heures d'étude"
        ),
        bslib::card_body(
          plotly::plotlyOutput("plot_scatter_regression", height = "430px")
        )
      )
    )
  ),

  # ===========================================================================
  # 4. INFÉRENCE STATISTIQUE
  # ===========================================================================
  bslib::nav_panel(
    title = "4. Inférence Statistique",
    bslib::layout_sidebar(
      fillable = FALSE,

      # Paramètres de l'analyse
      sidebar = bslib::sidebar(
        width = 340,
        title = "Paramètres du test",
        shiny::selectInput(
          inputId = "choix_analyse_inf",
          label = "Choisir l'analyse statistique :",
          choices = c(
            "1. Comparaison de moyennes (Admis vs Ajournés)",
            "2. ANOVA (Note selon niveau d'étude)",
            "3. Test du Khi-2 (Résultat vs Boursier / Filière)",
            "4. Régression linéaire (Note ~ Heures d'étude + Présence)"
          )
        ),
        shiny::conditionalPanel(
          condition = "input.choix_analyse_inf.indexOf('Khi-2') !== -1",
          shiny::selectInput(
            inputId = "var_khi2",
            label = "Variable qualitative à croiser :",
            choices = c("boursier", "filiere", "genre")
          )
        ),
        shiny::sliderInput(
          inputId = "seuil_alpha",
          label = "Seuil de significativité (α) :",
          min = 0.01,
          max = 0.10,
          value = 0.05,
          step = 0.01
        ),
        shiny::actionButton(
          inputId = "btn_lancer_inference",
          label = "Lancer / Actualiser le test",
          class = "btn-success w-100"
        )
      ),

      # Cartes produites par le serveur : protocole, conditions, décision
      shiny::div(
        class = "d-grid gap-3",
        shiny::uiOutput("carte_protocole_test"),
        shiny::uiOutput("carte_conditions_test"),
        shiny::uiOutput("carte_decision_test")
      ),

      # Graphique associé au test sélectionné
      bslib::card(
        class = "mt-3",
        bslib::card_header(
          shiny::icon("chart-line"),
          "Diagnostic graphique du test"
        ),
        bslib::card_body(
          plotly::plotlyOutput("plot_diagnostic_inference", height = "420px")
        )
      )
    )
  ),

  # ===========================================================================
  # 5. RESTITUTION & EXPORTS
  # ===========================================================================
  bslib::nav_panel(
    title = "5. Restitution & Exports",
    shiny::div(
      class = "tab-section",
      shiny::p(
        class = "text-muted",
        "Exportez le jeu de données préparé, les graphiques ou le rapport ",
        "synthétique de l'étude."
      ),

      bslib::layout_column_wrap(
        width = 1 / 3,

        # Export des données nettoyées
        bslib::card(
          bslib::card_header(
            shiny::icon("table"),
            "Données préparées"
          ),
          bslib::card_body(
            shiny::p(
              class = "text-muted small",
              "Téléchargez le jeu de données nettoyé et enrichi des ",
              "variables dérivées au format CSV."
            ),
            shiny::downloadButton(
              outputId = "dl_donnees_clean_csv",
              label = "Télécharger le jeu nettoyé (.csv)",
              class = "btn-primary"
            )
          )
        ),

        # Export d'un graphique
        bslib::card(
          bslib::card_header(
            shiny::icon("image"),
            "Graphiques"
          ),
          bslib::card_body(
            shiny::selectInput(
              inputId = "choix_graph_export",
              label = "Graphique à exporter :",
              choices = c(
                "Distribution heures d'étude",
                "Boxplot notes par niveau",
                "Nuage de points & régression"
              )
            ),
            shiny::downloadButton(
              outputId = "dl_graphique_png",
              label = "Télécharger le graphique (.png)",
              class = "btn-info"
            )
          )
        ),

        # Génération du rapport final
        bslib::card(
          bslib::card_header(
            shiny::icon("file-lines"),
            "Rapport synthétique"
          ),
          bslib::card_body(
            shiny::radioButtons(
              inputId = "format_rapport",
              label = "Format du rapport :",
              choices = c("HTML" = "html", "PDF" = "pdf"),
              inline = TRUE
            ),
            shiny::downloadButton(
              outputId = "dl_rapport_final",
              label = "Générer et télécharger le rapport",
              class = "btn-success"
            )
          )
        )
      )
    )
  ),

  # Pied de page institutionnel
  footer = shiny::div(
    class = "app-footer text-center text-muted small py-3",
    "Groupe 13 — CI1 · Projet R / Shiny · ",
    "L'impact des heures d'étude sur les résultats des étudiants"
  )
)
