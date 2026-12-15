# =============================================================================
# ui.R - Interface utilisateur de l'application Shiny
# StudyPulse Analytics - Temps d'étude & réussite académique
# =============================================================================
# Tous les inputId et outputId sont conservés à l'identique pour rester
# parfaitement compatible avec server.R.
# =============================================================================

# Contenu des onglets à hauteur naturelle : la page défile, pas les cartes.
sp_tab_body <- function(...) {
  bslib::card_body(..., fillable = FALSE, fill = FALSE)
}

ui <- bslib::page_navbar(
  title = shiny::tagList(
    shiny::span(class = "brand-mark", shiny::icon("heart-pulse")),
    shiny::span("StudyPulse Analytics")
  ),
  window_title = "StudyPulse Analytics — Temps d'étude & réussite",
  theme = bslib::bs_theme(
    version = 5,
    primary = "#2563EB",
    secondary = "#64748B",
    success = "#15803D",
    warning = "#D97706",
    danger = "#DC2626",
    bg = "#F4F6F9",
    fg = "#1E293B",
    base_font = bslib::font_collection(
      "Inter", "system-ui", "-apple-system", "Segoe UI", "sans-serif"
    ),
    heading_font = bslib::font_collection(
      "Inter", "system-ui", "-apple-system", "Segoe UI", "sans-serif"
    )
  ),
  header = shiny::tags$head(
    shiny::tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    shiny::tags$link(
      rel = "preconnect",
      href = "https://fonts.gstatic.com",
      crossorigin = ""
    ),
    shiny::tags$link(
      rel = "stylesheet",
      href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap"
    ),
    shiny::tags$link(rel = "stylesheet", type = "text/css", href = "style.css")
  ),
  fillable = FALSE,

  # ===========================================================================
  # SOURCES & INTÉGRATION
  # ===========================================================================
  bslib::nav_panel(
    title = "Sources & Intégration",
    icon = shiny::icon("database"),
    bslib::layout_sidebar(
      fillable = FALSE,
      sidebar = bslib::sidebar(
        width = 340,
        title = "Intégration des données",
        shiny::p(
          class = "sidebar-lead",
          "Profils MySQL + fichier CSV de mesures. Fusion et nettoyage automatiques."
        ),
        shiny::fileInput(
          inputId = "fichier_csv_utilisateur",
          label = "Fichier CSV de mesures",
          accept = c(
            "text/csv",
            "text/comma-separated-values",
            "text/plain",
            ".csv"
          ),
          buttonLabel = "IMPORTER",
          placeholder = "Aucun fichier sélectionné"
        ),
        shiny::div(
          class = "sidebar-note",
          shiny::tags$strong("Colonnes attendues"),
          shiny::tags$p(
            class = "mb-0",
            "id_etudiant, heures_etude, taux_presence, note_moyenne, resultat. ",
            "Les doublons et anomalies sont nettoyés automatiquement."
          )
        )
      ),
      shiny::div(
        class = "d-flex flex-column gap-3",
        shiny::uiOutput("bilan_jointure"),
        bslib::navset_card_pill(
          full_screen = FALSE,
          wrapper = sp_tab_body,
          bslib::nav_panel(
            title = "Profils (MySQL)",
            DT::DTOutput("table_sql_brute")
          ),
          bslib::nav_panel(
            title = "CSV brut",
            DT::DTOutput("table_csv_brute")
          ),
          bslib::nav_panel(
            title = "Fusion",
            DT::DTOutput("table_fusionnee")
          )
        )
      )
    )
  ),

  # ===========================================================================
  # QUALITÉ DES DONNÉES
  # ===========================================================================
  bslib::nav_panel(
    title = "Qualité des Données",
    icon = shiny::icon("filter"),
    bslib::layout_sidebar(
      fillable = FALSE,
      sidebar = bslib::sidebar(
        width = 340,
        title = "Contrôle qualité",
        shiny::p(
          class = "sidebar-lead",
          "Règles appliquées, exclusions et jeu de données prêt à l'analyse."
        )
      ),
      shiny::div(
        class = "d-flex flex-column gap-3",
        shiny::uiOutput("kpi_preparation"),
        bslib::navset_card_pill(
          full_screen = FALSE,
          wrapper = sp_tab_body,
          bslib::nav_panel(
            title = "Règles de nettoyage",
            DT::DTOutput("table_regles_nettoyage")
          ),
          bslib::nav_panel(
            title = "Journal des exclusions",
            DT::DTOutput("table_journal_exclusions")
          ),
          bslib::nav_panel(
            title = "Données nettoyées",
            DT::DTOutput("table_donnees_clean")
          )
        )
      )
    )
  ),

  # ===========================================================================
  # EXPLORATION
  # ===========================================================================
  bslib::nav_panel(
    title = "Exploration",
    icon = shiny::icon("chart-line"),
    bslib::layout_sidebar(
      fillable = FALSE,
      sidebar = bslib::sidebar(
        width = 340,
        title = "Filtres",
        shiny::p(
          class = "sidebar-lead",
          "Affinez les données nettoyées."
        ),
        shiny::selectInput(
          inputId = "filtre_filiere",
          label = "Filière",
          choices = "Toutes",
          selected = "Toutes"
        ),
        shiny::selectInput(
          inputId = "filtre_genre",
          label = "Genre",
          choices = "Tous",
          selected = "Tous"
        ),
        shiny::selectInput(
          inputId = "filtre_boursier",
          label = "Statut boursier",
          choices = "Tous",
          selected = "Tous"
        ),
        shiny::sliderInput(
          inputId = "filtre_heures",
          label = "Heures d'étude / semaine",
          min = 0,
          max = 80,
          value = c(0, 80),
          step = 1
        ),
        shiny::actionButton(
          inputId = "btn_reset_filtres",
          label = "Réinitialiser les filtres",
          class = "btn-outline-secondary w-100",
          icon = shiny::icon("rotate-left")
        )
      ),
      shiny::div(
        class = "d-flex flex-column gap-3",
        shiny::uiOutput("kpi_descriptifs"),
        bslib::navset_card_pill(
          full_screen = FALSE,
          wrapper = sp_tab_body,
          bslib::nav_panel(
            title = "Indicateurs",
            DT::DTOutput("table_indicateurs")
          ),
          bslib::nav_panel(
            title = "Distribution",
            plotly::plotlyOutput("plot_dist_heures", height = "380px")
          ),
          bslib::nav_panel(
            title = "Notes par niveau",
            plotly::plotlyOutput("plot_boxplot_notes", height = "380px")
          ),
          bslib::nav_panel(
            title = "Nuage de points",
            plotly::plotlyOutput("plot_scatter_regression", height = "380px")
          )
        )
      )
    )
  ),

  # ===========================================================================
  # INFÉRENCE STATISTIQUE
  # ===========================================================================
  bslib::nav_panel(
    title = "Inférence Statistique",
    icon = shiny::icon("flask"),
    bslib::layout_sidebar(
      fillable = FALSE,
      sidebar = bslib::sidebar(
        width = 340,
        title = "Paramètres du test",
        shiny::p(
          class = "sidebar-lead",
          "Choisissez l'analyse et le seuil de significativité."
        ),
        shiny::selectInput(
          inputId = "choix_analyse_inf",
          label = "Analyse statistique",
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
            label = "Variable qualitative à croiser",
            choices = c("boursier", "filiere", "genre")
          )
        ),
        shiny::sliderInput(
          inputId = "seuil_alpha",
          label = "Seuil de significativité (α)",
          min = 0.01,
          max = 0.10,
          value = 0.05,
          step = 0.01
        ),
        shiny::actionButton(
          inputId = "btn_lancer_inference",
          label = "Lancer l'analyse",
          class = "btn-success w-100",
          icon = shiny::icon("play")
        )
      ),
      shiny::div(
        class = "inference-flow",
        shiny::uiOutput("carte_protocole_test"),
        shiny::uiOutput("carte_conditions_test"),
        bslib::card(
          class = "inference-graph-card",
          bslib::card_header(shiny::icon("chart-line"), "3. Graphique"),
          bslib::card_body(
            plotly::plotlyOutput(
              "plot_diagnostic_inference",
              height = "420px"
            )
          )
        ),
        shiny::uiOutput("carte_decision_test")
      )
    )
  ),

  # ===========================================================================
  # EXPORTS & RAPPORT
  # ===========================================================================
  bslib::nav_panel(
    title = "Exports & Rapport",
    icon = shiny::icon("file-export"),
    shiny::div(
      class = "exports-shell",
      shiny::div(
        class = "exports-head",
        shiny::h3("Téléchargez vos livrables"),
        shiny::p(
          "Exportez le jeu de données préparé, un graphique de synthèse ",
          "ou le rapport complet de l'étude."
        )
      ),
      bslib::layout_column_wrap(
        width = 1 / 3,
        class = "exports-grid",
        bslib::card(
          bslib::card_header(
            shiny::icon("table"),
            "Données préparées"
          ),
          bslib::card_body(
            shiny::p(
              class = "text-muted small",
              "Jeu de données nettoyé et enrichi des variables dérivées, ",
              "au format CSV UTF-8."
            ),
            shiny::downloadButton(
              outputId = "dl_donnees_clean_csv",
              label = "Télécharger le CSV",
              class = "btn-primary w-100"
            )
          )
        ),
        bslib::card(
          bslib::card_header(
            shiny::icon("image"),
            "Graphique de synthèse"
          ),
          bslib::card_body(
            shiny::selectInput(
              inputId = "choix_graph_export",
              label = "Graphique à exporter",
              choices = c(
                "Distribution heures d'étude",
                "Boxplot notes par niveau",
                "Nuage de points & régression"
              )
            ),
            shiny::downloadButton(
              outputId = "dl_graphique_png",
              label = "Télécharger le PNG",
              class = "btn-primary w-100"
            )
          )
        ),
        bslib::card(
          bslib::card_header(
            shiny::icon("file-lines"),
            "Rapport d'analyse"
          ),
          bslib::card_body(
            shiny::radioButtons(
              inputId = "format_rapport",
              label = "Format du rapport",
              choices = c("HTML" = "html", "PDF" = "pdf"),
              inline = TRUE
            ),
            shiny::downloadButton(
              outputId = "dl_rapport_final",
              label = "Télécharger le rapport",
              class = "btn-success w-100"
            )
          )
        )
      )
    )
  ),

  # Badge de mode placé discrètement à droite de la barre de navigation
  bslib::nav_spacer(),
  bslib::nav_item(
    shiny::div(
      class = "navbar-status",
      shiny::uiOutput("badge_mode_donnees")
    )
  ),

  footer = shiny::div(
    class = "app-footer",
    "StudyPulse Analytics — Analyse du temps d'étude et de la réussite académique"
  )
)
