# =============================================================================
# 03_module_exploration.R - Application d'exploration autonome (optionnelle)
# =============================================================================
# Ce fichier n'est PAS utilisé par l'application principale (global.R ne source
# que 03_descriptif.R). Il conserve le travail d'exploration sous forme de
# fonction sans aucune exécution au chargement.
#
# Pour lancer la démonstration autonome :
#   app <- creer_application_exploration(donnees_nettoyees)
#   shiny::runApp(app)
# =============================================================================

creer_application_exploration <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    stop("creer_application_exploration() attend un data.frame.", call. = FALSE)
  }

  ui <- shiny::fluidPage(
    shiny::titlePanel("StudyPulse - Exploration"),
    shiny::fluidRow(
      shiny::column(
        width = 4,
        shiny::wellPanel(
          shiny::selectInput(
            "resultat",
            "Résultat académique",
            choices = c("Tous", sort(unique(as.character(data$resultat))))
          ),
          shiny::selectInput(
            "graphique",
            "Choisir une visualisation",
            choices = c(
              "Histogramme",
              "Boxplot",
              "Nuage de points",
              "Analyse de l'assiduité"
            )
          ),
          shiny::hr(),
          shiny::h3("Indicateurs statistiques"),
          shiny::tableOutput("indicateurs")
        )
      ),
      shiny::column(
        width = 8,
        shiny::h3("Visualisation"),
        shiny::plotOutput("visualisation", height = "450px")
      )
    ),
    shiny::hr(),
    shiny::fluidRow(
      shiny::column(
        width = 12,
        shiny::h3("Données des étudiants"),
        shiny::tableOutput("tableau")
      )
    )
  )

  server <- function(input, output, session) {
    donnees_filtrees <- shiny::reactive({
      if (is.null(input$resultat) || identical(input$resultat, "Tous")) {
        data
      } else {
        data[as.character(data$resultat) == input$resultat, , drop = FALSE]
      }
    })

    output$tableau <- shiny::renderTable(donnees_filtrees())

    output$indicateurs <- shiny::renderTable({
      d <- donnees_filtrees()
      shiny::req(nrow(d) > 0)
      data.frame(
        Indicateur = c(
          "Nombre d'étudiants",
          "Moyenne des notes",
          "Moyenne des heures d'étude",
          "Taux de réussite (%)",
          "Moyenne du taux de présence (%)",
          "Écart-type des notes"
        ),
        Valeur = round(c(
          nrow(d),
          mean(as.numeric(d$note_moyenne), na.rm = TRUE),
          mean(as.numeric(d$heures_etude), na.rm = TRUE),
          mean(grepl("valid|admis", tolower(as.character(d$resultat))), na.rm = TRUE) * 100,
          mean(as.numeric(d$taux_presence), na.rm = TRUE),
          stats::sd(as.numeric(d$note_moyenne), na.rm = TRUE)
        ), 2)
      )
    }, na = "Non applicable")

    output$visualisation <- shiny::renderPlot({
      d <- donnees_filtrees()
      shiny::validate(shiny::need(nrow(d) > 0, "Aucune donnée disponible."))

      if (identical(input$graphique, "Histogramme")) {
        ggplot2::ggplot(d, ggplot2::aes(x = note_moyenne)) +
          ggplot2::geom_histogram(binwidth = 1, fill = "steelblue", color = "white") +
          ggplot2::labs(
            title = "Distribution des notes",
            x = "Note moyenne", y = "Nombre d'étudiants"
          ) +
          ggplot2::theme_minimal()
      } else if (identical(input$graphique, "Boxplot")) {
        ggplot2::ggplot(
          d,
          ggplot2::aes(x = resultat, y = note_moyenne, fill = resultat)
        ) +
          ggplot2::geom_boxplot() +
          ggplot2::labs(
            title = "Distribution des notes selon le résultat",
            x = "Résultat académique", y = "Note moyenne"
          ) +
          ggplot2::theme_minimal()
      } else if (identical(input$graphique, "Nuage de points")) {
        ggplot2::ggplot(d, ggplot2::aes(x = heures_etude, y = note_moyenne)) +
          ggplot2::geom_point(color = "steelblue", alpha = 0.7) +
          ggplot2::geom_smooth(method = "lm", formula = y ~ x, color = "red") +
          ggplot2::labs(
            title = "Relation entre temps d'étude et notes",
            x = "Heures d'étude", y = "Note moyenne"
          ) +
          ggplot2::theme_minimal()
      } else {
        analyse <- stats::aggregate(
          note_moyenne ~ niveau_assiduite,
          data = d,
          FUN = function(x) mean(as.numeric(x), na.rm = TRUE)
        )
        names(analyse)[2] <- "moyenne_notes"
        ggplot2::ggplot(
          analyse,
          ggplot2::aes(
            x = niveau_assiduite,
            y = moyenne_notes,
            fill = niveau_assiduite
          )
        ) +
          ggplot2::geom_col(width = 0.6) +
          ggplot2::geom_text(
            ggplot2::aes(label = round(moyenne_notes, 2)),
            vjust = -0.5
          ) +
          ggplot2::labs(
            title = "Notes moyennes selon le niveau d'assiduité",
            x = "Niveau d'assiduité", y = "Note moyenne (/20)"
          ) +
          ggplot2::scale_y_continuous(limits = c(0, 21)) +
          ggplot2::theme_minimal() +
          ggplot2::theme(legend.position = "none")
      }
    })
  }

  shiny::shinyApp(ui = ui, server = server)
}
