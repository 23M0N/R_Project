library(shiny)
library(dplyr)
library(ggplot2)

data <- read.csv(
  "../data/donnees_fusionnees_nettoyees.csv",
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
)

ui <- fluidPage(
  
  titlePanel("StudyTime - Exploration"),
  
  fluidRow(
 
    column(
      width = 4,
      
      wellPanel(
        selectInput(
          "resultat",
          "Résultat académique",
          choices = c("Tous", "Validé", "Rattrapage")
        ),
        
        selectInput(
          "graphique",
          "Choisir une visualisation",
          choices = c(
            "Histogramme",
            "Boxplot",
            "Nuage de points",
            "Analyse de l'assiduité"
          )
        ),
        
        hr(),
        
        h3("Indicateurs statistiques"),
        tableOutput("indicateurs")
      )
    ),

    column(
      width = 8,
      
      h3("Visualisation"),
      
      plotOutput(
        "visualisation",
        height = "450px"
      )
    )
  ),
  
  hr(),

  fluidRow(
    column(
      width = 12,
      
      h3("Données des étudiants"),
      tableOutput("tableau")
    )
  )
)

server <- function(input, output, session) {
  
  donnees_filtrees <- reactive({
    
    if (input$resultat == "Tous") {
      data
    } else {
      data %>%
        filter(resultat == input$resultat)
    }
    
  })
  
  output$tableau <- renderTable({
    donnees_filtrees()
  })
  
  output$indicateurs <- renderTable({
    
    d <- donnees_filtrees()
    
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
        mean(d$note_moyenne, na.rm = TRUE),
        mean(d$heures_etude, na.rm = TRUE),
        mean(d$resultat == "Validé", na.rm = TRUE) * 100,
        mean(d$taux_presence, na.rm = TRUE),
        sd(d$note_moyenne, na.rm = TRUE)
      ), 2)
    )
    
  }, na = "Non applicable")
  

  
  output$visualisation <- renderPlot({
    
    d <- donnees_filtrees()
    
    validate(
      need(nrow(d) > 0, "Aucune donnée disponible.")
    )

    
    if (input$graphique == "Histogramme") {
      
      ggplot(d, aes(x = note_moyenne)) +
        geom_histogram(
          binwidth = 1,
          fill = "steelblue",
          color = "white"
        ) +
        labs(
          title = "Distribution des notes",
          x = "Note moyenne",
          y = "Nombre d'étudiants"
        ) +
        theme_minimal()
      
 
      
    } else if (input$graphique == "Boxplot") {
      
      ggplot(d, aes(x = resultat,
                    y = note_moyenne,
                    fill = resultat)) +
        geom_boxplot() +
        labs(
          title = "Distribution des notes selon le résultat",
          x = "Résultat académique",
          y = "Note moyenne"
        ) +
        theme_minimal()
      

      
    } else if (input$graphique == "Nuage de points") {
      
      ggplot(d, aes(x = heures_etude,
                    y = note_moyenne)) +
        geom_point(color = "steelblue", alpha = 0.7) +
        geom_smooth(
          method = "lm",
          formula = y ~ x,
          color = "red"
        ) +
        labs(
          title = "Relation entre temps d'étude et notes",
          x = "Heures d'étude",
          y = "Note moyenne"
        ) +
        theme_minimal()
      

      
    } else if (input$graphique == "Analyse de l'assiduité") {
      
      analyse_assiduite <- d %>%
        group_by(niveau_assiduite) %>%
        summarise(
          nombre_etudiants = n(),
          moyenne_notes = mean(
            note_moyenne,
            na.rm = TRUE
          ),
          .groups = "drop"
        )
      
      ggplot(
        analyse_assiduite,
        aes(
          x = niveau_assiduite,
          y = moyenne_notes,
          fill = niveau_assiduite
        )
      ) +
        geom_col(width = 0.6) +
        geom_text(
          aes(label = round(moyenne_notes, 2)),
          vjust = -0.5
        ) +
        labs(
          title = "Notes moyennes selon le niveau d'assiduité",
          x = "Niveau d'assiduité",
          y = "Note moyenne (/20)"
        ) +
        scale_y_continuous(limits = c(0, 21)) +
        theme_minimal() +
        theme(legend.position = "none")
    }
    
  })
  
}

shinyApp(ui = ui, server = server)