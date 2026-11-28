library(shiny)

ui <- fluidPage(
  titlePanel("Projet R Shiny - Groupe 13"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("bins", "Nombre de barres :", min = 5, max = 50, value = 20)
    ),
    mainPanel(
      plotOutput("distPlot")
    )
  )
)

server <- function(input, output) {
  output$distPlot <- renderPlot({
    x <- faithful[, 2]
    bins <- seq(min(x), max(x), length.out = input$bins + 1)
    hist(x, breaks = bins, col = "#2c7fb8", border = "white",
         xlab = "Valeur", main = "Histogramme de test")
  })
}

shinyApp(ui = ui, server = server)
