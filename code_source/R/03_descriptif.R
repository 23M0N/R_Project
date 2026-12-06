
data <- read.csv(
  "data/donnees_fusionnees_nettoyees.csv",
  fileEncoding = "UTF-8",
  stringsAsFactors = FALSE
)


str(data)
unique(data$resultat)

indicateurs <- data.frame(
  
  nombre_etudiants = nrow(data),
  
  moyenne_notes = round(mean(data$note_moyenne), 2),
  
  mediane_notes = round(median(data$note_moyenne), 2),
  
  ecart_type_notes = round(sd(data$note_moyenne), 2),
  
  note_minimale = min(data$note_moyenne),
  
  note_maximale = max(data$note_moyenne),
  
  moyenne_heures = round(mean(data$heures_etude), 2),
  
  moyenne_presence = round(mean(data$taux_presence), 2),
  
  taux_reussite = round(
    mean(data$resultat == "Validé") * 100, 2
  ),
  
  moyenne_heures_valides = round(
    mean(data$heures_etude[data$resultat == "Validé"]), 2
  ),
  
  moyenne_heures_rattrapage = round(
    mean(data$heures_etude[data$resultat == "Rattrapage"]), 2
  )
)

View(indicateurs)
library(dplyr)
install.packages("dplyr")
analyse_resultat <- data %>%
  group_by(resultat) %>%
  summarise(
    nombre_etudiants = n(),
    moyenne_heures = mean(heures_etude),
    moyenne_notes = mean(note_moyenne),
    moyenne_presence = mean(taux_presence)
  )

View(analyse_resultat)
library(dplyr)
library(dplyr)

analyse_resultat <- data %>%
  group_by(resultat) %>%
  summarise(
    nombre_etudiants = n(),
    moyenne_heures = round(mean(heures_etude), 2),
    moyenne_notes = round(mean(note_moyenne), 2),
    moyenne_presence = round(mean(taux_presence), 2)
  )

View(analyse_resultat)
R.version.string
install.packages(
  c("dplyr", "ggplot2", "shiny"),
  repos = "https://cloud.r-project.org"
)
library(dplyr)
library(ggplot2)
library(shiny)
file.exists("data/donnees_fusionnees_nettoyees.csv")
library(dplyr)

analyse_assiduite <- data %>%
  group_by(niveau_assiduite) %>%
  summarise(
    nombre_etudiants = n(),
    moyenne_notes = mean(note_moyenne, na.rm = TRUE)
  )