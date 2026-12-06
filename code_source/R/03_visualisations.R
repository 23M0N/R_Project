library(ggplot2)

data <- read.csv(
  "data/donnees_fusionnees_nettoyees.csv",
  fileEncoding = "UTF-8",
)

ggplot(data, aes(x = note_moyenne)) +
  geom_histogram(
    binwidth = 1,
    fill = "steelblue",
    color = "white"
  ) +
  labs(
    title = "Distribution des notes des étudiants",
    x = "Note moyenne (/20)",
    y = "Nombre d'étudiants"
  ) +
  theme_minimal()
ggplot(data, aes(
  x = resultat,
  y = heures_etude,
  fill = resultat
)) +
  geom_boxplot() +
  labs(
    title = "Heures d'étude selon le résultat académique",
    x = "Résultat académique",
    y = "Heures d'étude par semaine"
  ) +
  theme_minimal()
ggplot(data, aes(
  x = heures_etude,
  y = note_moyenne,
  color = resultat
)) +
  geom_point(alpha = 0.7, size = 2) +
  geom_smooth(method = "lm", se = FALSE, color = "black", group = 1) +
  labs(
    title = "Relation entre les heures d'étude et les notes",
    x = "Heures d'étude par semaine",
    y = "Note moyenne (/20)",
    color = "Résultat académique"
  ) +
  theme_minimal()
library(dplyr)



graphique_assiduite <- ggplot(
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

print(graphique_assiduite)
