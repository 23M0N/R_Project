# =============================================================================
# 03_visualisations.R - Graphiques descriptifs réutilisables
# =============================================================================
# Ce fichier est chargé automatiquement par Shiny : il ne doit rien exécuter
# au chargement. Les fonctions ci-dessous sont optionnelles ; l'application
# principale utilise generer_graphique_descriptif() de 03_descriptif.R.
# =============================================================================

#' Construit les visualisations d'exploration sous forme de liste de ggplots.
#'
#' @param data data.frame nettoyé.
#' @return Liste nommée : distribution, boxplot_resultat, nuage_points,
#'   graphique_assiduite.
generer_visualisations_exploration <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    stop("generer_visualisations_exploration() attend un data.frame non vide.", call. = FALSE)
  }

  df <- as.data.frame(data, stringsAsFactors = FALSE)
  if ("heures_etude" %in% names(df)) df$heures_etude <- suppressWarnings(as.numeric(df$heures_etude))
  if ("note_moyenne" %in% names(df)) df$note_moyenne <- suppressWarnings(as.numeric(df$note_moyenne))

  graphique_distribution <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = note_moyenne)
  ) +
    ggplot2::geom_histogram(
      binwidth = 1,
      fill = "steelblue",
      color = "white"
    ) +
    ggplot2::labs(
      title = "Distribution des notes des étudiants",
      x = "Note moyenne (/20)",
      y = "Nombre d'étudiants"
    ) +
    ggplot2::theme_minimal()

  graphique_boxplot <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = resultat, y = heures_etude, fill = resultat)
  ) +
    ggplot2::geom_boxplot() +
    ggplot2::labs(
      title = "Heures d'étude selon le résultat académique",
      x = "Résultat académique",
      y = "Heures d'étude par semaine"
    ) +
    ggplot2::theme_minimal()

  graphique_nuage <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = heures_etude, y = note_moyenne, color = resultat)
  ) +
    ggplot2::geom_point(alpha = 0.7, size = 2) +
    ggplot2::geom_smooth(method = "lm", se = FALSE, color = "black", group = 1) +
    ggplot2::labs(
      title = "Relation entre les heures d'étude et les notes",
      x = "Heures d'étude par semaine",
      y = "Note moyenne (/20)",
      color = "Résultat académique"
    ) +
    ggplot2::theme_minimal()

  graphique_assiduite <- NULL
  if ("niveau_assiduite" %in% names(df)) {
    analyse_assiduite <- stats::aggregate(
      note_moyenne ~ niveau_assiduite,
      data = df,
      FUN = function(x) mean(x, na.rm = TRUE)
    )
    names(analyse_assiduite)[2] <- "moyenne_notes"

    graphique_assiduite <- ggplot2::ggplot(
      analyse_assiduite,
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
        x = "Niveau d'assiduité",
        y = "Note moyenne (/20)"
      ) +
      ggplot2::scale_y_continuous(limits = c(0, 21)) +
      ggplot2::theme_minimal() +
      ggplot2::theme(legend.position = "none")
  }

  list(
    distribution = graphique_distribution,
    boxplot_resultat = graphique_boxplot,
    nuage_points = graphique_nuage,
    graphique_assiduite = graphique_assiduite
  )
}
