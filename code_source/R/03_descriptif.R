# =============================================================================
# 03_descriptif.R - Indicateurs et graphiques descriptifs
# Projet : impact des heures d'étude sur les résultats des étudiants - Groupe 13
# =============================================================================
# Fonctions appelées par server.R :
#   - calculer_indicateurs(data)
#   - generer_graphique_descriptif(data, type)
#
# Aucun chargement de fichier ni exécution automatique dans ce module.
# =============================================================================

#' Convertit une colonne en numérique en tolérant les virgules décimales.
.descr_numerique <- function(x) {
  suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)))))
}

#' Calcule les indicateurs descriptifs affichés dans l'onglet Exploration.
#'
#' @param data data.frame nettoyé issu de nettoyer_donnees().
#' @return Liste nommée d'indicateurs scalaires.
calculer_indicateurs <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    stop("calculer_indicateurs() attend un data.frame.", call. = FALSE)
  }

  heures <- if ("heures_etude" %in% names(data)) .descr_numerique(data$heures_etude) else rep(NA_real_, nrow(data))
  notes <- if ("note_moyenne" %in% names(data)) .descr_numerique(data$note_moyenne) else rep(NA_real_, nrow(data))
  presence <- if ("taux_presence" %in% names(data)) .descr_numerique(data$taux_presence) else rep(NA_real_, nrow(data))

  resultat <- if ("resultat" %in% names(data)) as.character(data$resultat) else rep(NA_character_, nrow(data))
  reussite <- !is.na(resultat) & grepl(
    "valid|admis|reuss|réussi|pass",
    tolower(resultat)
  )

  correlation <- NA_real_
  if (sum(!is.na(heures) & !is.na(notes)) >= 3) {
    correlation <- suppressWarnings(stats::cor(heures, notes, use = "complete.obs"))
  }

  list(
    n_etudiants           = nrow(data),
    effectif              = nrow(data),
    heures_etude_moyennes = round(mean(heures, na.rm = TRUE), 2),
    moyenne_heures        = round(mean(heures, na.rm = TRUE), 2),
    note_moyenne_globale  = round(mean(notes, na.rm = TRUE), 2),
    moyenne_note          = round(mean(notes, na.rm = TRUE), 2),
    note_mediane          = round(stats::median(notes, na.rm = TRUE), 2),
    ecart_type_notes      = round(stats::sd(notes, na.rm = TRUE), 2),
    taux_presence_moyen   = round(mean(presence, na.rm = TRUE), 2),
    taux_reussite         = round(mean(reussite, na.rm = TRUE) * 100, 2),
    correlation_heures_note = round(correlation, 3)
  )
}

#' Prépare un data.frame prêt pour les graphiques.
.prep_graphique <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    stop("Aucune donnée exploitable pour le graphique.", call. = FALSE)
  }
  df <- as.data.frame(data, stringsAsFactors = FALSE)
  if ("heures_etude" %in% names(df)) df$heures_etude <- .descr_numerique(df$heures_etude)
  if ("note_moyenne" %in% names(df)) df$note_moyenne <- .descr_numerique(df$note_moyenne)
  if ("taux_presence" %in% names(df)) df$taux_presence <- .descr_numerique(df$taux_presence)
  df
}

#' Génère l'un des trois graphiques descriptifs de l'application.
#'
#' @param data data.frame nettoyé.
#' @param type "dist", "boxplot" ou "scatter".
#' @return Objet ggplot2.
generer_graphique_descriptif <- function(data, type = c("dist", "boxplot", "scatter")) {
  type <- match.arg(type)
  df <- .prep_graphique(data)

  if (identical(type, "dist")) {
    if (!"heures_etude" %in% names(df)) {
      stop("La colonne 'heures_etude' est absente du jeu de données.", call. = FALSE)
    }
    df <- df[!is.na(df$heures_etude), , drop = FALSE]
    return(
      ggplot2::ggplot(df, ggplot2::aes(x = heures_etude)) +
        ggplot2::geom_histogram(
          bins = 30,
          fill = "#2563EB",
          color = "white"
        ) +
        ggplot2::labs(
          title = "Distribution des heures d'étude hebdomadaires",
          x = "Heures d'étude par semaine",
          y = "Nombre d'étudiants"
        ) +
        ggplot2::theme_minimal(base_size = 12)
    )
  }

  if (identical(type, "boxplot")) {
    if (!"note_moyenne" %in% names(df)) {
      stop("La colonne 'note_moyenne' est absente du jeu de données.", call. = FALSE)
    }

    if ("niveau_etude_hebdo" %in% names(df)) {
      df$groupe <- as.character(df$niveau_etude_hebdo)
      libelle_x <- "Niveau d'étude hebdomadaire"
    } else if ("resultat" %in% names(df)) {
      df$groupe <- as.character(df$resultat)
      libelle_x <- "Résultat académique"
    } else {
      df$groupe <- "Ensemble"
      libelle_x <- "Population"
    }

    df <- df[!is.na(df$note_moyenne) & !is.na(df$groupe), , drop = FALSE]
    return(
      ggplot2::ggplot(
        df,
        ggplot2::aes(x = groupe, y = note_moyenne, fill = groupe)
      ) +
        ggplot2::geom_boxplot(show.legend = FALSE) +
        ggplot2::labs(
          title = "Notes moyennes selon le niveau d'étude",
          x = libelle_x,
          y = "Note moyenne (/20)"
        ) +
        ggplot2::theme_minimal(base_size = 12)
    )
  }

  if (!all(c("heures_etude", "note_moyenne") %in% names(df))) {
    stop(
      "Les colonnes 'heures_etude' et 'note_moyenne' sont requises pour le nuage de points.",
      call. = FALSE
    )
  }

  df <- df[!is.na(df$heures_etude) & !is.na(df$note_moyenne), , drop = FALSE]
  graphique <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = heures_etude, y = note_moyenne)
  ) +
    ggplot2::geom_point(alpha = 0.65, color = "#2563EB", size = 2) +
    ggplot2::labs(
      title = "Relation entre heures d'étude et note moyenne",
      x = "Heures d'étude par semaine",
      y = "Note moyenne (/20)"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  if (nrow(df) >= 3 && length(unique(df$heures_etude)) >= 2) {
    graphique <- graphique +
      ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#DC2626")
  }

  graphique
}
