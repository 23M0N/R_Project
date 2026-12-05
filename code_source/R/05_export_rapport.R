# =============================================================================
# 05_export_rapport.R - Exports et génération du rapport synthétique
# Projet : impact des heures d'étude sur les résultats des étudiants
# Groupe 13 - CI1
# =============================================================================
# Ce module fournit uniquement des fonctions d'export appelées par server.R :
#   - exporter_csv_propre()
#   - exporter_graphique_png()
#   - compiler_rapport_synthetique()
# =============================================================================

# Écrit le jeu de données nettoyé au format CSV UTF-8.
exporter_csv_propre <- function(data, file) {
  if (is.null(data) || !is.data.frame(data)) {
    stop("Les données à exporter doivent être un data.frame.", call. = FALSE)
  }
  if (missing(file) || !is.character(file) || length(file) != 1) {
    stop("Le chemin de destination est invalide.", call. = FALSE)
  }

  dossier <- dirname(file)
  if (nzchar(dossier) && !dir.exists(dossier)) {
    dir.create(dossier, recursive = TRUE, showWarnings = FALSE)
  }

  utils::write.csv2(
    data,
    file = file,
    row.names = FALSE,
    fileEncoding = "UTF-8",
    na = ""
  )

  invisible(file)
}

# Génère et sauvegarde en PNG haute résolution le graphique demandé.
exporter_graphique_png <- function(data, choix_graphique, file) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    stop("Aucune donnée exploitable pour générer le graphique.", call. = FALSE)
  }
  if (missing(file) || !is.character(file) || length(file) != 1) {
    stop("Le chemin de destination est invalide.", call. = FALSE)
  }

  correspondances <- c(
    "Distribution heures d'étude" = "dist",
    "Boxplot notes par niveau" = "boxplot",
    "Nuage de points & régression" = "scatter"
  )

  type <- unname(correspondances[as.character(choix_graphique)[1]])
  if (is.na(type)) {
    stop(
      "Choix de graphique non reconnu. Valeurs attendues : ",
      paste(names(correspondances), collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  graphique_secours <- function(donnees, type_graphique) {
    if (type_graphique == "dist") {
      if (!"heures_etude" %in% names(donnees)) {
        stop("La colonne heures_etude est absente du jeu de données.", call. = FALSE)
      }
      return(
        ggplot2::ggplot(donnees, ggplot2::aes(x = heures_etude)) +
          ggplot2::geom_histogram(bins = 30, fill = "#2c7fb8", color = "white") +
          ggplot2::labs(
            title = "Distribution des heures d'étude",
            x = "Heures d'étude par semaine",
            y = "Nombre d'étudiants"
          ) +
          ggplot2::theme_minimal(base_size = 12)
      )
    }

    if (type_graphique == "boxplot") {
      if (!"note_moyenne" %in% names(donnees)) {
        stop("La colonne note_moyenne est absente du jeu de données.", call. = FALSE)
      }
      if ("niveau_etude_hebdo" %in% names(donnees)) {
        donnees$groupe <- as.character(donnees$niveau_etude_hebdo)
        titre_x <- "Niveau d'étude hebdomadaire"
      } else if ("resultat" %in% names(donnees)) {
        donnees$groupe <- as.character(donnees$resultat)
        titre_x <- "Résultat"
      } else {
        donnees$groupe <- "Ensemble"
        titre_x <- "Population"
      }
      return(
        ggplot2::ggplot(
          donnees,
          ggplot2::aes(x = groupe, y = note_moyenne, fill = groupe)
        ) +
          ggplot2::geom_boxplot(show.legend = FALSE) +
          ggplot2::labs(
            title = "Notes selon le niveau d'étude",
            x = titre_x,
            y = "Note moyenne (/20)"
          ) +
          ggplot2::theme_minimal(base_size = 12)
      )
    }

    if (!all(c("heures_etude", "note_moyenne") %in% names(donnees))) {
      stop(
        "Les colonnes heures_etude et note_moyenne sont requises pour le nuage de points.",
        call. = FALSE
      )
    }

    ggplot2::ggplot(
      donnees,
      ggplot2::aes(x = heures_etude, y = note_moyenne)
    ) +
      ggplot2::geom_point(alpha = 0.65, color = "#2c7fb8", size = 2) +
      ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#c0392b") +
      ggplot2::labs(
        title = "Nuage de points : note moyenne vs heures d'étude",
        x = "Heures d'étude par semaine",
        y = "Note moyenne (/20)"
      ) +
      ggplot2::theme_minimal(base_size = 12)
  }

  graphique <- NULL
  if (exists("generer_graphique_descriptif", mode = "function", inherits = TRUE)) {
    graphique <- tryCatch(
      generer_graphique_descriptif(data, type),
      error = function(e) NULL
    )
  }

  if (!inherits(graphique, "ggplot") && !inherits(graphique, "plotly")) {
    graphique <- graphique_secours(data, type)
  }

  dossier <- dirname(file)
  if (nzchar(dossier) && !dir.exists(dossier)) {
    dir.create(dossier, recursive = TRUE, showWarnings = FALSE)
  }

  if (inherits(graphique, "ggplot")) {
    ggplot2::ggsave(
      filename = file,
      plot = graphique,
      width = 10,
      height = 7,
      dpi = 300,
      units = "in",
      bg = "white"
    )
  } else if (inherits(graphique, "plotly")) {
    plotly::save_image(
      graphique,
      file = file,
      width = 1600,
      height = 1100,
      scale = 2
    )
  } else {
    stop("Le graphique généré n'est ni un objet ggplot2 ni un objet plotly.", call. = FALSE)
  }

  invisible(file)
}

# Compile le rapport R Markdown et copie le fichier produit vers output_file.
compiler_rapport_synthetique <- function(data, log_exclusions,
                                         format_sortie, output_file) {
  if (is.null(data) || !is.data.frame(data)) {
    stop("Les données du rapport doivent être un data.frame.", call. = FALSE)
  }
  if (missing(output_file) || !is.character(output_file) || length(output_file) != 1) {
    stop("Le chemin du rapport de sortie est invalide.", call. = FALSE)
  }

  format_sortie <- tolower(as.character(format_sortie)[1])
  if (!format_sortie %in% c("html", "pdf")) {
    stop("Format de sortie non reconnu : utiliser 'html' ou 'pdf'.", call. = FALSE)
  }
  if (!rmarkdown::pandoc_available()) {
    stop(
      "Pandoc (version 2.8 ou supérieure) est requis pour compiler le rapport.",
      call. = FALSE
    )
  }

  trouver_template <- function() {
    candidats <- c(
      file.path("report_template", "rapport_automatique.Rmd"),
      file.path("code_source", "report_template", "rapport_automatique.Rmd"),
      file.path("R", "..", "report_template", "rapport_automatique.Rmd")
    )
    for (candidat in candidats) {
      if (file.exists(candidat)) {
        return(normalizePath(candidat, mustWork = TRUE))
      }
    }
    stop(
      "Template introuvable : report_template/rapport_automatique.Rmd.",
      call. = FALSE
    )
  }

  template <- trouver_template()
  extension <- if (identical(format_sortie, "pdf")) ".pdf" else ".html"

  format_rmarkdown <- if (identical(format_sortie, "pdf")) {
    rmarkdown::pdf_document(toc = TRUE, toc_depth = 3)
  } else {
    rmarkdown::html_document(
      toc = TRUE,
      toc_depth = 3,
      theme = "flatly",
      df_print = "paged"
    )
  }

  dossier_temporaire <- tempfile("rapport_groupe13_")
  dir.create(dossier_temporaire, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(dossier_temporaire, recursive = TRUE, force = TRUE), add = TRUE)

  fichier_genere <- file.path(
    dossier_temporaire,
    paste0("rapport_automatique", extension)
  )

  rmarkdown::render(
    input = template,
    output_format = format_rmarkdown,
    output_file = basename(fichier_genere),
    output_dir = dossier_temporaire,
    params = list(
      data = data,
      log_exclusions = log_exclusions
    ),
    envir = new.env(parent = globalenv()),
    quiet = TRUE
  )

  if (!file.exists(fichier_genere)) {
    stop("La compilation du rapport n'a produit aucun fichier.", call. = FALSE)
  }

  dossier_sortie <- dirname(output_file)
  if (nzchar(dossier_sortie) && !dir.exists(dossier_sortie)) {
    dir.create(dossier_sortie, recursive = TRUE, showWarnings = FALSE)
  }

  if (!file.copy(fichier_genere, output_file, overwrite = TRUE)) {
    stop("Impossible de copier le rapport vers le fichier de destination.", call. = FALSE)
  }

  invisible(output_file)
}
