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

  # On écrit d'abord dans un fichier temporaire puis on préfixe le BOM UTF-8 :
  # sans lui, Excel (Windows) lit le fichier en ANSI et casse les accents.
  temporaire <- tempfile(fileext = ".csv")
  on.exit(unlink(temporaire), add = TRUE)
  utils::write.csv2(
    data,
    file = temporaire,
    row.names = FALSE,
    fileEncoding = "UTF-8",
    na = ""
  )

  octets <- readBin(temporaire, "raw", file.info(temporaire)$size)
  connexion <- file(file, open = "wb")
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)), octets), connexion)
  close(connexion)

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

# --- Secours sans Pandoc ----------------------------------------------------
# Certains postes n'ont pas Pandoc/LaTeX. On produit alors un rapport HTML ou
# PDF autonome avec les mêmes indicateurs et graphiques essentiels.

.rapport_echapper <- function(x) {
  x <- as.character(x)
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x <- gsub("\"", "&quot;", x, fixed = TRUE)
  x
}

.rapport_indicateurs <- function(data) {
  if (exists("calculer_indicateurs", mode = "function", inherits = TRUE)) {
    indicateurs <- tryCatch(calculer_indicateurs(data), error = function(e) NULL)
    if (is.list(indicateurs) && length(indicateurs) > 0) {
      return(data.frame(
        Indicateur = names(indicateurs),
        Valeur = vapply(indicateurs, function(x) as.character(x)[1], character(1)),
        stringsAsFactors = FALSE
      ))
    }
  }

  heures <- suppressWarnings(as.numeric(data$heures_etude))
  notes <- suppressWarnings(as.numeric(data$note_moyenne))
  presence <- suppressWarnings(as.numeric(data$taux_presence))
  reussite <- if ("resultat" %in% names(data)) {
    grepl("valid|admis|reuss|pass", tolower(as.character(data$resultat)))
  } else {
    rep(FALSE, nrow(data))
  }

  data.frame(
    Indicateur = c(
      "Nombre d'étudiants", "Note moyenne", "Heures d'étude moyennes",
      "Taux de présence moyen", "Taux de réussite (%)"
    ),
    Valeur = c(
      nrow(data),
      round(mean(notes, na.rm = TRUE), 2),
      round(mean(heures, na.rm = TRUE), 2),
      round(mean(presence, na.rm = TRUE), 2),
      round(mean(reussite, na.rm = TRUE) * 100, 2)
    ),
    stringsAsFactors = FALSE
  )
}

.rapport_exclusions <- function(log_exclusions) {
  if (is.null(log_exclusions) || !is.data.frame(log_exclusions) || nrow(log_exclusions) == 0) {
    return(data.frame(Motif = "Aucune exclusion documentée", Nombre = 0L))
  }
  motif <- if ("motif" %in% names(log_exclusions)) {
    log_exclusions$motif
  } else if ("Motif_Rejet" %in% names(log_exclusions)) {
    log_exclusions$Motif_Rejet
  } else {
    rep("Non précisé", nrow(log_exclusions))
  }
  synthese <- sort(table(motif), decreasing = TRUE)
  data.frame(
    Motif = names(synthese),
    Nombre = as.integer(synthese),
    stringsAsFactors = FALSE
  )
}

.rapport_image_base64 <- function(chemin) {
  if (!file.exists(chemin) || !requireNamespace("base64enc", quietly = TRUE)) return(NULL)
  base64enc::base64encode(chemin)
}

.ecrire_rapport_html_secours <- function(data, log_exclusions, output_file) {
  indicateurs <- .rapport_indicateurs(data)
  exclusions <- .rapport_exclusions(log_exclusions)

  lignes_indicateurs <- paste0(
    "<tr><td>", .rapport_echapper(indicateurs$Indicateur),
    "</td><td>", .rapport_echapper(indicateurs$Valeur), "</td></tr>",
    collapse = "\n"
  )
  lignes_exclusions <- paste0(
    "<tr><td>", .rapport_echapper(exclusions$Motif),
    "</td><td>", .rapport_echapper(exclusions$Nombre), "</td></tr>",
    collapse = "\n"
  )

  images <- character(0)
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    types <- c(
      "distribution des heures" = "dist",
      "notes par niveau" = "boxplot",
      "relation heures / note" = "scatter"
    )
    for (titre in names(types)) {
      fichier <- tempfile(fileext = ".png")
      ok <- tryCatch({
        graphique <- generer_graphique_descriptif(data, types[[titre]])
        ggplot2::ggsave(fichier, graphique, width = 9, height = 5.5, dpi = 120, bg = "white")
        file.exists(fichier)
      }, error = function(e) FALSE)

      if (isTRUE(ok)) {
        encodee <- .rapport_image_base64(fichier)
        if (!is.null(encodee)) {
          images <- c(
            images,
            paste0(
              "<h3>", .rapport_echapper(titre), "</h3>",
              "<img alt=\"", .rapport_echapper(titre),
              "\" src=\"data:image/png;base64,", encodee, "\" />"
            )
          )
        }
      }
      unlink(fichier)
    }
  }

  html <- paste0(
    "<!DOCTYPE html>\n<html lang=\"fr\">\n<head>\n<meta charset=\"utf-8\">\n",
    "<title>Rapport Groupe 13</title>\n",
    "<style>body{font-family:Segoe UI,Arial,sans-serif;max-width:1000px;margin:2rem auto;",
    "padding:0 1rem;color:#1e293b;line-height:1.55}",
    "h1,h2{color:#2563eb}table{border-collapse:collapse;width:100%;margin:1rem 0}",
    "th,td{border:1px solid #cbd5e1;padding:.45rem .6rem;text-align:left}",
    "th{background:#eff6ff}img{max-width:100%;height:auto;border:1px solid #e2e8f0;",
    "border-radius:8px}footer{margin-top:2rem;color:#64748b;font-size:.9rem}</style>\n",
    "</head>\n<body>\n",
    "<h1>Impact des heures d'étude sur les résultats des étudiants</h1>\n",
    "<p><strong>Rapport automatique — Groupe 13 (CI1)</strong><br>",
    "Généré le ", format(Sys.Date(), "%d/%m/%Y"), "</p>\n",
    "<h2>1. Bilan de la préparation</h2>\n",
    "<p>Observations exploitables : <strong>", nrow(data), "</strong><br>",
    "Lignes documentées dans le journal des exclusions : <strong>",
    if (is.data.frame(log_exclusions)) nrow(log_exclusions) else 0,
    "</strong></p>\n",
    "<h2>2. Indicateurs descriptifs</h2>\n",
    "<table><thead><tr><th>Indicateur</th><th>Valeur</th></tr></thead><tbody>\n",
    lignes_indicateurs, "\n</tbody></table>\n",
    "<h2>3. Synthèse des exclusions</h2>\n",
    "<table><thead><tr><th>Motif</th><th>Nombre</th></tr></thead><tbody>\n",
    lignes_exclusions, "\n</tbody></table>\n",
    "<h2>4. Graphiques descriptifs</h2>\n",
    paste(images, collapse = "\n"),
    "<h2>5. Limites méthodologiques</h2>\n",
    "<p>Corrélation n'implique pas causalité. Les heures d'étude et la présence ",
    "peuvent être auto-déclarées. Les conclusions restent limitées aux étudiants ",
    "présents simultanément dans MySQL et dans le CSV, après nettoyage.</p>\n",
    "<footer>StudyPulse Analytics — Rapport généré sans Pandoc (mode secours).</footer>\n",
    "</body>\n</html>\n"
  )

  writeLines(html, con = output_file, useBytes = TRUE)
  invisible(output_file)
}

.ecrire_rapport_pdf_secours <- function(data, log_exclusions, output_file) {
  ouvrir_pdf <- function(file) {
    if (exists("cairo_pdf", mode = "function", inherits = TRUE)) {
      grDevices::cairo_pdf(file = file, width = 8.27, height = 11.69, family = "sans")
    } else {
      grDevices::pdf(file = file, width = 8.27, height = 11.69)
    }
  }
  ouvrir_pdf(output_file)
  on.exit(grDevices::dev.off(), add = TRUE)

  indicateurs <- .rapport_indicateurs(data)
  exclusions <- .rapport_exclusions(log_exclusions)
  notes <- suppressWarnings(as.numeric(data$note_moyenne))
  heures <- suppressWarnings(as.numeric(data$heures_etude))

  graphics::par(mar = c(1, 1, 1, 1))
  graphics::plot.new()
  graphics::text(0.5, 0.82, "Impact des heures d'étude sur les résultats", cex = 1.8, font = 2)
  graphics::text(0.5, 0.75, "Rapport automatique — Groupe 13 (CI1)", cex = 1.2)
  graphics::text(0.5, 0.70, format(Sys.Date(), "%d/%m/%Y"), cex = 1)
  graphics::text(0.5, 0.60, paste("Observations exploitables :", nrow(data)), cex = 1.1)
  graphics::text(
    0.5, 0.55,
    paste("Exclusions documentées :",
          if (is.data.frame(log_exclusions)) nrow(log_exclusions) else 0),
    cex = 1.1
  )
  graphics::text(
    0.5, 0.40,
    "Corrélation n'implique pas causalité.\nLes résultats restent limités au périmètre\nMySQL x CSV après nettoyage.",
    cex = 0.95
  )

  graphics::plot.new()
  graphics::text(0.02, 0.97, "Indicateurs descriptifs", adj = c(0, 1), cex = 1.5, font = 2)
  y <- 0.90
  for (i in seq_len(nrow(indicateurs))) {
    graphics::text(
      0.03, y,
      paste0(indicateurs$Indicateur[i], " : ", indicateurs$Valeur[i]),
      adj = c(0, 1), cex = 0.95
    )
    y <- y - 0.055
  }
  y <- y - 0.04
  graphics::text(0.02, y, "Motifs d'exclusion", adj = c(0, 1), cex = 1.3, font = 2)
  y <- y - 0.06
  for (i in seq_len(min(nrow(exclusions), 10))) {
    graphics::text(
      0.03, y,
      paste0(exclusions$Motif[i], " : ", exclusions$Nombre[i]),
      adj = c(0, 1), cex = 0.85
    )
    y <- y - 0.045
  }

  if (sum(!is.na(heures)) > 0) {
    graphics::hist(
      heures, breaks = 30, col = "#93c5fd", border = "white",
      main = "Distribution des heures d'étude",
      xlab = "Heures d'étude par semaine", ylab = "Nombre d'étudiants"
    )
  }

  if (sum(!is.na(notes)) > 0 && "resultat" %in% names(data)) {
    groupes <- as.factor(data$resultat)
    if (nlevels(groupes) >= 2) {
      graphics::boxplot(
        notes ~ groupes, col = c("#93c5fd", "#fca5a5"),
        main = "Notes selon le résultat", xlab = "Résultat",
        ylab = "Note moyenne (/20)"
      )
    }
  }

  if (sum(!is.na(heures) & !is.na(notes)) >= 3) {
    graphics::plot(
      heures, notes, pch = 19, col = "#2563eb",
      main = "Relation heures d'étude / note",
      xlab = "Heures d'étude par semaine", ylab = "Note moyenne (/20)"
    )
    modele <- stats::lm(notes ~ heures)
    graphics::abline(modele, col = "#dc2626", lwd = 2)
  }

  invisible(output_file)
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

  # Le template attend les libellés "Admis" / "Ajourné" et une colonne "motif".
  # On adapte une copie des données sans modifier le jeu de données de l'app.
  donnees_rapport <- as.data.frame(data, stringsAsFactors = FALSE)
  if ("resultat" %in% names(donnees_rapport)) {
    resultat_txt <- tolower(trimws(as.character(donnees_rapport$resultat)))
    donnees_rapport$resultat <- ifelse(
      grepl("valid|admis|reuss|pass", resultat_txt), "Admis",
      ifelse(grepl("rattrap|ajourn|echec|fail", resultat_txt), "Ajourné", donnees_rapport$resultat)
    )
  }

  exclusions_rapport <- log_exclusions
  if (is.data.frame(exclusions_rapport) &&
      !"motif" %in% names(exclusions_rapport) &&
      "Motif_Rejet" %in% names(exclusions_rapport)) {
    exclusions_rapport$motif <- exclusions_rapport$Motif_Rejet
  }

  dossier_sortie <- dirname(output_file)
  if (nzchar(dossier_sortie) && !dir.exists(dossier_sortie)) {
    dir.create(dossier_sortie, recursive = TRUE, showWarnings = FALSE)
  }

  # Si Pandoc est absent, on produit un rapport autonome équivalent.
  if (!rmarkdown::pandoc_available()) {
    if (identical(format_sortie, "pdf")) {
      .ecrire_rapport_pdf_secours(donnees_rapport, exclusions_rapport, output_file)
    } else {
      .ecrire_rapport_html_secours(donnees_rapport, exclusions_rapport, output_file)
    }
    return(invisible(output_file))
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
      data = donnees_rapport,
      log_exclusions = exclusions_rapport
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
