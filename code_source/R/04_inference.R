# =============================================================================
# 04_inference.R - Module Shiny d'inférence statistique (onglet 4)
# Projet : impact des heures d'étude sur les résultats des étudiants - Groupe 13
# =============================================================================
# Architecture :
#   1. Fonctions métier pures (aucune dépendance à Shiny) :
#        executer_inference(data, analyse, alpha = 0.05)
#          ├─ analyse_spearman(data, alpha)
#          ├─ analyse_anova_assiduite(data, alpha)
#          └─ analyse_regression_multiple(data, alpha)
#   2. Module Shiny (interface + restitution) :
#        mod_inference_ui(id)
#        mod_inference_server(id, donnees)
#
# server.R reste un simple orchestrateur : il transmet uniquement le jeu de
# données joint actif (donnees$clean) au module. Aucun calcul statistique n'est
# réalisé dans server.R.
#
# Les trois seules analyses proposées sont :
#   - Corrélation de Spearman (heures d'étude × note)
#   - ANOVA à un facteur (note selon le niveau d'assiduité)
#   - Régression linéaire multiple (note ~ heures d'étude + taux de présence)
# =============================================================================

# --- Constantes et helpers internes ------------------------------------------

.inf_seuil_defaut <- 0.05
.inf_niveaux_assiduite <- c("Faible", "Moyenne", "Élevée")

#' Convertit une colonne en numérique (virgule décimale et % tolérés).
.inf_numerique <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  x <- trimws(as.character(x))
  x <- gsub("\u00A0", "", x, fixed = TRUE)
  x <- gsub("%$", "", x)
  x <- gsub(",", ".", x, fixed = TRUE)
  suppressWarnings(as.numeric(x))
}

#' Normalise un texte (minuscules, sans accents) pour la comparaison.
.inf_normaliser <- function(x) {
  x <- as.character(x)
  x <- tryCatch(
    iconv(x, from = "", to = "ASCII//TRANSLIT"),
    error = function(e) x
  )
  tolower(trimws(x))
}

#' Valide et normalise le seuil de significativité.
.inf_alpha <- function(alpha) {
  alpha <- suppressWarnings(as.numeric(alpha)[1])
  if (is.na(alpha) || alpha <= 0 || alpha >= 1) .inf_seuil_defaut else alpha
}

#' Vérifie que le jeu de données est exploitable.
.inf_data_frame <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    stop("Aucune donnée jointe disponible pour l'analyse.", call. = FALSE)
  }
  as.data.frame(data, stringsAsFactors = FALSE)
}

#' Formate un nombre avec la virgule décimale française.
.inf_fmt <- function(x, digits = 3) {
  if (is.null(x) || length(x) == 0) return("—")
  x <- suppressWarnings(as.numeric(x[1]))
  if (is.na(x)) return("—")
  formatC(x, format = "f", digits = digits, decimal.mark = ",")
}

#' Formate une p-value (seuil d'affichage à 0,001).
.inf_fmt_p <- function(p_value) {
  if (is.null(p_value) || length(p_value) == 0) return("—")
  p_value <- suppressWarnings(as.numeric(p_value[1]))
  if (is.na(p_value)) return("—")
  if (p_value < 0.001) return("< 0,001")
  formatC(p_value, format = "f", digits = 4, decimal.mark = ",")
}

#' Formate un effectif avec séparateur de milliers.
.inf_fmt_n <- function(n) {
  formatC(as.integer(n), format = "d", big.mark = " ")
}

#' Libellé lisible d'une p-value ("p = 0,1234" ou "p < 0,001").
.inf_p_libelle <- function(p_value) {
  if (is.null(p_value) || length(p_value) == 0 || is.na(p_value)) {
    return("p-value non calculée")
  }
  if (p_value < 0.001) return("p < 0,001")
  paste0("p = ", .inf_fmt_p(p_value))
}

#' Comparaison d'une p-value au seuil alpha (texte).
.inf_comparaison_p <- function(p_value, alpha) {
  if (is.null(p_value) || length(p_value) == 0 || is.na(p_value)) {
    return("p-value indisponible")
  }
  alpha_txt <- .inf_fmt(alpha, 2)
  if (p_value < 0.001) {
    return(paste0("p-value < 0,001 < α = ", alpha_txt))
  }
  paste0(
    "p-value = ", .inf_fmt_p(p_value),
    if (p_value < alpha) " < α = " else " ≥ α = ",
    alpha_txt
  )
}

#' Texte d'une condition d'application (normalité, homoscédasticité).
.inf_texte_condition <- function(p_value, alpha, texte_ok, texte_ko) {
  if (is.null(p_value) || length(p_value) == 0 || is.na(p_value)) {
    return("Non calculable (effectif insuffisant).")
  }
  relation <- if (p_value > alpha) " > " else " ≤ "
  paste0(
    .inf_p_libelle(p_value), relation, "α = ", .inf_fmt(alpha, 2),
    " : ", if (p_value > alpha) texte_ok else texte_ko
  )
}

#' Terme signé pour l'équation d'une régression ("+ 0,123" ou "− 0,123").
.inf_terme <- function(x, digits = 3) {
  x <- as.numeric(x)[1]
  paste0(if (x < 0) "− " else "+ ", .inf_fmt(abs(x), digits))
}

# --- Analyse 1 : corrélation de Spearman -------------------------------------

.inf_force_rho <- function(rho) {
  intensite <- abs(rho)
  if (intensite < 0.20) return("très faible")
  if (intensite < 0.40) return("faible")
  if (intensite < 0.60) return("modérée")
  if (intensite < 0.80) return("forte")
  "très forte"
}

.inf_sens_rho <- function(rho) {
  if (abs(rho) < 0.05) return("quasi nulle")
  if (rho > 0) "positive" else "négative"
}

#' Corrélation de Spearman entre les heures d'étude et la note.
analyse_spearman <- function(data, alpha = .inf_seuil_defaut) {
  alpha <- .inf_alpha(alpha)
  df <- .inf_data_frame(data)

  if (!all(c("heures_etude", "note_moyenne") %in% names(df))) {
    stop(
      "Les colonnes 'heures_etude' et 'note_moyenne' sont requises pour la corrélation de Spearman.",
      call. = FALSE
    )
  }

  analyse_df <- data.frame(
    heures_etude = .inf_numerique(df$heures_etude),
    note_moyenne = .inf_numerique(df$note_moyenne)
  )
  analyse_df <- stats::na.omit(analyse_df)
  n <- nrow(analyse_df)

  if (n < 3) {
    stop(
      "La corrélation de Spearman nécessite au moins 3 étudiants avec heures d'étude et note renseignées.",
      call. = FALSE
    )
  }
  if (length(unique(analyse_df$heures_etude)) < 2 ||
      length(unique(analyse_df$note_moyenne)) < 2) {
    stop(
      "La corrélation de Spearman nécessite une variation des heures d'étude et des notes.",
      call. = FALSE
    )
  }

  test <- suppressWarnings(stats::cor.test(
    analyse_df$heures_etude,
    analyse_df$note_moyenne,
    method = "spearman",
    exact = FALSE
  ))
  rho <- unname(test$estimate)
  p_value <- unname(test$p.value)
  rejet <- isTRUE(p_value < alpha)

  intensite <- .inf_force_rho(rho)
  sens <- .inf_sens_rho(rho)
  decision <- paste0(
    .inf_comparaison_p(p_value, alpha),
    if (rejet) " : on rejette H0." else " : on ne rejette pas H0."
  )

  interpretation <- if (rejet) {
    sprintf(
      paste0(
        "L'association monotone entre les heures d'étude et la note est %s ",
        "et d'intensité %s (ρ = %s). Plus les heures d'étude augmentent, ",
        "plus la note tend à être %s."
      ),
      sens, intensite, .inf_fmt(rho),
      if (rho >= 0) "élevée" else "faible"
    )
  } else {
    sprintf(
      paste0(
        "L'association observée est %s et d'intensité %s (ρ = %s), mais elle ",
        "n'est pas statistiquement significative au seuil de %s %%."
      ),
      sens, intensite, .inf_fmt(rho), .inf_fmt(100 * alpha, 0)
    )
  }

  graphique <- ggplot2::ggplot(
    analyse_df,
    ggplot2::aes(x = heures_etude, y = note_moyenne)
  ) +
    ggplot2::geom_point(alpha = 0.55, color = "#2563EB", size = 1.9) +
    ggplot2::labs(
      title = "Heures d'étude et note moyenne",
      x = "Heures d'étude par semaine",
      y = "Note moyenne (/20)"
    ) +
    ggplot2::theme_minimal(base_size = 12)
  if (n >= 5) {
    graphique <- graphique +
      ggplot2::geom_smooth(
        method = "loess", formula = y ~ x,
        se = FALSE, color = "#DC2626", linewidth = 0.9
      )
  }

  list(
    analyse = "spearman",
    titre = "Corrélation de Spearman",
    question = "Les heures d'étude et la note sont-elles associées de façon monotone ?",
    h0 = "Pas d'association monotone entre les heures d'étude et la note.",
    h1 = "Une association monotone existe entre les heures d'étude et la note.",
    seuil = alpha,
    methode = "Test de corrélation de Spearman (ρ), bilatéral, avec gestion des ex æquo.",
    n = n,
    conditions_ok = TRUE,
    indicateurs = list(
      list(
        titre = "Étudiants analysés",
        valeur = .inf_fmt_n(n),
        detail = "Données complètes (na.omit)",
        icone = "users",
        theme = "primary"
      ),
      list(
        titre = "Coefficient de Spearman (ρ)",
        valeur = .inf_fmt(rho),
        detail = paste0("Association ", sens, " ", intensite),
        icone = "link",
        theme = "info"
      ),
      list(
        titre = "p-value",
        valeur = .inf_fmt_p(p_value),
        detail = paste0("Seuil de décision : ", .inf_fmt(100 * alpha, 0), " %"),
        icone = "gavel",
        theme = if (rejet) "success" else "secondary"
      )
    ),
    details = data.frame(
      Element = c(
        "Taille de l'échantillon",
        "Coefficient de corrélation (ρ)",
        "p-value",
        "Seuil de décision",
        "Décision"
      ),
      Valeur = c(
        paste0(.inf_fmt_n(n), " étudiants"),
        paste0(.inf_fmt(rho), " (association ", sens, ", ", intensite, ")"),
        .inf_fmt_p(p_value),
        paste0(.inf_fmt(100 * alpha, 0), " %"),
        decision
      ),
      stringsAsFactors = FALSE
    ),
    tableau = NULL,
    tableau_titre = NULL,
    decision = decision,
    rejet_h0 = rejet,
    interpretation = interpretation,
    plot = graphique
  )
}

# --- Analyse 2 : ANOVA à un facteur (note selon l'assiduité) -----------------

#' Reconstitue le niveau d'assiduité à 3 modalités (Faible, Moyenne, Élevée).
.inf_niveau_assiduite <- function(df) {
  valeurs <- rep(NA_character_, nrow(df))

  for (colonne in intersect(c("niveau_assiduite", "assiduite"), names(df))) {
    texte <- .inf_normaliser(df[[colonne]])
    candidat <- ifelse(
      grepl("elev", texte), "Élevée",
      ifelse(
        grepl("moyen", texte), "Moyenne",
        ifelse(grepl("faible", texte), "Faible", NA_character_)
      )
    )
    if (any(!is.na(candidat))) {
      valeurs <- candidat
      break
    }
  }

  if (all(is.na(valeurs))) {
    if (!"taux_presence" %in% names(df)) {
      stop(
        "Le niveau d'assiduité ('niveau_assiduite') et le 'taux_presence' sont absents du jeu de données.",
        call. = FALSE
      )
    }
    presence <- .inf_numerique(df$taux_presence)
    valeurs <- ifelse(
      is.na(presence), NA_character_,
      ifelse(presence >= 90, "Élevée", ifelse(presence >= 75, "Moyenne", "Faible"))
    )
  }

  factor(valeurs, levels = .inf_niveaux_assiduite)
}

#' ANOVA à un facteur : note selon le niveau d'assiduité.
analyse_anova_assiduite <- function(data, alpha = .inf_seuil_defaut) {
  alpha <- .inf_alpha(alpha)
  df <- .inf_data_frame(data)

  if (!"note_moyenne" %in% names(df)) {
    stop("La colonne 'note_moyenne' est requise pour l'ANOVA.", call. = FALSE)
  }

  analyse_df <- data.frame(
    note_moyenne = .inf_numerique(df$note_moyenne),
    niveau_assiduite = .inf_niveau_assiduite(df),
    stringsAsFactors = FALSE
  )
  analyse_df <- stats::na.omit(analyse_df)
  analyse_df$niveau_assiduite <- droplevels(factor(
    analyse_df$niveau_assiduite,
    levels = .inf_niveaux_assiduite
  ))

  effectifs_groupe <- table(analyse_df$niveau_assiduite)
  if (nlevels(analyse_df$niveau_assiduite) < 2) {
    stop(
      "L'ANOVA nécessite au moins deux niveaux d'assiduité renseignés (Faible, Moyenne, Élevée).",
      call. = FALSE
    )
  }
  if (any(effectifs_groupe < 2)) {
    stop(
      "L'ANOVA nécessite au moins 2 observations par niveau d'assiduité (Faible, Moyenne, Élevée).",
      call. = FALSE
    )
  }

  # Tableau résumé par groupe : effectif, moyenne, médiane, écart-type.
  lignes_resume <- lapply(levels(analyse_df$niveau_assiduite), function(niveau) {
    notes <- analyse_df$note_moyenne[analyse_df$niveau_assiduite == niveau]
    data.frame(
      "Niveau d'assiduité" = niveau,
      "Effectif" = .inf_fmt_n(length(notes)),
      "Note moyenne" = .inf_fmt(mean(notes), 2),
      "Médiane" = .inf_fmt(stats::median(notes), 2),
      "Écart-type" = .inf_fmt(stats::sd(notes), 2),
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
  })
  lignes_resume[[length(lignes_resume) + 1]] <- data.frame(
    "Niveau d'assiduité" = "Ensemble",
    "Effectif" = .inf_fmt_n(nrow(analyse_df)),
    "Note moyenne" = .inf_fmt(mean(analyse_df$note_moyenne), 2),
    "Médiane" = .inf_fmt(stats::median(analyse_df$note_moyenne), 2),
    "Écart-type" = .inf_fmt(stats::sd(analyse_df$note_moyenne), 2),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  tableau_resume <- do.call(rbind, lignes_resume)

  # Conditions d'application : normalité des résidus et homoscédasticité.
  modele <- stats::aov(note_moyenne ~ niveau_assiduite, data = analyse_df)
  residus <- stats::residuals(modele)

  shapiro_p <- NA_real_
  if (length(residus) >= 3 && length(residus) <= 5000) {
    shapiro_p <- suppressWarnings(stats::shapiro.test(residus)$p.value)
  }
  fligner_p <- tryCatch(
    unname(suppressWarnings(
      stats::fligner.test(note_moyenne ~ niveau_assiduite, data = analyse_df)$p.value
    )),
    error = function(e) NA_real_
  )

  normalite_ok <- !is.na(shapiro_p) && shapiro_p > alpha
  homogeneite_ok <- !is.na(fligner_p) && fligner_p > alpha
  conditions_ok <- normalite_ok && homogeneite_ok

  # Test principal : statistique F et p-value.
  tableau_anova <- summary(modele)[[1]]
  f_value <- unname(tableau_anova[["F value"]][1])
  p_value <- unname(tableau_anova[["Pr(>F)"]][1])
  rejet <- isTRUE(p_value < alpha)

  decision <- paste0(
    .inf_comparaison_p(p_value, alpha),
    if (rejet) " : on rejette H0." else " : on ne rejette pas H0."
  )

  moyennes <- tapply(analyse_df$note_moyenne, analyse_df$niveau_assiduite, mean)
  moyennes_txt <- paste(
    sprintf(
      "%s = %s",
      names(moyennes),
      vapply(moyennes, .inf_fmt, character(1), digits = 2)
    ),
    collapse = " ; "
  )

  interpretation <- if (rejet) {
    sprintf(
      paste0(
        "Au moins un niveau d'assiduité présente une note moyenne différente ",
        "(F = %s ; %s). Moyennes par niveau : %s."
      ),
      .inf_fmt(f_value, 3), .inf_comparaison_p(p_value, alpha), moyennes_txt
    )
  } else {
    sprintf(
      paste0(
        "Les notes ne varient pas significativement selon le niveau d'assiduité ",
        "(F = %s ; %s). Moyennes par niveau : %s."
      ),
      .inf_fmt(f_value, 3), .inf_comparaison_p(p_value, alpha), moyennes_txt
    )
  }

  graphique <- ggplot2::ggplot(
    analyse_df,
    ggplot2::aes(x = niveau_assiduite, y = note_moyenne, fill = niveau_assiduite)
  ) +
    ggplot2::geom_boxplot(alpha = 0.8, show.legend = FALSE, width = 0.55) +
    ggplot2::scale_fill_manual(
      values = c("Faible" = "#F59E0B", "Moyenne" = "#2563EB", "Élevée" = "#15803D")
    ) +
    ggplot2::labs(
      title = "Distribution des notes selon le niveau d'assiduité",
      x = "Niveau d'assiduité",
      y = "Note moyenne (/20)"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  list(
    analyse = "anova",
    titre = "ANOVA à un facteur",
    question = "Les notes varient-elles selon le niveau d'assiduité ?",
    h0 = "Les notes ne varient pas selon le niveau d'assiduité.",
    h1 = "Au moins un niveau d'assiduité présente des notes différentes.",
    seuil = alpha,
    methode = "ANOVA à un facteur (F de Fisher), conditions : Shapiro-Wilk et Fligner-Killeen.",
    n = nrow(analyse_df),
    conditions_ok = conditions_ok,
    indicateurs = list(
      list(
        titre = "Étudiants analysés",
        valeur = .inf_fmt_n(nrow(analyse_df)),
        detail = "Données complètes (na.omit)",
        icone = "users",
        theme = "primary"
      ),
      list(
        titre = "Statistique F",
        valeur = .inf_fmt(f_value, 3),
        detail = paste0("ddl = (", nlevels(analyse_df$niveau_assiduite) - 1L, ", ", nrow(analyse_df) - nlevels(analyse_df$niveau_assiduite), ")"),
        icone = "calculator",
        theme = "info"
      ),
      list(
        titre = "p-value",
        valeur = .inf_fmt_p(p_value),
        detail = paste0("Seuil de décision : ", .inf_fmt(100 * alpha, 0), " %"),
        icone = "gavel",
        theme = if (rejet) "success" else "secondary"
      )
    ),
    details = data.frame(
      Element = c(
        "Taille de l'échantillon",
        "Normalité des résidus (Shapiro-Wilk)",
        "Homoscédasticité (Fligner-Killeen)",
        "Statistique F",
        "p-value",
        "Seuil de décision",
        "Conditions d'application",
        "Décision"
      ),
      Valeur = c(
        paste0(.inf_fmt_n(nrow(analyse_df)), " étudiants"),
        .inf_texte_condition(shapiro_p, alpha, "normalité admise", "normalité non admise"),
        .inf_texte_condition(fligner_p, alpha, "variances homogènes", "variances non homogènes"),
        .inf_fmt(f_value, 3),
        .inf_fmt_p(p_value),
        paste0(.inf_fmt(100 * alpha, 0), " %"),
        if (conditions_ok) {
          "Respectées"
        } else {
          "Non respectées (interpréter l'ANOVA avec prudence)"
        },
        decision
      ),
      stringsAsFactors = FALSE
    ),
    tableau = tableau_resume,
    tableau_titre = "Résumé par niveau d'assiduité",
    decision = decision,
    rejet_h0 = rejet,
    interpretation = interpretation,
    plot = graphique
  )
}

# --- Analyse 3 : régression linéaire multiple --------------------------------

#' Régression linéaire multiple : note ~ heures d'étude + taux de présence.
analyse_regression_multiple <- function(data, alpha = .inf_seuil_defaut) {
  alpha <- .inf_alpha(alpha)
  df <- .inf_data_frame(data)

  requises <- c("note_moyenne", "heures_etude", "taux_presence")
  manquantes <- setdiff(requises, names(df))
  if (length(manquantes) > 0) {
    stop(
      "Colonnes manquantes pour la régression linéaire multiple : ",
      paste(manquantes, collapse = ", "), ".",
      call. = FALSE
    )
  }

  analyse_df <- data.frame(
    note_moyenne = .inf_numerique(df$note_moyenne),
    heures_etude = .inf_numerique(df$heures_etude),
    taux_presence = .inf_numerique(df$taux_presence)
  )
  analyse_df <- stats::na.omit(analyse_df)
  n <- nrow(analyse_df)

  if (n < 4) {
    stop(
      "La régression linéaire multiple nécessite au moins 4 étudiants avec des données complètes.",
      call. = FALSE
    )
  }
  if (length(unique(analyse_df$heures_etude)) < 2 ||
      length(unique(analyse_df$taux_presence)) < 2) {
    stop(
      "La régression linéaire multiple nécessite une variation des heures d'étude et du taux de présence.",
      call. = FALSE
    )
  }

  modele <- stats::lm(note_moyenne ~ heures_etude + taux_presence, data = analyse_df)
  coefficients <- stats::coef(modele)
  if (any(is.na(coefficients))) {
    stop(
      "Le modèle de régression est singulier (prédicteurs colinéaires ou constants).",
      call. = FALSE
    )
  }

  resume_modele <- summary(modele)
  fstat <- resume_modele$fstatistic
  if (is.null(fstat)) {
    stop("Le test de significativité globale du modèle n'a pas pu être calculé.", call. = FALSE)
  }

  f_value <- unname(fstat[["value"]])
  df_num <- unname(fstat[["numdf"]])
  df_den <- unname(fstat[["dendf"]])
  p_value <- stats::pf(f_value, df_num, df_den, lower.tail = FALSE)
  rejet <- isTRUE(p_value < alpha)

  adj_r2 <- unname(resume_modele$adj.r.squared)
  b0 <- unname(coefficients[["(Intercept)"]])
  b1 <- unname(coefficients[["heures_etude"]])
  b2 <- unname(coefficients[["taux_presence"]])
  equation <- paste0(
    "Note estimée = ", .inf_fmt(b0, 3),
    " ", .inf_terme(b1, 3), " × heures d'étude",
    " ", .inf_terme(b2, 3), " × taux de présence"
  )

  decision <- paste0(
    .inf_comparaison_p(p_value, alpha),
    if (rejet) " : on rejette H0." else " : on ne rejette pas H0."
  )

  interpretation <- if (rejet) {
    sprintf(
      paste0(
        "Le modèle est globalement significatif (%s) : au moins un coefficient ",
        "est non nul. Toutes choses égales par ailleurs, une heure d'étude ",
        "supplémentaire est associée à une variation de %s point de note et un ",
        "point de taux de présence à une variation de %s point."
      ),
      .inf_comparaison_p(p_value, alpha),
      .inf_fmt(b1, 3), .inf_fmt(b2, 3)
    )
  } else {
    sprintf(
      paste0(
        "Le modèle n'est pas globalement significatif (%s) : les données ne ",
        "permettent pas de conclure qu'au moins un coefficient est non nul."
      ),
      .inf_comparaison_p(p_value, alpha)
    )
  }

  coef_tbl <- as.data.frame(resume_modele$coefficients)
  libelles_termes <- c(
    "(Intercept)" = "Constante",
    "heures_etude" = "Heures d'étude",
    "taux_presence" = "Taux de présence"
  )
  tableau_coefficients <- data.frame(
    Terme = unname(libelles_termes[rownames(coef_tbl)]),
    Estimation = unname(vapply(coef_tbl[[1]], .inf_fmt, character(1), digits = 3)),
    "Erreur standard" = unname(vapply(coef_tbl[[2]], .inf_fmt, character(1), digits = 3)),
    "t de Student" = unname(vapply(coef_tbl[[3]], .inf_fmt, character(1), digits = 3)),
    "p-value" = unname(vapply(coef_tbl[[4]], .inf_fmt_p, character(1))),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  analyse_df$note_estimee <- unname(stats::fitted(modele))
  graphique <- ggplot2::ggplot(
    analyse_df,
    ggplot2::aes(x = note_estimee, y = note_moyenne)
  ) +
    ggplot2::geom_point(alpha = 0.55, color = "#2563EB", size = 1.9) +
    ggplot2::geom_abline(
      intercept = 0, slope = 1,
      linetype = "dashed", color = "#DC2626", linewidth = 0.8
    ) +
    ggplot2::labs(
      title = "Notes observées et notes estimées par le modèle",
      x = "Note estimée (/20)",
      y = "Note observée (/20)"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  list(
    analyse = "regression",
    titre = "Régression linéaire multiple",
    question = "La note dépend-elle des heures d'étude et du taux de présence ?",
    h0 = "Les coefficients des heures d'étude et du taux de présence sont nuls.",
    h1 = "Au moins un coefficient est non nul.",
    seuil = alpha,
    methode = "Régression linéaire multiple (moindres carrés ordinaires) et test F global.",
    n = n,
    conditions_ok = TRUE,
    indicateurs = list(
      list(
        titre = "Étudiants analysés",
        valeur = .inf_fmt_n(n),
        detail = "Données complètes (na.omit)",
        icone = "users",
        theme = "primary"
      ),
      list(
        titre = "R² ajusté",
        valeur = .inf_fmt(adj_r2, 3),
        detail = paste0(.inf_fmt(100 * adj_r2, 1), " % de la variance expliquée"),
        icone = "chart-line",
        theme = "info"
      ),
      list(
        titre = "Statistique F",
        valeur = .inf_fmt(f_value, 3),
        detail = paste0("ddl = (", df_num, ", ", df_den, ")"),
        icone = "calculator",
        theme = "secondary"
      ),
      list(
        titre = "p-value globale",
        valeur = .inf_fmt_p(p_value),
        detail = paste0("Seuil de décision : ", .inf_fmt(100 * alpha, 0), " %"),
        icone = "gavel",
        theme = if (rejet) "success" else "secondary"
      )
    ),
    details = data.frame(
      Element = c(
        "Taille de l'échantillon",
        "Équation estimée du modèle",
        "Coefficient de détermination ajusté (R² ajusté)",
        "Test de significativité globale (F)",
        "p-value globale",
        "Seuil de décision",
        "Décision"
      ),
      Valeur = c(
        paste0(.inf_fmt_n(n), " étudiants"),
        equation,
        paste0(
          .inf_fmt(adj_r2, 3),
          " (", .inf_fmt(100 * adj_r2, 1), " % de la variance expliquée)"
        ),
        paste0("F(", df_num, ", ", df_den, ") = ", .inf_fmt(f_value, 3)),
        .inf_fmt_p(p_value),
        paste0(.inf_fmt(100 * alpha, 0), " %"),
        decision
      ),
      stringsAsFactors = FALSE
    ),
    tableau = tableau_coefficients,
    tableau_titre = "Coefficients estimés du modèle",
    decision = decision,
    rejet_h0 = rejet,
    interpretation = interpretation,
    plot = graphique
  )
}

# --- Point d'entrée métier appelé par le module ------------------------------

#' Exécute l'analyse inférentielle demandée sur le jeu de données joint actif.
#'
#' @param data data.frame (jeu nettoyé issu de la jointure MySQL × CSV).
#' @param analyse "spearman", "anova" ou "regression".
#' @param alpha seuil de significativité (0,05 par défaut).
#' @return Liste normalisée : hypothèses, indicateurs, détails, tableau,
#'   décision, interprétation et graphique.
executer_inference <- function(data, analyse = "spearman", alpha = .inf_seuil_defaut) {
  analyse <- as.character(analyse)[1]
  if (is.na(analyse) || !nzchar(analyse)) analyse <- "spearman"

  if (identical(analyse, "spearman") || grepl("spearman", analyse, ignore.case = TRUE)) {
    return(analyse_spearman(data, alpha))
  }
  if (identical(analyse, "anova") || grepl("anova", analyse, ignore.case = TRUE)) {
    return(analyse_anova_assiduite(data, alpha))
  }
  if (identical(analyse, "regression") || grepl("r[ée]gression", analyse, ignore.case = TRUE)) {
    return(analyse_regression_multiple(data, alpha))
  }

  stop("Analyse statistique non reconnue : ", analyse, call. = FALSE)
}

# --- Helpers d'interface (bslib / htmltools) ---------------------------------

.inf_ligne <- function(libelle, valeur, classe = NULL) {
  shiny::div(
    class = paste(c("inference-row", classe), collapse = " "),
    shiny::span(class = "inference-label", libelle),
    shiny::span(class = "inference-value", valeur)
  )
}

.inf_carte_info <- function(titre, message, icone = "circle-info") {
  bslib::card(
    bslib::card_header(shiny::icon(icone), titre),
    bslib::card_body(shiny::p(class = "mb-0 text-muted", message))
  )
}

.inf_tableau_html <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return(NULL)
  df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)

  entetes <- lapply(names(df), function(nom) {
    shiny::tags$th(scope = "col", nom)
  })
  lignes <- lapply(seq_len(nrow(df)), function(i) {
    cellules <- lapply(names(df), function(nom) {
      valeur <- df[[nom]][i]
      shiny::tags$td(if (length(valeur) == 0 || is.na(valeur)) "—" else as.character(valeur))
    })
    shiny::tags$tr(cellules)
  })

  shiny::div(
    class = "table-responsive",
    shiny::tags$table(
      class = "table table-sm table-striped align-middle mb-0",
      shiny::tags$thead(shiny::tags$tr(entetes)),
      shiny::tags$tbody(lignes)
    )
  )
}

# --- Module Shiny : interface ------------------------------------------------

mod_inference_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 340,
      title = "Analyse inférentielle",
      shiny::p(
        class = "sidebar-lead",
        "Choisissez l'analyse à appliquer aux données jointes actives."
      ),
      shiny::selectInput(
        inputId = ns("analyse"),
        label = "Analyse statistique",
        choices = c(
          "1. Corrélation de Spearman (heures × note)" = "spearman",
          "2. ANOVA à un facteur (note selon assiduité)" = "anova",
          "3. Régression linéaire multiple (note ~ heures + présence)" = "regression"
        ),
        selected = "spearman"
      ),
      shiny::div(
        class = "sidebar-note",
        shiny::tags$strong("Seuil de décision"),
        shiny::tags$p(
          class = "mb-0",
          "Les trois analyses sont évaluées au seuil de significativité α = 5 %. ",
          "Les valeurs manquantes sont écartées analyse par analyse (na.omit)."
        )
      )
    ),
    shiny::div(
      class = "inference-flow",
      shiny::uiOutput(ns("carte_hypotheses")),
      shiny::uiOutput(ns("carte_indicateurs")),
      shiny::uiOutput(ns("carte_details")),
      shiny::uiOutput(ns("carte_tableau")),
      bslib::card(
        class = "inference-graph-card",
        bslib::card_header(shiny::icon("chart-line"), "Graphique de diagnostic"),
        bslib::card_body(
          plotly::plotlyOutput(ns("graphique"), height = "420px")
        )
      ),
      shiny::uiOutput(ns("carte_conclusion"))
    )
  )
}

# --- Module Shiny : serveur --------------------------------------------------

mod_inference_server <- function(id, donnees) {
  shiny::moduleServer(id, function(input, output, session) {

    # État de l'analyse : "attente" (pas de données), "erreur" ou "ok".
    etat <- shiny::reactive({
      df <- tryCatch(donnees(), error = function(e) NULL)
      if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) {
        return(list(
          statut = "attente",
          message = paste0(
            "Aucune donnée jointe active. Importez un fichier CSV de mesures ",
            "pour lancer l'analyse inférentielle."
          )
        ))
      }

      analyse <- if (is.null(input$analyse)) "spearman" else input$analyse
      tryCatch(
        list(
          statut = "ok",
          resultat = executer_inference(df, analyse, alpha = .inf_seuil_defaut)
        ),
        error = function(e) list(statut = "erreur", message = conditionMessage(e))
      )
    })

    resultat_courant <- function() {
      etat_courant <- etat()
      if (!identical(etat_courant$statut, "ok")) return(NULL)
      etat_courant$resultat
    }

    output$carte_hypotheses <- shiny::renderUI({
      etat_courant <- etat()

      if (identical(etat_courant$statut, "attente")) {
        return(.inf_carte_info("Analyse en attente", etat_courant$message, "circle-info"))
      }
      if (identical(etat_courant$statut, "erreur")) {
        return(.inf_carte_info("Analyse impossible", etat_courant$message, "triangle-exclamation"))
      }

      res <- etat_courant$resultat
      bslib::card(
        bslib::card_header(
          shiny::icon("flask-vial"),
          paste0("1. Hypothèses — ", res$titre)
        ),
        bslib::card_body(
          .inf_ligne("H0", res$h0),
          .inf_ligne("H1", res$h1),
          .inf_ligne(
            "Seuil de décision",
            paste0(.inf_fmt(100 * res$seuil, 0), " %")
          ),
          .inf_ligne("Méthode", res$methode, "last")
        )
      )
    })

    output$carte_indicateurs <- shiny::renderUI({
      res <- resultat_courant()
      if (is.null(res)) return(NULL)

      boites <- lapply(res$indicateurs, function(indicateur) {
        bslib::value_box(
          title = indicateur$titre,
          value = indicateur$valeur,
          showcase = shiny::icon(indicateur$icone),
          theme = indicateur$theme,
          if (!is.null(indicateur$detail)) {
            shiny::p(class = "mb-0 small", indicateur$detail)
          }
        )
      })

      largeur <- if (length(boites) >= 4) 1 / 4 else 1 / 3
      do.call(bslib::layout_column_wrap, c(list(width = largeur), boites))
    })

    output$carte_details <- shiny::renderUI({
      res <- resultat_courant()
      if (is.null(res) || is.null(res$details) || nrow(res$details) == 0) return(NULL)

      lignes <- lapply(seq_len(nrow(res$details)), function(i) {
        .inf_ligne(
          res$details$Element[i],
          res$details$Valeur[i],
          if (i == nrow(res$details)) "last" else NULL
        )
      })

      bslib::card(
        class = if (isFALSE(res$conditions_ok)) "alerte-condition" else NULL,
        bslib::card_header(
          shiny::icon("list-check"),
          "2. Détails et conditions d'application"
        ),
        bslib::card_body(do.call(shiny::tagList, lignes))
      )
    })

    output$carte_tableau <- shiny::renderUI({
      res <- resultat_courant()
      if (is.null(res) || is.null(res$tableau) ||
          !is.data.frame(res$tableau) || nrow(res$tableau) == 0) {
        return(NULL)
      }

      bslib::card(
        bslib::card_header(
          shiny::icon("table"),
          paste0("3. ", res$tableau_titre)
        ),
        bslib::card_body(.inf_tableau_html(res$tableau))
      )
    })

    output$graphique <- plotly::renderPlotly({
      res <- resultat_courant()
      shiny::validate(shiny::need(
        !is.null(res),
        "Aucune analyse à afficher. Vérifiez les données jointes actives."
      ))
      shiny::validate(shiny::need(
        !is.null(res$plot),
        "Aucun graphique de diagnostic n'est disponible pour cette analyse."
      ))
      plotly::ggplotly(res$plot)
    })

    output$carte_conclusion <- shiny::renderUI({
      res <- resultat_courant()
      if (is.null(res)) return(NULL)

      bslib::card(
        class = if (isTRUE(res$rejet_h0)) "decision-rejet" else "decision-non-rejet",
        bslib::card_header(shiny::icon("gavel"), "4. Décision et conclusion"),
        bslib::card_body(
          .inf_ligne("Décision", res$decision),
          .inf_ligne("Conclusion", res$interpretation, "inference-conclusion last")
        )
      )
    })
  })
}
