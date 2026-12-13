# =============================================================================
# 04_inference.R - Tests statistiques de l'onglet Inférence
# Projet : impact des heures d'étude sur les résultats des étudiants - Groupe 13
# =============================================================================
# Fonction appelée par server.R :
#   executer_inference(data, analyse, alpha, var_khi2)
#
# Retourne une liste normalisée :
#   question, h0, h1, methode, conditions_ok, detail_conditions,
#   statistique, p_value, ic_95, rejet_h0, decision, interpretation, plot
# =============================================================================

# --- Helpers internes --------------------------------------------------------

.inf_numerique <- function(x) {
  suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)))))
}

.inf_normaliser <- function(x) {
  x <- iconv(as.character(x), from = "", to = "ASCII//TRANSLIT")
  tolower(trimws(x))
}

.inf_resultat_binaire <- function(x) {
  x_norm <- .inf_normaliser(x)
  ifelse(
    grepl("valid|admis|reuss|pass|oui", x_norm),
    "Réussite",
    ifelse(
      grepl("rattrap|ajourn|echec|recale|fail|non", x_norm),
      "Rattrapage",
      NA_character_
    )
  )
}

.inf_decision <- function(p_value, alpha) {
  if (is.na(p_value)) return(NA)
  isTRUE(p_value < alpha)
}

.inf_phrase_decision <- function(rejet, alpha) {
  if (is.na(rejet)) return("Décision impossible : p-value indisponible.")
  if (isTRUE(rejet)) {
    paste0(
      "Au seuil α = ", format(alpha, decimal.mark = ","),
      ", on rejette H0 : la différence observée est statistiquement significative."
    )
  } else {
    paste0(
      "Au seuil α = ", format(alpha, decimal.mark = ","),
      ", on ne rejette pas H0 : les données ne permettent pas de conclure à une différence significative."
    )
  }
}

.inf_p_affichage <- function(p) {
  if (is.null(p) || length(p) == 0 || is.na(p)) return("indisponible")
  if (p < 0.001) return("< 0,001")
  format(round(p, 4), decimal.mark = ",", scientific = FALSE)
}

.inf_preparer_notes <- function(data) {
  df <- as.data.frame(data, stringsAsFactors = FALSE)
  if (!"note_moyenne" %in% names(df)) {
    stop("La colonne 'note_moyenne' est absente du jeu de données.", call. = FALSE)
  }
  df$note_moyenne <- .inf_numerique(df$note_moyenne)
  df
}

.inf_niveau_etude <- function(df) {
  if ("niveau_etude_hebdo" %in% names(df)) {
    return(as.character(df$niveau_etude_hebdo))
  }
  if (!"heures_etude" %in% names(df)) {
    stop("La colonne 'heures_etude' est absente du jeu de données.", call. = FALSE)
  }
  heures <- .inf_numerique(df$heures_etude)
  as.character(cut(
    heures,
    breaks = c(-Inf, 5, 10, 15, 20, Inf),
    labels = c("0-5 h", "5-10 h", "10-15 h", "15-20 h", ">20 h"),
    right = FALSE,
    include.lowest = TRUE
  ))
}

# --- Analyse 1 : comparaison de moyennes -------------------------------------

.inf_comparaison_moyennes <- function(data, alpha) {
  df <- .inf_preparer_notes(data)
  if (!"resultat" %in% names(df)) {
    stop("La colonne 'resultat' est absente du jeu de données.", call. = FALSE)
  }

  df$groupe <- .inf_resultat_binaire(df$resultat)
  df <- df[!is.na(df$groupe) & !is.na(df$note_moyenne), , drop = FALSE]
  effectifs <- table(df$groupe)

  if (length(effectifs) < 2 || any(effectifs < 2)) {
    stop(
      "La comparaison de moyennes nécessite au moins deux observations ",
      "dans chacun des groupes Réussite et Rattrapage.",
      call. = FALSE
    )
  }

  test <- stats::t.test(note_moyenne ~ groupe, data = df, var.equal = FALSE)
  p_value <- unname(test$p.value)
  rejet <- .inf_decision(p_value, alpha)

  detail <- paste0(
    "Effectifs : ",
    paste(paste0(names(effectifs), " = ", as.integer(effectifs)), collapse = " ; "),
    ". Test de Welch (variances inégales). ",
    if (all(effectifs >= 30)) {
      "Effectifs ≥ 30 : l'approximation normale est acceptable."
    } else {
      "Effectifs < 30 : l'approximation normale reste prudente."
    }
  )

  graphique <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = groupe, y = note_moyenne, fill = groupe)
  ) +
    ggplot2::geom_boxplot(alpha = 0.75, show.legend = FALSE) +
    ggplot2::geom_jitter(width = 0.12, alpha = 0.35, size = 1.4) +
    ggplot2::labs(
      title = "Notes moyennes : réussite vs rattrapage",
      x = "Groupe",
      y = "Note moyenne (/20)"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  list(
    question = "Les étudiants en réussite et en rattrapage ont-ils une note moyenne différente ?",
    h0 = "Les notes moyennes des deux groupes sont égales (μ_réussite = μ_rattrapage).",
    h1 = "Les notes moyennes des deux groupes sont différentes (μ_réussite ≠ μ_rattrapage).",
    methode = "Test t de Student pour échantillons indépendants (Welch), bilatéral.",
    conditions_ok = all(effectifs >= 2),
    detail_conditions = detail,
    statistique = unname(test$statistic),
    p_value = p_value,
    ic_95 = as.numeric(test$conf.int),
    rejet_h0 = rejet,
    decision = .inf_phrase_decision(rejet, alpha),
    interpretation = paste0(
      "p-value = ", .inf_p_affichage(p_value),
      ". Les étudiants en réussite ont une note moyenne de ",
      format(round(mean(df$note_moyenne[df$groupe == "Réussite"]), 2), decimal.mark = ","),
      "/20 contre ",
      format(round(mean(df$note_moyenne[df$groupe == "Rattrapage"]), 2), decimal.mark = ","),
      "/20 pour le groupe rattrapage."
    ),
    plot = graphique
  )
}

# --- Analyse 2 : ANOVA -------------------------------------------------------

.inf_anova <- function(data, alpha) {
  df <- .inf_preparer_notes(data)
  df$groupe <- .inf_niveau_etude(df)
  df <- df[!is.na(df$groupe) & !is.na(df$note_moyenne), , drop = FALSE]
  df$groupe <- droplevels(as.factor(df$groupe))
  effectifs <- table(df$groupe)

  if (nlevels(df$groupe) < 2 || any(effectifs < 2)) {
    stop(
      "L'ANOVA nécessite au moins deux niveaux d'étude, avec au moins ",
      "deux observations par niveau.",
      call. = FALSE
    )
  }

  modele <- stats::aov(note_moyenne ~ groupe, data = df)
  tableau <- summary(modele)[[1]]
  statistique <- unname(tableau[["F value"]][1])
  p_value <- unname(tableau[["Pr(>F)"]][1])
  rejet <- .inf_decision(p_value, alpha)

  detail <- paste0(
    "Effectifs par niveau : ",
    paste(paste0(names(effectifs), " = ", as.integer(effectifs)), collapse = " ; "),
    ". L'ANOVA à un facteur compare les moyennes entre niveaux d'étude."
  )

  graphique <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = groupe, y = note_moyenne, fill = groupe)
  ) +
    ggplot2::geom_boxplot(alpha = 0.75, show.legend = FALSE) +
    ggplot2::labs(
      title = "Distribution des notes par niveau d'étude",
      x = "Niveau d'étude hebdomadaire",
      y = "Note moyenne (/20)"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  list(
    question = "La note moyenne varie-t-elle selon le niveau d'étude hebdomadaire ?",
    h0 = "Les notes moyennes sont identiques dans tous les niveaux d'étude.",
    h1 = "Au moins un niveau d'étude présente une note moyenne différente.",
    methode = "ANOVA à un facteur (F de Fisher).",
    conditions_ok = nlevels(df$groupe) >= 2 && all(effectifs >= 2),
    detail_conditions = detail,
    statistique = statistique,
    p_value = p_value,
    ic_95 = "Non applicable",
    rejet_h0 = rejet,
    decision = .inf_phrase_decision(rejet, alpha),
    interpretation = paste0(
      "p-value = ", .inf_p_affichage(p_value),
      ". La variabilité inter-niveaux est comparée à la variabilité intra-niveau."
    ),
    plot = graphique
  )
}

# --- Analyse 3 : test du Khi-2 ----------------------------------------------

.inf_khi2 <- function(data, alpha, var_khi2 = "boursier") {
  df <- as.data.frame(data, stringsAsFactors = FALSE)
  if (!"resultat" %in% names(df)) {
    stop("La colonne 'resultat' est absente du jeu de données.", call. = FALSE)
  }

  variable <- if (is.null(var_khi2) || !nzchar(as.character(var_khi2)[1])) {
    "boursier"
  } else {
    as.character(var_khi2)[1]
  }
  if (!variable %in% names(df)) {
    stop("La variable '", variable, "' est absente du jeu de données.", call. = FALSE)
  }

  df$resultat <- as.character(df$resultat)
  df$variable <- as.character(df[[variable]])
  df <- df[!is.na(df$resultat) & !is.na(df$variable), , drop = FALSE]

  tableau <- table(df$variable, df$resultat)
  if (nrow(tableau) < 2 || ncol(tableau) < 2) {
    stop(
      "Le test du Khi-2 nécessite au moins deux modalités pour la variable ",
      "et pour le résultat.",
      call. = FALSE
    )
  }

  test <- suppressWarnings(stats::chisq.test(tableau))
  simulé <- any(test$expected < 5)
  if (simulé) {
    test <- suppressWarnings(stats::chisq.test(tableau, simulate.p.value = TRUE, B = 2000))
  }

  p_value <- unname(test$p.value)
  rejet <- .inf_decision(p_value, alpha)

  detail <- paste0(
    "Table de contingence ", nrow(tableau), " x ", ncol(tableau),
    ". ",
    if (simulé) {
      paste0(
        "Certains effectifs théoriques sont < 5 : p-value simulée (B = 2000), ",
        "correction appliquée : le test reste valide."
      )
    } else {
      "Tous les effectifs théoriques sont ≥ 5 : conditions respectées."
    }
  )

  donnees_barres <- as.data.frame(tableau)
  names(donnees_barres) <- c("Modalite", "Resultat", "Freq")

  graphique <- ggplot2::ggplot(
    donnees_barres,
    ggplot2::aes(x = Modalite, y = Freq, fill = Resultat)
  ) +
    ggplot2::geom_col(position = "fill") +
    ggplot2::scale_y_continuous(
      labels = function(x) paste0(round(x * 100), " %")
    ) +
    ggplot2::labs(
      title = paste("Répartition du résultat selon", variable),
      x = variable,
      y = "Proportion",
      fill = "Résultat"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  list(
    question = paste("Le résultat académique est-il indépendant de la variable", variable, "?"),
    h0 = paste0("Les variables '", variable, "' et 'resultat' sont indépendantes."),
    h1 = paste0("Les variables '", variable, "' et 'resultat' ne sont pas indépendantes."),
    methode = if (simulé) {
      "Test du Khi-2 avec p-value simulée (Monte-Carlo)."
    } else {
      "Test du Khi-2 d'indépendance."
    },
    conditions_ok = !simulé,
    detail_conditions = detail,
    statistique = unname(test$statistic),
    p_value = p_value,
    ic_95 = "Non applicable",
    rejet_h0 = rejet,
    decision = .inf_phrase_decision(rejet, alpha),
    interpretation = paste0(
      "p-value = ", .inf_p_affichage(p_value),
      if (rejet) {
        " : il existe une association statistique entre les deux variables."
      } else {
        " : aucune association statistique n'est mise en évidence."
      }
    ),
    plot = graphique
  )
}

# --- Analyse 4 : régression linéaire ----------------------------------------

.inf_regression <- function(data, alpha) {
  df <- as.data.frame(data, stringsAsFactors = FALSE)
  colonnes <- c("note_moyenne", "heures_etude", "taux_presence")
  manquantes <- setdiff(colonnes, names(df))
  if (length(manquantes) > 0) {
    stop(
      "Colonnes manquantes pour la régression : ",
      paste(manquantes, collapse = ", "),
      ".",
      call. = FALSE
    )
  }

  df$note_moyenne <- .inf_numerique(df$note_moyenne)
  df$heures_etude <- .inf_numerique(df$heures_etude)
  df$taux_presence <- .inf_numerique(df$taux_presence)
  df <- df[
    !is.na(df$note_moyenne) & !is.na(df$heures_etude) & !is.na(df$taux_presence),
    ,
    drop = FALSE
  ]

  if (nrow(df) < 10) {
    stop("La régression nécessite au moins 10 observations complètes.", call. = FALSE)
  }

  modele <- stats::lm(note_moyenne ~ heures_etude + taux_presence, data = df)
  resume <- summary(modele)
  fstat <- resume$fstatistic
  statistique <- unname(fstat["value"])
  p_value <- stats::pf(
    fstat["value"], fstat["numdf"], fstat["dendf"],
    lower.tail = FALSE
  )
  rejet <- .inf_decision(p_value, alpha)

  intervalle <- tryCatch(
    stats::confint(modele, parm = "heures_etude", level = 1 - alpha),
    error = function(e) NULL
  )
  ic_95 <- if (is.null(intervalle)) "Non applicable" else as.numeric(intervalle)

  residus <- stats::residuals(modele)
  normalite <- if (length(residus) <= 5000) {
    suppressWarnings(stats::shapiro.test(residus)$p.value)
  } else {
    NA_real_
  }

  detail <- paste0(
    "n = ", nrow(df),
    " ; R² = ", format(round(resume$r.squared, 3), decimal.mark = ","),
    " ; R² ajusté = ", format(round(resume$adj.r.squared, 3), decimal.mark = ","),
    if (!is.na(normalite)) {
      paste0(
        " ; normalité des résidus (Shapiro) p = ",
        .inf_p_affichage(normalite)
      )
    } else {
      ""
    },
    "."
  )

  graphique <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = heures_etude, y = note_moyenne)
  ) +
    ggplot2::geom_point(alpha = 0.6, color = "#2563EB", size = 1.8) +
    ggplot2::geom_smooth(method = "lm", se = TRUE, color = "#DC2626") +
    ggplot2::labs(
      title = "Régression : note moyenne selon les heures d'étude",
      x = "Heures d'étude par semaine",
      y = "Note moyenne (/20)"
    ) +
    ggplot2::theme_minimal(base_size = 12)

  list(
    question = "Les heures d'étude et le taux de présence expliquent-ils la note moyenne ?",
    h0 = "Aucune relation linéaire : tous les coefficients de régression sont nuls.",
    h1 = "Au moins un prédicteur est associé linéairement à la note moyenne.",
    methode = "Régression linéaire multiple (note ~ heures d'étude + présence).",
    conditions_ok = nrow(df) >= 10,
    detail_conditions = detail,
    statistique = statistique,
    p_value = p_value,
    ic_95 = ic_95,
    rejet_h0 = rejet,
    decision = .inf_phrase_decision(rejet, alpha),
    interpretation = paste0(
      "p-value globale = ", .inf_p_affichage(p_value),
      ". Une heure d'étude supplémentaire est associée à ",
      format(round(unname(stats::coef(modele)["heures_etude"]), 3), decimal.mark = ","),
      " point de note en moyenne, toutes choses égales par ailleurs (R² = ",
      format(round(resume$r.squared, 3), decimal.mark = ","), ")."
    ),
    plot = graphique
  )
}

# --- Point d'entrée appelé par server.R -------------------------------------

executer_inference <- function(data, analyse, alpha = 0.05, var_khi2 = NULL) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    stop("Aucune donnée nettoyée disponible pour l'inférence.", call. = FALSE)
  }
  alpha <- suppressWarnings(as.numeric(alpha)[1])
  if (is.na(alpha) || alpha <= 0 || alpha >= 1) alpha <- 0.05
  analyse <- as.character(analyse)[1]

  if (grepl("Comparaison de moyennes", analyse, ignore.case = TRUE)) {
    return(.inf_comparaison_moyennes(data, alpha))
  }
  if (grepl("ANOVA", analyse, ignore.case = TRUE)) {
    return(.inf_anova(data, alpha))
  }
  if (grepl("Khi-2", analyse, ignore.case = TRUE)) {
    return(.inf_khi2(data, alpha, var_khi2))
  }
  if (grepl("Régression", analyse, ignore.case = TRUE)) {
    return(.inf_regression(data, alpha))
  }

  stop("Analyse statistique non reconnue : ", analyse, call. = FALSE)
}
