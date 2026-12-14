# ==============================================================================
# TÂCHE 2 : Nettoyage, Validation, Filtrage, Variables Dérivées,
#           Traçabilité et Export CSV (02_cleaning.R)
# Projet   : Analyse des performances étudiantes (R / MySQL / Shiny)
# Entrée   : `donnees_fusionnees` (data.frame produit par 3_connexion_mysql.R - Membre 1)
#            Ne lit aucun CSV brut et n'ouvre aucune connexion MySQL directement.
# Sorties  :
#   - $data   : data.frame nettoyé, filtré et enrichi (`donnees_nettoyees`)
#   - $audit  : journal de traçabilité étape par étape (`journal_nettoyage`)
#   - $rejets : détail des lignes supprimées avec motif (`lignes_rejetees`)
#   - $resume : indicateurs clés / KPIs pour Shiny (`resume_nettoyage`)
#   - Fichiers exportés : `donnees_nettoyees.csv` et `journal_nettoyage.csv` (UTF-8)
# ==============================================================================

#' Helper interne : ajoute une ligne au journal de traçabilité
ajouter_entree_journal <- function(journal, etape, colonne, anomalies, action, restantes) {
  rbind(
    journal,
    data.frame(
      Etape = etape,
      Colonne = colonne,
      Anomalies_Detectees = as.integer(anomalies),
      Action = action,
      Lignes_Restantes = as.integer(restantes),
      stringsAsFactors = FALSE
    )
  )
}

#' Helper interne : enregistre les lignes rejetées avec la raison du rejet
enregistrer_rejets <- function(rejets, df_rejet, colonne, motif) {
  if (nrow(df_rejet) == 0) {
    return(rejets)
  }
  df_tmp <- df_rejet
  df_tmp$Colonne_Anomalie <- colonne
  df_tmp$Motif_Rejet <- motif
  rbind(rejets, df_tmp)
}

#' Helper interne : détecte les valeurs manquantes (NA, vide, "NA", "null", etc.)
est_manquant <- function(x) {
  x_txt <- trimws(as.character(x))
  is.na(x) | x_txt == "" | tolower(x_txt) %in% c("na", "n/a", "null", "nan", "-")
}

#' Helper interne : normalise une chaîne (minuscules, sans accents ni encodage cassé)
normaliser_texte <- function(x) {
  out <- gsub("Ã©|Ã¨|Ãª", "e", trimws(as.character(x)))
  out <- gsub("Ã®|Ã¯", "i", out)
  out <- gsub("Ã´|Ã¶", "o", out)
  out <- gsub("Ã¹|Ã¼", "u", out)
  out <- gsub("Ã§", "c", out)
  out <- tolower(out)
  chartr("éèêëàâäîïôöùûüç", "eeeeaaaiioouuuc", out)
}

#' Exporte le data.frame nettoyé en CSV (UTF-8, sans numéros de lignes)
#' Réutilisable directement dans le downloadHandler() de l'application Shiny
exporter_donnees_csv <- function(df_propre, chemin_fichier = "donnees_nettoyees.csv") {
  dossier <- dirname(chemin_fichier)
  if (!dir.exists(dossier) && dossier != ".") {
    dir.create(dossier, recursive = TRUE)
  }
  write.csv(df_propre, file = chemin_fichier, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(chemin_fichier)
}

#' Exporte le journal de traçabilité en CSV (UTF-8)
exporter_journal_csv <- function(journal, chemin_fichier = "journal_nettoyage.csv") {
  dossier <- dirname(chemin_fichier)
  if (!dir.exists(dossier) && dossier != ".") {
    dir.create(dossier, recursive = TRUE)
  }
  write.csv(journal, file = chemin_fichier, row.names = FALSE, fileEncoding = "UTF-8")
  invisible(chemin_fichier)
}

#' Fonction principale de nettoyage, validation, filtrage et création de variables dérivées
#'
#' @param df_fusion Data frame `donnees_fusionnees` fourni par le Membre 1
#' @param filieres_connues Vecteur optionnel de filières autorisées. Par défaut
#'        `NULL` : aucun filtrage n'est appliqué et toutes les filières présentes
#'        dans la base MySQL sont conservées. Si un vecteur est fourni, seules
#'        ces filières sont retenues (avec harmonisation de la casse).
#' @param exclure_presence_nulle Booléen : TRUE pour exclure les lignes où taux_presence == 0
#' @param exporter_csv Booléen : TRUE pour exporter le CSV nettoyé sur le disque
#' @param chemin_csv Chemin du fichier CSV nettoyé
#' @param exporter_journal Booléen : TRUE pour exporter le journal d'audit en CSV
#' @param chemin_journal Chemin du fichier CSV du journal d'audit
#' @return Liste contenant $data, $audit, $rejets et $resume
nettoyer_donnees <- function(df_fusion,
                             filieres_connues = NULL,
                             exclure_presence_nulle = TRUE,
                             exporter_csv = FALSE,
                             chemin_csv = "donnees_nettoyees.csv",
                             exporter_journal = FALSE,
                             chemin_journal = "journal_nettoyage.csv") {

  # --- 0. Vérification que l'entrée correspond bien à la fusion du Membre 1 ---
  if (!is.data.frame(df_fusion)) {
    stop("L'entrée doit être le data.frame `donnees_fusionnees` produit par le Membre 1.")
  }

  colonnes_fusion_requises <- c(
    "id_etudiant", "filiere", "genre", "boursier",
    "heures_etude", "taux_presence", "note_moyenne", "resultat"
  )
  colonnes_manquantes <- setdiff(colonnes_fusion_requises, names(df_fusion))
  if (length(colonnes_manquantes) > 0) {
    stop(
      "Le tableau reçu ne correspond pas à la fusion complète du Membre 1. ",
      "Colonnes manquantes : ", paste(colonnes_manquantes, collapse = ", ")
    )
  }

  df <- as.data.frame(df_fusion, stringsAsFactors = FALSE)
  n_initial <- nrow(df)
  total_corrections <- 0L

  # Initialisation du journal de traçabilité
  journal <- data.frame(
    Etape = character(),
    Colonne = character(),
    Anomalies_Detectees = integer(),
    Action = character(),
    Lignes_Restantes = integer(),
    stringsAsFactors = FALSE
  )

  # Initialisation de la table des lignes rejetées (audit détaillé)
  rejets <- df[0, , drop = FALSE]
  rejets$Colonne_Anomalie <- character()
  rejets$Motif_Rejet <- character()

  journal <- ajouter_entree_journal(
    journal,
    etape = "0. Réception de la fusion",
    colonne = "Toutes",
    anomalies = 0,
    action = "Chargement de donnees_fusionnees (Membre 1)",
    restantes = n_initial
  )

  # ============================================================================
  # 1. id_etudiant : Manquants, Format incohérent
  # ============================================================================

  masque_id_na <- est_manquant(df$id_etudiant)
  n_id_na <- sum(masque_id_na)
  rejets <- enregistrer_rejets(rejets, df[masque_id_na, , drop = FALSE], "id_etudiant", "Valeur manquante")
  df <- df[!masque_id_na, , drop = FALSE]
  journal <- ajouter_entree_journal(
    journal,
    etape = "1a. Valeurs manquantes",
    colonne = "id_etudiant",
    anomalies = n_id_na,
    action = "Suppression des lignes sans identifiant",
    restantes = nrow(df)
  )

  id_avant <- as.character(df$id_etudiant)
  id_nettoye <- toupper(trimws(id_avant))
  n_id_corriges <- sum(id_nettoye != id_avant)
  df$id_etudiant <- id_nettoye
  total_corrections <- total_corrections + n_id_corriges
  journal <- ajouter_entree_journal(
    journal,
    etape = "1b. Standardisation casse/espaces",
    colonne = "id_etudiant",
    anomalies = n_id_corriges,
    action = "Mise en majuscules et suppression des espaces",
    restantes = nrow(df)
  )

  # Un identifiant valide est alphanumérique (lettres/chiffres) et peut
  # contenir '_', '-' ou '.'. On accepte ainsi ETU_001 comme les identifiants
  # d'un CSV importé par l'utilisateur (ex. PERSO_01, 2027-014).
  motif_id_valide <- "^[A-Z0-9][A-Z0-9_.-]*$"
  masque_id_format <- !grepl(motif_id_valide, df$id_etudiant)
  n_id_format <- sum(masque_id_format)
  rejets <- enregistrer_rejets(rejets, df[masque_id_format, , drop = FALSE], "id_etudiant", "Format incohérent (identifiant alphanumérique attendu)")
  df <- df[!masque_id_format, , drop = FALSE]
  journal <- ajouter_entree_journal(
    journal,
    etape = "1c. Format incohérent",
    colonne = "id_etudiant",
    anomalies = n_id_format,
    action = "Suppression des identifiants non alphanumériques",
    restantes = nrow(df)
  )

  # Les doublons d'identifiant sont traités à l'étape 5c, après validation des
  # mesures : on conserve ainsi la première occurrence réellement valide.

  # ============================================================================
  # 2. taux_presence : Manquants, Texte inattendu, Hors limites [0, 100]
  # ============================================================================

  masque_tp_na <- est_manquant(df$taux_presence)
  n_tp_na <- sum(masque_tp_na)
  rejets <- enregistrer_rejets(rejets, df[masque_tp_na, , drop = FALSE], "taux_presence", "Valeur manquante")
  df <- df[!masque_tp_na, , drop = FALSE]
  journal <- ajouter_entree_journal(
    journal,
    etape = "2a. Valeurs manquantes",
    colonne = "taux_presence",
    anomalies = n_tp_na,
    action = "Suppression des lignes avec taux manquant",
    restantes = nrow(df)
  )

  tp_txt <- trimws(as.character(df$taux_presence))
  tp_prepare <- gsub("%$", "", gsub(",", ".", tp_txt))
  tp_num <- suppressWarnings(as.numeric(tp_prepare))
  masque_tp_texte <- is.na(tp_num)
  n_tp_texte <- sum(masque_tp_texte)
  rejets <- enregistrer_rejets(rejets, df[masque_tp_texte, , drop = FALSE], "taux_presence", "Texte inattendu / non numérique")
  df <- df[!masque_tp_texte, , drop = FALSE]
  df$taux_presence <- tp_num[!masque_tp_texte]
  journal <- ajouter_entree_journal(
    journal,
    etape = "2b. Texte inattendu",
    colonne = "taux_presence",
    anomalies = n_tp_texte,
    action = "Suppression des valeurs non numériques",
    restantes = nrow(df)
  )

  masque_tp_bornes <- df$taux_presence < 0 | df$taux_presence > 100
  n_tp_bornes <- sum(masque_tp_bornes)
  rejets <- enregistrer_rejets(rejets, df[masque_tp_bornes, , drop = FALSE], "taux_presence", "Valeur hors limites [0, 100]")
  df <- df[!masque_tp_bornes, , drop = FALSE]
  journal <- ajouter_entree_journal(
    journal,
    etape = "2c. Valeurs hors limites",
    colonne = "taux_presence",
    anomalies = n_tp_bornes,
    action = "Suppression des valeurs hors [0, 100]",
    restantes = nrow(df)
  )

  # ============================================================================
  # 3. note_moyenne : Manquants, Texte inattendu, Hors limites [0, 20]
  # ============================================================================

  masque_note_na <- est_manquant(df$note_moyenne)
  n_note_na <- sum(masque_note_na)
  rejets <- enregistrer_rejets(rejets, df[masque_note_na, , drop = FALSE], "note_moyenne", "Valeur manquante")
  df <- df[!masque_note_na, , drop = FALSE]
  journal <- ajouter_entree_journal(
    journal,
    etape = "3a. Valeurs manquantes",
    colonne = "note_moyenne",
    anomalies = n_note_na,
    action = "Suppression des lignes avec note manquante",
    restantes = nrow(df)
  )

  note_txt <- trimws(as.character(df$note_moyenne))
  note_prepare <- gsub(",", ".", note_txt)
  note_num <- suppressWarnings(as.numeric(note_prepare))
  masque_note_texte <- is.na(note_num)
  n_note_texte <- sum(masque_note_texte)
  rejets <- enregistrer_rejets(rejets, df[masque_note_texte, , drop = FALSE], "note_moyenne", "Texte inattendu / non numérique")
  df <- df[!masque_note_texte, , drop = FALSE]
  df$note_moyenne <- note_num[!masque_note_texte]
  journal <- ajouter_entree_journal(
    journal,
    etape = "3b. Texte inattendu",
    colonne = "note_moyenne",
    anomalies = n_note_texte,
    action = "Suppression des valeurs non numériques",
    restantes = nrow(df)
  )

  masque_note_bornes <- df$note_moyenne < 0 | df$note_moyenne > 20
  n_note_bornes <- sum(masque_note_bornes)
  rejets <- enregistrer_rejets(rejets, df[masque_note_bornes, , drop = FALSE], "note_moyenne", "Valeur hors limites [0, 20]")
  df <- df[!masque_note_bornes, , drop = FALSE]
  journal <- ajouter_entree_journal(
    journal,
    etape = "3c. Valeurs hors limites",
    colonne = "note_moyenne",
    anomalies = n_note_bornes,
    action = "Suppression des valeurs hors [0, 20]",
    restantes = nrow(df)
  )

  # ============================================================================
  # 3bis. heures_etude : Manquants, Texte inattendu, Hors limites [0, 80]
  # ============================================================================

  masque_heures_na <- est_manquant(df$heures_etude)
  n_heures_na <- sum(masque_heures_na)
  rejets <- enregistrer_rejets(rejets, df[masque_heures_na, , drop = FALSE], "heures_etude", "Valeur manquante")
  df <- df[!masque_heures_na, , drop = FALSE]
  journal <- ajouter_entree_journal(
    journal,
    etape = "3d. Valeurs manquantes",
    colonne = "heures_etude",
    anomalies = n_heures_na,
    action = "Suppression des lignes sans heures d'étude",
    restantes = nrow(df)
  )

  heures_txt <- trimws(as.character(df$heures_etude))
  heures_num <- suppressWarnings(as.numeric(gsub(",", ".", heures_txt)))
  masque_heures_texte <- is.na(heures_num)
  n_heures_texte <- sum(masque_heures_texte)
  rejets <- enregistrer_rejets(rejets, df[masque_heures_texte, , drop = FALSE], "heures_etude", "Texte inattendu / non numérique")
  df <- df[!masque_heures_texte, , drop = FALSE]
  df$heures_etude <- heures_num[!masque_heures_texte]
  journal <- ajouter_entree_journal(
    journal,
    etape = "3e. Texte inattendu",
    colonne = "heures_etude",
    anomalies = n_heures_texte,
    action = "Suppression des valeurs non numériques",
    restantes = nrow(df)
  )

  masque_heures_bornes <- df$heures_etude < 0 | df$heures_etude > 80
  n_heures_bornes <- sum(masque_heures_bornes)
  rejets <- enregistrer_rejets(rejets, df[masque_heures_bornes, , drop = FALSE], "heures_etude", "Valeur hors limites [0, 80]")
  df <- df[!masque_heures_bornes, , drop = FALSE]
  journal <- ajouter_entree_journal(
    journal,
    etape = "3f. Valeurs hors limites",
    colonne = "heures_etude",
    anomalies = n_heures_bornes,
    action = "Suppression des valeurs hors [0, 80]",
    restantes = nrow(df)
  )

  # ============================================================================
  # 4. resultat : Manquants, Fautes de saisie, Harmonisation ("Validé" / "Rattrapage")
  # ============================================================================

  masque_res_na <- est_manquant(df$resultat)
  n_res_na <- sum(masque_res_na)
  rejets <- enregistrer_rejets(rejets, df[masque_res_na, , drop = FALSE], "resultat", "Valeur manquante")
  df <- df[!masque_res_na, , drop = FALSE]
  journal <- ajouter_entree_journal(
    journal,
    etape = "4a. Valeurs manquantes",
    colonne = "resultat",
    anomalies = n_res_na,
    action = "Suppression des lignes sans résultat",
    restantes = nrow(df)
  )

  res_avant <- as.character(df$resultat)
  res_norm <- normaliser_texte(res_avant)

  variantes_valide <- c(
    "valide", "validee", "valider", "valid", "val",
    "admis", "admise", "admi", "reussi", "reussie", "reussite", "pass", "oui"
  )
  variantes_rattrapage <- c(
    "rattrapage", "ratrapage", "rattrappage", "rattr", "rat",
    "ajourne", "ajournee", "ajourn", "echec", "recale", "non valide", "fail", "non"
  )

  res_harmonise <- ifelse(
    res_norm %in% variantes_valide, "Validé",
    ifelse(res_norm %in% variantes_rattrapage, "Rattrapage", NA_character_)
  )

  n_harmonisations <- sum(!is.na(res_harmonise) & res_harmonise != res_avant)
  total_corrections <- total_corrections + n_harmonisations
  journal <- ajouter_entree_journal(
    journal,
    etape = "4b. Harmonisation des catégories",
    colonne = "resultat",
    anomalies = n_harmonisations,
    action = "Standardisation en 'Validé' / 'Rattrapage'",
    restantes = nrow(df)
  )

  masque_res_invalide <- is.na(res_harmonise)
  n_res_invalide <- sum(masque_res_invalide)
  rejets <- enregistrer_rejets(rejets, df[masque_res_invalide, , drop = FALSE], "resultat", "Catégorie incohérente / non reconnue")
  df <- df[!masque_res_invalide, , drop = FALSE]
  df$resultat <- res_harmonise[!masque_res_invalide]
  journal <- ajouter_entree_journal(
    journal,
    etape = "4c. Catégories incohérentes",
    colonne = "resultat",
    anomalies = n_res_invalide,
    action = "Suppression des catégories non reconnues",
    restantes = nrow(df)
  )

  # ============================================================================
  # 5. Nettoyage léger des colonnes issues de MySQL & FILTRAGE DES OBSERVATIONS
  # ============================================================================

  for (col in c("filiere", "genre", "boursier")) {
    df[[col]] <- trimws(as.character(df[[col]]))
  }

  # 5a. Filtrage optionnel des filières.
  #     Par défaut (filieres_connues = NULL), toutes les filières issues de
  #     MySQL sont conservées : aucune nouvelle filière n'est supprimée.
  if (!is.null(filieres_connues) && length(filieres_connues) > 0) {
    filieres_norm_autorisees <- normaliser_texte(filieres_connues)
    filieres_norm_obs <- normaliser_texte(df$filiere)
    idx_match <- match(filieres_norm_obs, filieres_norm_autorisees)
    masque_filiere_connue <- !est_manquant(df$filiere) & !is.na(idx_match)

    # Harmoniser l'orthographe/casse selon le référentiel fourni
    filiere_avant <- df$filiere[masque_filiere_connue]
    filiere_harmonisee <- filieres_connues[idx_match[masque_filiere_connue]]
    n_filiere_corrigee <- sum(filiere_harmonisee != filiere_avant)
    total_corrections <- total_corrections + n_filiere_corrigee

    n_filiere_inconnue <- sum(!masque_filiere_connue)
    rejets <- enregistrer_rejets(
      rejets,
      df[!masque_filiere_connue, , drop = FALSE],
      "filiere",
      paste0("Filière inconnue / hors périmètre (attendu : ", paste(filieres_connues, collapse = ", "), ")")
    )
    df <- df[masque_filiere_connue, , drop = FALSE]
    df$filiere <- filiere_harmonisee

    journal <- ajouter_entree_journal(
      journal,
      etape = "5a. Filtrage filières",
      colonne = "filiere",
      anomalies = n_filiere_inconnue,
      action = paste0(
        "Conservation des filières autorisées (",
        paste(filieres_connues, collapse = " / "),
        ") ; ", n_filiere_corrigee, " casse/orthographe harmonisée(s)"
      ),
      restantes = nrow(df)
    )
  } else {
    journal <- ajouter_entree_journal(
      journal,
      etape = "5a. Filtrage filières",
      colonne = "filiere",
      anomalies = 0L,
      action = "Filtrage désactivé : toutes les filières présentes dans MySQL sont conservées",
      restantes = nrow(df)
    )
  }

  # 5b. Exclure présence nulle (taux_presence == 0) si exigé par l'analyse
  if (isTRUE(exclure_presence_nulle)) {
    masque_presence_nulle <- df$taux_presence <= 0
    n_presence_nulle <- sum(masque_presence_nulle)
    rejets <- enregistrer_rejets(
      rejets,
      df[masque_presence_nulle, , drop = FALSE],
      "taux_presence",
      "Présence nulle (taux_presence == 0) exclue pour l'analyse"
    )
    df <- df[!masque_presence_nulle, , drop = FALSE]

    journal <- ajouter_entree_journal(
      journal,
      etape = "5b. Exclusion présence nulle",
      colonne = "taux_presence",
      anomalies = n_presence_nulle,
      action = "Exclusion des observations à présence nulle (taux_presence == 0)",
      restantes = nrow(df)
    )
  } else {
    journal <- ajouter_entree_journal(
      journal,
      etape = "5b. Exclusion présence nulle",
      colonne = "taux_presence",
      anomalies = 0L,
      action = "Option désactivée (présence nulle conservée)",
      restantes = nrow(df)
    )
  }

  # ============================================================================
  # 5c. Doublons d'identifiant
  # ============================================================================
  # Le traitement intervient après la validation des mesures et des profils :
  # si la première occurrence d'un identifiant est invalide, la suivante peut
  # être conservée. La première ligne valide est gardée.
  masque_doublons <- duplicated(df$id_etudiant)
  n_doublons <- sum(masque_doublons)
  rejets <- enregistrer_rejets(
    rejets,
    df[masque_doublons, , drop = FALSE],
    "id_etudiant",
    "Doublon d'identifiant"
  )
  df <- df[!masque_doublons, , drop = FALSE]
  journal <- ajouter_entree_journal(
    journal,
    etape = "5c. Doublons",
    colonne = "id_etudiant",
    anomalies = n_doublons,
    action = "Suppression des doublons (1re occurrence valide conservée)",
    restantes = nrow(df)
  )

  # ============================================================================
  # 6. VARIABLES DÉRIVÉES (mention sur la note et niveau d'assiduité)
  # ============================================================================

  # Mention académique calculée à partir de note_moyenne (sur 20)
  df$mention <- ifelse(
    df$note_moyenne >= 16, "Très Bien",
    ifelse(
      df$note_moyenne >= 14, "Bien",
      ifelse(
        df$note_moyenne >= 12, "Assez Bien",
        ifelse(df$note_moyenne >= 10, "Passable", "Insuffisant")
      )
    )
  )

  # Niveau d'assiduité calculé à partir de taux_presence (en %)
  df$niveau_assiduite <- ifelse(
    df$taux_presence >= 90, "Élevée",
    ifelse(df$taux_presence >= 75, "Moyenne", "Faible")
  )

  # Alias attendu par le rapport R Markdown.
  df$assiduite <- df$niveau_assiduite

  # Niveau d'étude hebdomadaire (classes d'heures d'étude) attendu par le
  # rapport et par les exports.
  breaks_heures <- c(-Inf, 5, 10, 15, 20, Inf)
  labels_heures <- c(
    "Faible (0-5 h)", "Modéré (5-10 h)", "Soutenu (10-15 h)",
    "Intense (15-20 h)", "Très intense (>20 h)"
  )
  df$niveau_etude_hebdo <- as.character(
    cut(
      df$heures_etude,
      breaks = breaks_heures,
      labels = labels_heures,
      right = FALSE,
      include.lowest = TRUE
    )
  )

  journal <- ajouter_entree_journal(
    journal,
    etape = "6. Variables dérivées",
    colonne = "mention, niveau_assiduite, niveau_etude_hebdo",
    anomalies = 0L,
    action = paste0(
      "Création de `mention`, `niveau_assiduite`, `assiduite` et ",
      "`niveau_etude_hebdo` sur ", nrow(df), " lignes"
    ),
    restantes = nrow(df)
  )

  rownames(df) <- NULL
  rownames(rejets) <- NULL

  # ============================================================================
  # 7. Résumé chiffré (KPIs pour Shiny) et Exports CSV
  # ============================================================================
  n_final <- nrow(df)
  n_supprimees <- n_initial - n_final
  taux_conservation <- if (n_initial > 0) round((n_final / n_initial) * 100, 2) else 0

  resume <- list(
    lignes_initiales = n_initial,
    lignes_finales = n_final,
    lignes_supprimees = n_supprimees,
    corrections_effectuees = total_corrections,
    taux_conservation_pct = taux_conservation
  )

  if (isTRUE(exporter_csv)) {
    exporter_donnees_csv(df, chemin_fichier = chemin_csv)
  }

  if (isTRUE(exporter_journal)) {
    exporter_journal_csv(journal, chemin_fichier = chemin_journal)
  }

  return(list(
    data = df,
    audit = journal,
    rejets = rejets,
    resume = resume
  ))
}

# ==============================================================================
# Aucune exécution automatique : ce module est chargé par global.R et ses
# fonctions sont appelées uniquement par server.R.
# ==============================================================================