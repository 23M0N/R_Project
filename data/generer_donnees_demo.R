# =============================================================================
# generer_donnees_demo.R - Génère un jeu de démonstration cohérent
# Projet : impact des heures d'étude sur les résultats des étudiants - Groupe 13
# =============================================================================
# Produit :
#   - data/etudiants_mysql.csv        : snapshot de la table MySQL "etudiants"
#                                        (utilisé si MySQL est indisponible)
#   - database/suivi_scolarite.csv    : CSV de suivi académique par défaut
#
# Exécution depuis la racine du projet :
#   Rscript data/generer_donnees_demo.R
# =============================================================================

set.seed(2027)

n <- 340L

# --- Profils étudiants (côté MySQL) -----------------------------------------
id_etudiant <- sprintf("ETU_%03d", seq_len(n))
filiere <- sample(
  c("Génie Informatique", "Génie Industriel"),
  n, replace = TRUE, prob = c(0.55, 0.45)
)
genre <- sample(c("Homme", "Femme"), n, replace = TRUE, prob = c(0.52, 0.48))
boursier <- sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.35, 0.65))

etudiants <- data.frame(
  id_etudiant = id_etudiant,
  filiere = filiere,
  genre = genre,
  boursier = boursier,
  stringsAsFactors = FALSE
)

# --- Mesures de suivi (côté CSV) --------------------------------------------
effet_filiere <- ifelse(filiere == "Génie Informatique", 1.1, 0)
heures_etude <- round(
  pmin(pmax(stats::rnorm(n, mean = 14 + effet_filiere, sd = 5), 1), 35),
  1
)
taux_presence <- round(
  pmin(pmax(stats::rnorm(n, mean = 86, sd = 8), 45), 100),
  1
)
note_moyenne <- 2.0 + 0.40 * heures_etude + 0.055 * taux_presence +
  ifelse(boursier == "Oui", 0.3, 0) + stats::rnorm(n, 0, 2.2)
note_moyenne <- round(pmin(pmax(note_moyenne, 0), 20), 2)
resultat <- ifelse(note_moyenne >= 10, "Validé", "Rattrapage")

suivi <- data.frame(
  id_etudiant = id_etudiant,
  heures_etude = heures_etude,
  taux_presence = taux_presence,
  note_moyenne = note_moyenne,
  resultat = resultat,
  stringsAsFactors = FALSE
)

# --- Quelques anomalies réalistes pour alimenter le journal de nettoyage ----
# Elles portent sur des identifiants présents dans les deux sources afin que
# l'onglet Qualité des Données montre de vraies exclusions.
suivi$taux_presence[1:4] <- 0        # présence nulle -> exclue
suivi$note_moyenne[5:6] <- 25        # note hors [0, 20] -> exclue
suivi$resultat[7] <- "Admis"         # variante harmonisée en "Validé"
suivi$taux_presence[8] <- NA         # valeur manquante -> exclue

# --- Écriture des fichiers --------------------------------------------------
if (!dir.exists("data")) dir.create("data", recursive = TRUE)
if (!dir.exists("database")) dir.create("database", recursive = TRUE)

utils::write.csv(
  etudiants,
  file = file.path("data", "etudiants_mysql.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

utils::write.csv(
  suivi,
  file = file.path("database", "suivi_scolarite.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8",
  na = ""
)

message(
  "Fichiers générés : data/etudiants_mysql.csv (", nrow(etudiants),
  " lignes) et database/suivi_scolarite.csv (", nrow(suivi), " lignes)."
)
