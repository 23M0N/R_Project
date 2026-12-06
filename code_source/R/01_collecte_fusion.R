# 1. Installation et chargement des packages nécessaires
if (!require("DBI")) install.packages("DBI")
if (!require("RMariaDB")) install.packages("RMariaDB")
if (!require("dplyr")) install.packages("dplyr")
if (!require("rstudioapi")) install.packages("rstudioapi")

library(DBI)
library(RMariaDB)
library(dplyr)
library(rstudioapi)

# 2. Définition de la fonction d'intégration dynamique
# Le fichier CSV n'est plus figé : c'est une variable ('chemin_csv') importée par l'utilisateur
importer_et_fusionner <- function(chemin_csv = NULL) {
  
  # Étape A : Demander à l'utilisateur d'importer son fichier CSV s'il n'est pas déjà fourni
  if (is.null(chemin_csv)) {
    cat("Veuillez sélectionner le fichier CSV à importer dans la fenêtre qui s'ouvre...\n")
    chemin_csv <- file.choose()
  }
  
  # Vérification de l'extension du fichier importé
  if (!grepl("\\.csv$", chemin_csv, ignore.case = TRUE)) {
    stop("Erreur : Le fichier sélectionné n'est pas un fichier CSV valide.")
  }
  
  # Étape B : Connexion sécurisée à la base MySQL
  con <- dbConnect(
    RMariaDB::MariaDB(),
    dbname   = "projet_r_etudes",
    host     = "127.0.0.1",
    port     = 3306,
    user     = "root",
    password = askForPassword("Entrez votre mot de passe root MySQL :")
  )
  
  # Étape C : Extraction de la table fixe MySQL et fermeture de la connexion
  donnees_mysql <- dbGetQuery(con, "SELECT * FROM etudiants;")
  dbDisconnect(con)
  
  # Étape D : Lecture de la variable CSV importée par l'utilisateur
  donnees_csv <- read.csv(chemin_csv, stringsAsFactors = FALSE)
  
  # Étape E : Contrôles de qualité avant fusion (présence de la clé et absence de doublons)
  if (!"id_etudiant" %in% names(donnees_csv)) {
    stop("Erreur : Le fichier CSV importé doit obligatoirement contenir la colonne 'id_etudiant'.")
  }
  if (sum(duplicated(donnees_mysql$id_etudiant)) > 0 || sum(duplicated(donnees_csv$id_etudiant)) > 0) {
    stop("Erreur : Des doublons ont été détectés sur la clé 'id_etudiant'.")
  }
  
  # Étape F : Fusion relationnelle via inner_join
  donnees_fusionnees <- inner_join(donnees_mysql, donnees_csv, by = "id_etudiant")
  
  cat("Importation et fusion réussies :", nrow(donnees_fusionnees), "lignes et", ncol(donnees_fusionnees), "colonnes.\n")
  
  return(donnees_fusionnees)
}

# 3. Exécution : ouvre la boîte de dialogue pour que l'utilisateur importe le CSV
donnees_fusionnees <- importer_et_fusionner()

# 4. Vérification rapide du résultat fusionné
print(head(donnees_fusionnees, 10))







==================================






# 1. Installation et chargement des packages nécessaires
if (!require("DBI")) install.packages("DBI")
if (!require("RMariaDB")) install.packages("RMariaDB")
if (!require("dplyr")) install.packages("dplyr")
if (!require("rstudioapi")) install.packages("rstudioapi")

library(DBI)
library(RMariaDB)
library(dplyr)
library(rstudioapi)

# 2. Définition de la fonction d'intégration dynamique
# Le fichier CSV n'est plus figé : c'est une variable ('chemin_csv') importée par l'utilisateur
importer_et_fusionner <- function(chemin_csv = NULL) {
  
  # Étape A : Demander à l'utilisateur d'importer son fichier CSV s'il n'est pas déjà fourni
  if (is.null(chemin_csv)) {
    cat("Veuillez sélectionner le fichier CSV à importer dans la fenêtre qui s'ouvre...\n")
    chemin_csv <- file.choose()
  }
  
  # Vérification de l'extension du fichier importé
  if (!grepl("\\.csv$", chemin_csv, ignore.case = TRUE)) {
    stop("Erreur : Le fichier sélectionné n'est pas un fichier CSV valide.")
  }
  
  # Étape B : Connexion sécurisée à la base MySQL
  con <- dbConnect(
    RMariaDB::MariaDB(),
    dbname   = "projet_r_etudes",
    host     = "127.0.0.1",
    port     = 3306,
    user     = "root",
    password = askForPassword("Entrez votre mot de passe root MySQL :")
  )
  
  # Étape C : Extraction de la table fixe MySQL et fermeture de la connexion
  donnees_mysql <- dbGetQuery(con, "SELECT * FROM etudiants;")
  dbDisconnect(con)
  
  # Étape D : Lecture de la variable CSV importée par l'utilisateur
  donnees_csv <- read.csv(chemin_csv, stringsAsFactors = FALSE)
  
  # Étape E : Contrôles de qualité avant fusion (présence de la clé et absence de doublons)
  if (!"id_etudiant" %in% names(donnees_csv)) {
    stop("Erreur : Le fichier CSV importé doit obligatoirement contenir la colonne 'id_etudiant'.")
  }
  if (sum(duplicated(donnees_mysql$id_etudiant)) > 0 || sum(duplicated(donnees_csv$id_etudiant)) > 0) {
    stop("Erreur : Des doublons ont été détectés sur la clé 'id_etudiant'.")
  }
  
  # Étape F : Fusion relationnelle via inner_join
  donnees_fusionnees <- inner_join(donnees_mysql, donnees_csv, by = "id_etudiant")
  
  cat("Importation et fusion réussies :", nrow(donnees_fusionnees), "lignes et", ncol(donnees_fusionnees), "colonnes.\n")
  
  return(donnees_fusionnees)
}

# 3. Exécution : ouvre la boîte de dialogue pour que l'utilisateur importe le CSV
donnees_fusionnees <- importer_et_fusionner()

# 4. Vérification rapide du résultat fusionné
print(head(donnees_fusionnees, 10))