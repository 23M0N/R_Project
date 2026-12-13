# Impact des heures d'étude sur les résultats des étudiants

**Projet R / Shiny — Groupe 13 — CI1**

Application interactive d'analyse de l'impact des heures d'étude et de
l'assiduité sur les résultats académiques des étudiants. Le projet couvre la
collecte MySQL stricte (sans jeu de démonstration), la fusion avec un fichier
CSV de mesures importé par l'utilisateur, la préparation et le nettoyage des
données, l'exploration descriptive, l'inférence statistique, puis la restitution
via des exports CSV/PNG et un rapport R Markdown automatisé.

---

## 1. Arborescence du projet

```text
ci1_info_groupe13_2027_2026/
├── .Renviron                         # Configuration MySQL locale (non versionnée)
├── .gitignore
├── README.md
├── code_source/
│   ├── global.R                      # Packages, configuration MySQL, source() des modules
│   ├── ui.R                          # Interface Shiny à 5 onglets
│   ├── server.R                      # Orchestrateur réactif Shiny
│   ├── R/
│   │   ├── 01_collecte_fusion.R      # Connexion MySQL stricte, import CSV, inner_join
│   │   ├── 02_preparation.R          # Nettoyage, règles de qualité, variables dérivées
│   │   ├── 03_descriptif.R           # Indicateurs et graphiques descriptifs
│   │   ├── 04_inference.R            # Tests statistiques et interprétations
│   │   └── 05_export_rapport.R       # Exports CSV/PNG et compilation du rapport
│   ├── report_template/
│   │   └── rapport_automatique.Rmd   # Template du rapport synthétique HTML/PDF
│   └── www/
│       └── style.css                 # Styles de l'application
├── data/
│   └── sources.txt                   # Documentation des sources de données
├── database/
│   ├── 01_schema.sql                 # Schéma MySQL (base + table etudiants)
│   ├── 02_seed.sql                   # Données de test initiales
│   └── enquete_sommeil.csv           # Fichier de données présent dans le dépôt
├── docs/
│   ├── fiche_cadrage.md              # Fiche de cadrage du projet
│   └── rapport_projet_groupe13.Rmd   # Rapport de projet
└── rapport_et_presentation/          # Livrables de présentation
```

> Aucun CSV de mesures n'est fourni par défaut : l'utilisateur importe son
> fichier depuis l'onglet « Sources & Intégration ». L'application démarre
> malgré tout et affiche un état d'attente tant que le CSV n'est pas fourni.

---

## 2. Prérequis

### R et outils

- **R >= 4.1** (le code utilise la syntaxe R moderne).
- **RStudio** recommandé, mais l'application fonctionne aussi en ligne de commande.
- **MySQL ou MariaDB** : requis. La connexion est stricte : sans base
  accessible, l'application affiche une erreur explicite (voir section 3).
- **Pandoc** pour la génération des rapports R Markdown (fourni avec RStudio).
- **LaTeX** (par exemple TinyTeX) pour l'export du rapport au format PDF :
  ```r
  install.packages("tinytex")
  tinytex::install_tinytex()
  ```

### Packages R

```r
install.packages(c(
  "shiny", "bslib", "DBI", "RMariaDB", "dplyr", "tidyr", "ggplot2",
  "plotly", "DT", "rstatix", "broom", "rmarkdown"
))
```

---

## 3. Données : connexion MySQL stricte

### 3.1 Configuration MySQL (obligatoire)

La configuration est lue exclusivement depuis le fichier `.Renviron` à la racine
du projet (non versionné) ou depuis l'environnement d'exécution. Créez-le ou
complétez-le avec :

```ini
DB_HOST=adresse_du_serveur_mysql
DB_PORT=3306
DB_NAME=projet_r_etude
DB_USER=votre_utilisateur
DB_PASSWORD=votre_mot_de_passe
```

Aucune valeur de repli n'est codée en dur dans les scripts R : les cinq
variables sont lues via `Sys.getenv()`. Une variable manquante ou une connexion
impossible provoque un arrêt explicite avec un message clair, sans bascule vers
un jeu de démonstration. Redémarrez la session R/RStudio après toute
modification du fichier.

Les scripts `database/01_schema.sql` (structure) et `database/02_seed.sql`
(données de test) initialisent automatiquement la base au premier démarrage
d'un conteneur Docker lorsque le dossier `database/` est monté dans
`/docker-entrypoint-initdb.d/`. Le détail des données de test et la procédure
d'import d'un CSV sont documentés en tête de `02_seed.sql`.

### 3.2 Importer le CSV de mesures

Le panneau latéral de l'onglet 1 permet d'importer un fichier `.csv`. Deux
formats sont acceptés (séparateur `,`, `;` ou tabulation, UTF-8 ou Latin-1) :

- **CSV de mesures** : `id_etudiant`, `heures_etude`, `taux_presence`,
  `note_moyenne`, `resultat`. Il est fusionné par `inner_join` avec les profils
  lus dans MySQL. Les identifiants absents de la base ne reçoivent aucun profil
  inventé : ils sont écartés par la jointure.
- **CSV complet** : les colonnes de mesures **et** `filiere`, `genre`,
  `boursier`. Il est alors utilisé tel quel, après validation de la connexion
  MySQL.

Aucun fichier CSV n'est utilisé par défaut. Sans import, l'application affiche
le statut « MySQL connecté » et un état d'attente dans l'onglet
« Sources & Intégration » : elle ne plante pas.

---

## 4. Lancement de l'application

Depuis la racine du projet :

```r
shiny::runApp("code_source")
```

Ou, depuis le dossier `code_source/` :

```r
setwd("code_source")
shiny::runApp()
```

> L'application se connecte à MySQL au démarrage. Si aucun CSV de mesures n'est
> importé, elle reste ouverte et affiche un état d'attente. Si MySQL est
> injoignable, une erreur explicite est affichée dans l'interface.

---

## 5. Fonctionnalités

1. **Sources & Fusion** : connexion MySQL stricte, import d'un CSV personnel
   (mesures ou jeu complet), inner_join sur `id_etudiant`, diagnostic des pertes
   de correspondance et aperçu des tables. Sans CSV, un état d'attente est
   affiché sans interrompre l'application.
2. **Préparation & Qualité** : indicateurs du pipeline, dictionnaire des règles,
   journal des exclusions et aperçu du jeu nettoyé.
3. **Exploration Descriptive** : filtres dynamiques (filière, genre, statut
   boursier) alimentés par les valeurs distinctes de MySQL, plage d'heures
   d'étude adaptée aux données ; KPI, tableau d'indicateurs, histogramme,
   boxplot et nuage de points avec tendance.
4. **Inférence Statistique** : comparaison de moyennes, ANOVA, test du Khi-2,
   régression linéaire, vérification des conditions et interprétation.
5. **Restitution & Exports** : téléchargement du jeu nettoyé en CSV, export d'un
   graphique en PNG haute résolution et génération d'un rapport HTML ou PDF.

---

## 6. Répartition des rôles

| Membre | Rôle principal | Fichiers / livrables | Contribution détaillée |
|---|---|---|---|
| **Membre 1 — Nom à compléter** | Collecte et fusion des données | `R/01_collecte_fusion.R`, `database/` | Connexion MySQL, import du CSV, contrôle de la clé `id_etudiant`, inner_join et documentation des pertes. |
| **Membre 2 — Nom à compléter** | Préparation et qualité | `R/02_preparation.R` | Typage, doublons, valeurs manquantes et aberrantes, règles de nettoyage, variables dérivées, audit et exclusions. |
| **Membre 3 — Nom à compléter** | Exploration descriptive | `R/03_descriptif.R`, Onglet 3 de `ui.R` | Indicateurs descriptifs, filtres, histogramme, boxplot et nuage de points avec régression. |
| **Membre 4 — Nom à compléter** | Inférence statistique | `R/04_inference.R` | Choix et exécution des tests, conditions d'application, p-values, intervalles de confiance et décisions. |
| **Membre 5 — Nom à compléter** | Restitution et exports | `R/05_export_rapport.R`, `server.R`, `README.md`, `report_template/` | Orchestration Shiny, exports CSV/PNG, template R Markdown, rapport HTML/PDF et documentation. |

Les noms des membres sont à compléter dans ce tableau ainsi que dans la section
« Contributions individuelles » du template
`code_source/report_template/rapport_automatique.Rmd`.
