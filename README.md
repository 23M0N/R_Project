# Impact des heures d'étude sur les résultats des étudiants

**Projet R / Shiny — Groupe 13 — CI1**

Application interactive d'analyse de l'impact des heures d'étude et de
l'assiduité sur les résultats académiques des étudiants. Le projet couvre la
collecte MySQL (ou un mock local de 250 étudiants), la fusion avec un fichier
CSV, la préparation et le nettoyage des données, l'exploration descriptive,
l'inférence statistique, puis la restitution via des exports CSV/PNG et un
rapport R Markdown automatisé.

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
│   │   ├── 01_collecte_fusion.R      # Profils MySQL/mock, import CSV, inner_join
│   │   ├── 02_preparation.R          # Nettoyage, règles de qualité, variables dérivées
│   │   ├── 03_descriptif.R           # Indicateurs et graphiques descriptifs
│   │   ├── 04_inference.R            # Tests statistiques et interprétations
│   │   └── 05_export_rapport.R       # Exports CSV/PNG et compilation du rapport
│   ├── report_template/
│   │   └── rapport_automatique.Rmd   # Template du rapport synthétique HTML/PDF
│   └── www/
│       └── style.css                 # Styles de l'application
├── data/
│   ├── etudiants_mysql.csv           # Mock MySQL : 250 profils étudiants
│   ├── generer_donnees_demo.R        # Régénère le mock et le CSV par défaut
│   └── sources.txt                   # Documentation des sources de données
├── database/
│   ├── suivi_scolarite.csv           # CSV de suivi par défaut (250 étudiants)
│   ├── enquete_sommeil.csv           # Fichier de données présent dans le dépôt
│   └── init_db.sql                   # Script d'initialisation MySQL
├── docs/
│   ├── fiche_cadrage.md              # Fiche de cadrage du projet
│   └── rapport_projet_groupe13.Rmd   # Rapport de projet
└── rapport_et_presentation/          # Livrables de présentation
```

> Le module de collecte attend le fichier CSV de suivi académique à l'emplacement
> `database/suivi_scolarite.csv`, référencé depuis `code_source/server.R`.

---

## 2. Prérequis

### R et outils

- **R >= 4.1** (le code utilise la syntaxe R moderne).
- **RStudio** recommandé, mais l'application fonctionne aussi en ligne de commande.
- **MySQL ou MariaDB** : *optionnel*. Sans MySQL, l'application utilise un mock
  local de 250 étudiants (voir section 3.2).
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

## 3. Données : mock MySQL ou vraie base

### 3.1 Avec un serveur MySQL (optionnel)

La configuration est lue depuis le fichier `.Renviron` à la racine du projet.
Ce fichier n'est pas versionné. Créez-le ou complétez-le avec :

```ini
DB_HOST=127.0.0.1
DB_PORT=3306
DB_NAME=projet_r_etude
DB_USER=root
DB_PASSWORD=votre_mot_de_passe
```

Redémarrez ensuite la session R/RStudio pour que les variables soient prises en
compte. Le fichier `database/init_db.sql` permet d'initialiser la base.

### 3.2 Sans MySQL : le mock local (250 étudiants)

Aucune installation de MySQL n'est nécessaire. Le module
`R/01_collecte_fusion.R` tente d'abord de se connecter à MySQL ; en cas
d'échec, il bascule automatiquement sur le mock local
`data/etudiants_mysql.csv`. Ce mock contient **250 profils étudiants fixés**
(`id_etudiant`, `filiere`, `genre`, `boursier`) et le badge de l'application
indique « Mock MySQL (250 étudiants) ».

Pour régénérer le mock et le CSV par défaut (données reproductibles) :

```r
Rscript data/generer_donnees_demo.R        # 250 étudiants
Rscript data/generer_donnees_demo.R 300    # taille personnalisée
```

### 3.3 Importer son propre CSV

Le panneau latéral de l'onglet 1 permet d'importer un fichier `.csv`. Deux
formats sont acceptés (séparateur `,`, `;` ou tabulation, UTF-8 ou Latin-1) :

- **CSV de suivi** : `id_etudiant`, `heures_etude`, `taux_presence`,
  `note_moyenne`, `resultat`. Il est fusionné par `inner_join` avec les profils
  MySQL/mock. Les identifiants absents du mock reçoivent automatiquement un
  profil généré (déterministe), afin que l'import fonctionne avec vos propres
  identifiants.
- **CSV complet** : les colonnes de suivi **et** `filiere`, `genre`, `boursier`.
  Il est alors utilisé tel quel, sans jointure.

Le fichier par défaut `database/suivi_scolarite.csv` contient les 250 étudiants
du mock avec quelques anomalies volontaires pour alimenter le journal de
nettoyage.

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

> L'application démarre directement en mode mock (250 étudiants) si aucun
> serveur MySQL n'est joignable. Aucune action supplémentaire n'est requise.

---

## 5. Fonctionnalités

1. **Sources & Fusion** : chargement MySQL ou mock local (250 étudiants),
   import d'un CSV personnel (suivi ou jeu complet), inner_join sur
   `id_etudiant`, diagnostic des pertes de correspondance et aperçu des tables.
2. **Préparation & Qualité** : indicateurs du pipeline, dictionnaire des règles,
   journal des exclusions et aperçu du jeu nettoyé.
3. **Exploration Descriptive** : filtres par filière, genre, statut boursier et
   plage d'heures d'étude ; KPI, tableau d'indicateurs, histogramme, boxplot et
   nuage de points avec tendance.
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
