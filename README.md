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
├── .env                              # Secrets Docker locaux (non versionné)
├── .env.example                      # Modèle de configuration Docker
├── .Renviron                         # Configuration MySQL locale (non versionnée)
├── .dockerignore                     # Fichiers exclus du build Docker
├── .gitattributes                    # Fins de ligne LF pour Docker/Linux
├── .gitignore
├── Dockerfile                        # Image de l'application R Shiny
├── docker-compose.yml                # Stack MySQL 8.0 + Shiny
├── entrypoint.sh                     # Injection des DB_* dans /home/shiny/.Renviron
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
│   ├── 02_seed.sql                   # 300 profils de test initiaux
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

### Avec Docker (recommandé)

- **Docker Desktop** avec Docker Compose v2 :
  ```bash
  docker compose version
  ```
- Aucun R, MySQL, Pandoc ou LaTeX n'est à installer sur la machine : l'image
  `rocker/shiny:4.4.1` et le `Dockerfile` installent R, Shiny Server, Pandoc,
  LaTeX et les packages R nécessaires.
- Une connexion Internet est nécessaire au premier build (téléchargement de
  l'image de base, des paquets système et des packages R).

### Sans Docker (développement local)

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
- Packages R :
  ```r
  install.packages(c(
    "shiny", "bslib", "DBI", "RMariaDB", "dplyr", "tidyr", "ggplot2",
    "plotly", "DT", "rstatix", "broom", "rmarkdown", "knitr", "base64enc"
  ))
  ```

---

## 3. Données : connexion MySQL stricte

### 3.1 Configuration MySQL (obligatoire)

Aucune valeur de repli n'est codée en dur dans les scripts R : les cinq
variables sont lues via `Sys.getenv()`. Une variable manquante ou une connexion
impossible provoque un arrêt explicite avec un message clair, sans bascule vers
un jeu de démonstration.

#### Avec Docker

La configuration est centralisée dans le fichier `.env` à la racine du projet
(non versionné). Copiez le modèle puis adaptez les mots de passe :

```bash
cp .env.example .env
# PowerShell : Copy-Item .env.example .env
```

```ini
DB_HOST=db
DB_PORT=3306
DB_NAME=projet_r_etude
DB_USER=groupe13
DB_PASSWORD=votre_mot_de_passe
MYSQL_ROOT_PASSWORD=votre_mot_de_passe_root
```

Le service `db` utilise `DB_NAME`, `DB_USER` et `DB_PASSWORD` pour créer
automatiquement la base et le compte applicatif au premier démarrage.
`MYSQL_ROOT_PASSWORD` ne sert qu'à l'administration du serveur MySQL.

> Ne versionnez jamais `.env` : il est ignoré par Git et par le contexte de
> build Docker. Le fichier `.env.example` ne contient que des placeholders.

`DB_HOST=db` correspond au nom du service MySQL défini dans
`docker-compose.yml`. À chaque démarrage, `entrypoint.sh` recopie ces variables
dans `/home/shiny/.Renviron` : l'utilisateur `shiny` et le processus R les
retrouvent donc avec `Sys.getenv()`, exactement comme en local.

Le service MySQL monte `./database` dans `/docker-entrypoint-initdb.d/` :
`01_schema.sql` crée la base et la table `etudiants`, puis `02_seed.sql`
insère les 300 profils de test. Ces scripts ne s'exécutent qu'au premier
démarrage, lorsque le volume `mysql_data` est vide.

#### Sans Docker

La configuration est lue depuis `.Renviron` à la racine du projet (non
versionné) ou depuis l'environnement d'exécution. Créez-le ou complétez-le avec :

```ini
DB_HOST=adresse_du_serveur_mysql
DB_PORT=3306
DB_NAME=projet_r_etude
DB_USER=votre_utilisateur
DB_PASSWORD=votre_mot_de_passe
```

Redémarrez la session R/RStudio après toute modification du fichier.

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

Le CSV peut être importé **brut** : les doublons, espaces, différences de
casse, valeurs manquantes ou hors bornes sont acceptés. La clé `id_etudiant`
est normalisée, la fusion est effectuée, puis l'onglet
**« Préparation & Qualité »** supprime et journalise les anomalies. Pour un
identifiant présent plusieurs fois, la **première ligne valide** est conservée.

Aucun fichier CSV n'est utilisé par défaut. Sans import, l'application affiche
le statut « MySQL connecté » et un état d'attente dans l'onglet
« Sources & Intégration » : elle ne plante pas.

---

## 4. Lancement de l'application

### 4.1 Avec Docker (recommandé)

1. Créer le fichier `.env` à partir du modèle et adapter les mots de passe :
   ```bash
   cp .env.example .env
   # PowerShell : Copy-Item .env.example .env
   ```
2. Construire et démarrer la stack :
   ```bash
   docker compose up -d --build
   ```
3. Suivre l'initialisation :
   ```bash
   docker compose logs -f db app
   ```
   Le service `app` ne démarre qu'après le healthcheck de `db`. Ce healthcheck
   vérifie que MySQL répond **et** que la table `etudiants` contient des lignes.
   Au premier démarrage, MySQL exécute `01_schema.sql` puis `02_seed.sql`
   (300 profils de test).
4. Ouvrir l'application : <http://localhost:3838>.
5. Vérifier le nombre de profils dans la base (facultatif) :
   ```bash
   docker compose exec db sh -c 'mysql -u "$MYSQL_USER" -p"$MYSQL_PASSWORD" -D "$MYSQL_DATABASE" -e "SELECT COUNT(*) AS nb_etudiants FROM etudiants;"'
   ```
6. Arrêter la stack :
   ```bash
   docker compose down
   ```

> Si le port `3838` est déjà utilisé sur la machine, modifiez la ligne
> `ports: - "3838:3838"` dans `docker-compose.yml` (par exemple `"3839:3838"`).

#### Importer le fichier CSV de mesures depuis l'interface web

1. Ouvrir <http://localhost:3838>.
2. Aller dans l'onglet **« Sources & Intégration »**.
3. Cliquer sur **« Parcourir... »** à côté de
   **« Importer un fichier de mesures (.csv) »**, puis sélectionner le fichier.
4. Cliquer sur **« Charger / fusionner »**. La sélection du fichier déclenche
   également le chargement automatique.
5. Vérifier que le badge affiche **« MySQL connecté »** et que les KPI de
   fusion apparaissent.

Le fichier doit contenir `id_etudiant` et les mesures `heures_etude`,
`taux_presence`, `note_moyenne`, `resultat`. Un CSV complet contenant aussi
`filiere`, `genre` et `boursier` est également accepté. Les identifiants sont
normalisés en majuscules et doivent correspondre à ceux de la table MySQL
(`ETU001` à `ETU300` pour le jeu de test).

Un fichier non nettoyé est accepté : les doublons et les valeurs invalides ne
bloquent plus la collecte. Ils sont visibles dans l'onglet
**« Préparation & Qualité »**, qui conserve la première ligne valide de chaque
identifiant et documente les lignes rejetées.

> Le seed ne contient que les **profils** des étudiants. Aucun CSV de mesures
> n'est fourni par défaut : c'est l'import depuis l'interface qui fournit les
> heures d'étude, la présence, les notes et le résultat.

#### Réinitialiser la base après modification de `02_seed.sql`

Les scripts d'initialisation ne s'exécutent que sur un volume MySQL vide. Après
avoir modifié `database/02_seed.sql` (ou `01_schema.sql`), il faut supprimer le
volume puis relancer :

```bash
docker compose down -v
docker compose up -d --build
```

> Attention : `docker compose down -v` supprime définitivement le volume
> `mysql_data` et toutes les données MySQL. Les scripts SQL sont ensuite rejoués
> au démarrage.

#### Vérifier la configuration Docker Compose

```bash
docker compose config
```

Cette commande valide et affiche la configuration interpolée (services,
variables d'environnement, volumes, healthcheck et dépendances) sans démarrer
les conteneurs.

### 4.2 Sans Docker (développement local)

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
4. **Inférence Statistique** : corrélation de Spearman (heures d'étude × note),
   ANOVA à un facteur (note selon l'assiduité) avec contrôle des conditions, et
   régression linéaire multiple (note ~ heures d'étude + taux de présence).
5. **Restitution & Exports** : téléchargement du jeu nettoyé en CSV, export d'un
   graphique en PNG haute résolution et génération d'un rapport HTML ou PDF
   (Pandoc et LaTeX sont inclus dans l'image Docker).

---

## 6. Répartition des rôles

| Membre | Rôle principal | Fichiers / livrables | Contribution détaillée |
|---|---|---|---|
| **Membre 1 — Nom à compléter** | Collecte et fusion des données | `R/01_collecte_fusion.R`, `database/` | Connexion MySQL, import du CSV, contrôle de la clé `id_etudiant`, inner_join et documentation des pertes. |
| **Membre 2 — Nom à compléter** | Préparation et qualité | `R/02_preparation.R` | Typage, doublons, valeurs manquantes et aberrantes, règles de nettoyage, variables dérivées, audit et exclusions. |
| **Membre 3 — Nom à compléter** | Exploration descriptive | `R/03_descriptif.R`, Onglet 3 de `ui.R` | Indicateurs descriptifs, filtres, histogramme, boxplot et nuage de points avec régression. |
| **Membre 4 — Nom à compléter** | Inférence statistique | `R/04_inference.R` | Corrélation de Spearman, ANOVA à un facteur (Shapiro-Wilk, Fligner-Killeen), régression linéaire multiple, p-values et décisions au seuil de 5 %. |
| **Membre 5 — Nom à compléter** | Restitution et exports | `R/05_export_rapport.R`, `server.R`, `README.md`, `report_template/` | Orchestration Shiny, exports CSV/PNG, template R Markdown, rapport HTML/PDF et documentation. |

Les noms des membres sont à compléter dans ce tableau ainsi que dans la section
« Contributions individuelles » du template
`code_source/report_template/rapport_automatique.Rmd`.
