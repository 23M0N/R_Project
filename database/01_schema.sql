-- =============================================================================
-- 01_schema.sql - Structure de la base de données
-- Projet : impact des heures d'étude sur les résultats des étudiants - Groupe 13
-- -----------------------------------------------------------------------------
-- Ce script est exécuté automatiquement par MySQL/MariaDB au premier démarrage
-- du conteneur Docker, lorsque le dossier database/ est monté dans
-- /docker-entrypoint-initdb.d/.
--
-- Il crée la base "projet_r_etude" et la table "etudiants" attendue par
-- l'application Shiny (R/01_collecte_fusion.R).
-- =============================================================================

SET NAMES utf8mb4;

CREATE DATABASE IF NOT EXISTS projet_r_etude
  CHARACTER SET utf8mb4
  COLLATE utf8mb4_unicode_ci;

-- Garantit l'encodage même si la base a déjà été créée en amont par l'image
-- Docker (variable MYSQL_DATABASE) avec une collation différente.
ALTER DATABASE projet_r_etude
  CHARACTER SET utf8mb4
  COLLATE utf8mb4_unicode_ci;

USE projet_r_etude;

CREATE TABLE IF NOT EXISTS etudiants (
  id_etudiant VARCHAR(20) NOT NULL,
  filiere     VARCHAR(60) NOT NULL,
  genre       VARCHAR(20) NOT NULL,
  boursier    VARCHAR(10) NOT NULL,
  PRIMARY KEY (id_etudiant)
) ENGINE = InnoDB
  DEFAULT CHARSET = utf8mb4
  COLLATE = utf8mb4_unicode_ci;
