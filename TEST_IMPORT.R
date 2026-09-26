# =============================================================================
# TEST_IMPORT.R — Script de validation de l'importation
# Malaria AI Decision System
# =============================================================================

cat("── Étape 1 : Initialisation de l'environnement ───────────────────\n")
source("R/app_config.R")
source("R/utils.R")
source("R/db_utils.R")
source("R/data_dictionary.R")

# Chargement packages
pkgs <- c("DBI", "duckdb", "dplyr", "readr", "logger")
lapply(pkgs, library, character.only = TRUE)

cat("── Étape 2 : Connexion DuckDB ─────────────────────────────────────\n")
con <- open_db()
on.exit(close_db(con), add = TRUE)

cat("── Étape 3 : Tentative d'importation du CSV de démonstration ──────\n")
csv_path <- "data/base_paludisme_rang_mondial.csv"

if (!file.exists(csv_path)) {
  stop("ERREUR : Fichier data/base_paludisme_rang_mondial.csv introuvable.")
}

# On utilise la fonction métier du projet
n_avant <- tryCatch(
  DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM cas_individuels")$n,
  error = function(e) 0
)

cat(sprintf("  Lignes existantes dans la base : %d\n", n_avant))

# Simulation d'un import (ou import réel si la base est vide)
# Pour ce test, on va juste lire les 100 premières lignes
df_test <- readr::read_csv(csv_path, n_max = 100, show_col_types = FALSE)

cat(sprintf("  Lecture de %d lignes de test terminée.\n", nrow(df_test)))

# Test de la fonction d'insertion
n_inseres <- inserer_cas(con, df_test, source = "test_verification")

cat(sprintf("  Lignes insérées avec succès : %d\n", n_inseres))

cat("── Étape 4 : Vérification du Dashboard (Filtres) ──────────────────\n")
# Vérification que les dates sont bien interprétées
res <- requeter_cas(con, date_debut = "2019-01-01", date_fin = "2026-12-31")
cat(sprintf("  Requête Dashboard : %d lignes retournées.\n", nrow(res)))

if (nrow(res) > 0) {
  cat("\n✅ TEST RÉUSSI : Le backend et le serveur de données sont opérationnels.\n")
} else {
  cat("\n⚠️ TEST INCOMPLET : Pas de données retournées.\n")
}
