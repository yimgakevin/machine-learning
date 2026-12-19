# =============================================================================
# tests/testthat/helper-fixtures.R
# Données et helpers partagés entre tous les fichiers de test
# Chargé automatiquement par testthat avant les tests
# =============================================================================

# -----------------------------------------------------------------------------
# Données épidémiologiques de référence (31 jours, 3 districts)
# -----------------------------------------------------------------------------

#' Crée un tibble de cas paludisme pour les tests
#'
#' @param n_days Nombre de jours (défaut 31)
#' @param n_districts Nombre de districts (défaut 3)
#' @param date_max Date de référence pour la période (défaut aujourd'hui)
make_cas_df <- function(n_days = 31, n_districts = 3,
                        date_max = as.Date("2024-01-31")) {

  date_debut <- date_max - n_days + 1
  dates      <- seq(date_debut, date_max, by = "day")
  districts  <- paste0("DIST_", seq_len(n_districts))

  df <- expand.grid(
    date        = dates,
    district_id = districts,
    stringsAsFactors = FALSE
  )

  set.seed(4217)
  n <- nrow(df)
  df$district_nom  <- paste("District", df$district_id)
  df$cas_confirmes <- sample(5:50, n, replace = TRUE)
  df$cas_testes    <- df$cas_confirmes + sample(20:100, n, replace = TRUE)
  df$deces         <- sample(0:3, n, replace = TRUE)
  df$guerisons     <- df$cas_confirmes - df$deces
  df$tpr           <- df$cas_confirmes / df$cas_testes
  df$date          <- as.Date(df$date)

  tibble::as_tibble(df)
}

#' Crée un tibble de cas avec une tendance contrôlée
#'
#' @param variation_pct Variation en % entre période 1 et 2 (ex: +50 = hausse)
make_cas_tendance <- function(variation_pct = 0) {
  date_max <- as.Date("2024-01-31")

  # Période J-14 à J-8 : 10 cas/jour
  periode_prec <- data.frame(
    date         = seq(date_max - 14, date_max - 8, by = "day"),
    district_id  = "DIST_1",
    district_nom = "District 1",
    cas_confirmes = 10,
    cas_testes   = 50,
    deces        = 0,
    guerisons    = 10,
    tpr          = 0.2,
    stringsAsFactors = FALSE
  )

  # Période J-7 à J : 10 * (1 + variation_pct/100) cas/jour
  cas_recents <- round(10 * (1 + variation_pct / 100))
  periode_rec <- data.frame(
    date         = seq(date_max - 7, date_max, by = "day"),
    district_id  = "DIST_1",
    district_nom = "District 1",
    cas_confirmes = cas_recents,
    cas_testes   = 50,
    deces        = 0,
    guerisons    = cas_recents,
    tpr          = cas_recents / 50,
    stringsAsFactors = FALSE
  )

  tibble::as_tibble(rbind(periode_prec, periode_rec))
}

#' Crée une connexion DuckDB en mémoire avec schéma initialisé
make_test_con <- function() {
  con <- open_db(path = ":memory:")
  initialize_schema(con)
  con
}

#' Insère make_cas_df() dans une connexion de test
#' @return Liste (con, df) pour un usage complet
make_test_con_with_data <- function(...) {
  con <- make_test_con()
  df  <- make_cas_df(...)
  inserer_cas(con, df, source = "test_fixture")
  list(con = con, df = df)
}

# -----------------------------------------------------------------------------
# Expectation personnalisée : |objet - attendu| <= tolerance (écart absolu)
# -----------------------------------------------------------------------------

expect_approximately_equal <- function(object, expected, tolerance = 0.01) {
  testthat::expect_true(
    is.numeric(object) && length(object) == 1L &&
      abs(object - expected) <= tolerance,
    label = sprintf("|%s - %s| <= %s", deparse1(substitute(object)),
                    expected, tolerance)
  )
  invisible(object)
}
