# =============================================================================
# dev/profile_app.R
# Benchmarks et profiling reproductibles — Axe 5 Performance
# Malaria AI Decision System
# =============================================================================
# Usage :
#   source("dev/profile_app.R")           # benchmarks standards
#   source("dev/profile_app.R"); run_all_profiles()
# =============================================================================

library(malariaAISystem)
library(dplyr)

# ── 0. Connexion et données de test ───────────────────────────────────────────
con <- open_db()
initialize_schema(con)

# Données synthétiques (N lignes) pour benchmarker indépendamment du vrai DB
.make_bench_df <- function(n = 5000L) {
  set.seed(4721)
  districts <- paste0("D", sprintf("%03d", 1:50))
  tibble::tibble(
    id                  = paste0("CAS_", seq_len(n)),
    date                = sample(seq(Sys.Date() - 365, Sys.Date(), by = "day"), n, TRUE),
    district_id         = sample(districts, n, TRUE),
    district_nom        = district_id,
    region_nom          = paste0("Region_", substr(district_id, 2, 2)),
    latitude            = runif(n,  4.0, 12.0),
    longitude           = runif(n,  9.0, 16.0),
    population_totale   = sample(10000:500000, n, TRUE),
    cas_confirmes       = rpois(n, 45),
    cas_testes          = rpois(n, 120),
    cas_hospitalises    = rpois(n, 5),
    deces               = rpois(n, 1),
    guerisons           = rpois(n, 40),
    tpr                 = runif(n, 0, 0.6),
    incidence_pour_1000 = runif(n, 0, 50),
    sexe                = sample(c("M", "F"), n, TRUE),
    age_groupe          = sample(c("<5", "5-14", "15+"), n, TRUE),
    espece_plasmodium   = sample(c("P.falciparum", "P.vivax"), n, TRUE),
    source              = "bench",
    valide              = TRUE
  )
}

bench_df <- .make_bench_df(5000L)


# ── 1. Benchmark : calculer_kpis (cached vs raw) ──────────────────────────────
message("\n=== 1. KPIs : cached vs inline ===")

kpis_inline <- function(df) {
  df |> dplyr::summarise(
    total_cas  = sum(cas_confirmes, na.rm = TRUE),
    tpr_moyen  = mean(tpr,          na.rm = TRUE),
    n_districts = dplyr::n_distinct(district_id)
  )
}

res_kpis <- bench_compare(
  inline  = kpis_inline(bench_df),
  cached_miss  = { vider_cache(); calculer_kpis(bench_df) },
  cached_hit   = calculer_kpis(bench_df),
  n_rep = 10L
)
print(res_kpis)


# ── 2. Benchmark : agreger_carte (cached vs raw) ──────────────────────────────
message("\n=== 2. Agrégation carte : cached vs raw ===")

agg_raw <- function(df) {
  df |>
    dplyr::group_by(district_id, district_nom, latitude, longitude) |>
    dplyr::summarise(
      tpr = mean(tpr, na.rm = TRUE),
      cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
      deces = sum(deces, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(!is.na(latitude), !is.na(longitude))
}

res_carte <- bench_compare(
  raw          = agg_raw(bench_df),
  cached_miss  = { vider_cache(); agreger_carte(bench_df) },
  cached_hit   = agreger_carte(bench_df),
  n_rep = 10L
)
print(res_carte)


# ── 3. Benchmark : requeter_cas (DuckDB) ──────────────────────────────────────
message("\n=== 3. DuckDB requeter_cas ===")

# Insérer les données de test si table vide
n_existing <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM cas_paludisme")$n
if (n_existing == 0L) {
  inserer_cas(con, bench_df, source = "benchmark")
  message("Données de benchmark insérées : ", nrow(bench_df), " lignes")
}

res_db <- bench_compare(
  requete_1an  = requeter_cas(con, Sys.Date() - 365, Sys.Date()),
  requete_3mois = requeter_cas(con, Sys.Date() - 90,  Sys.Date()),
  n_rep = 5L
)
print(res_db)


# ── 4. Benchmark : calculer_tendance_recente (cached vs raw) ──────────────────
message("\n=== 4. Tendance récente : cached vs raw ===")

res_tend <- bench_compare(
  raw          = calculer_tendance_recente(bench_df),
  cached_miss  = { vider_cache(); calculer_tendance_recente_cached(bench_df) },
  cached_hit   = calculer_tendance_recente_cached(bench_df),
  n_rep = 10L
)
print(res_tend)


# ── 5. Profil profvis : chemin complet requeter_cas → calculer_kpis ───────────
run_all_profiles <- function() {
  message("\n=== 5. Profil profvis — pipeline complet ===")
  profiler(
    {
      for (i in seq_len(20)) {
        d  <- requeter_cas(con, Sys.Date() - 365, Sys.Date())
        k  <- calculer_kpis(d)
        ag <- agreger_carte(d)
        calculer_tendance_recente_cached(d)
      }
    },
    filename = "profile_pipeline_complet.html"
  )
  message("Profil saved : inst/profvis/profile_pipeline_complet.html")
}


# ── 6. Résumé cache ────────────────────────────────────────────────────────────
message("\n=== 6. État du cache ===")
print(info_cache())


# Nettoyage
close_db(con)
message("\nBenchmarks terminés.")
