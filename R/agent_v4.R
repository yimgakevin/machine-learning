# =============================================================================
# R/agent_v4.R
# SuperAgentV4 — Agent IA Gemini pour analyse épidémiologique
# Malaria AI Decision System
# =============================================================================
# Dépendances : R6, httr2, jsonlite, digest, DBI, RSQLite
# =============================================================================

# -----------------------------------------------------------------------------
# Client Gemini avec rate-limiting et cache en mémoire
# -----------------------------------------------------------------------------

#' @keywords internal
GeminiClientV4 <- R6::R6Class("GeminiClientV4",
  public = list(
    api_key       = NULL,
    model         = "gemini-2.5-flash",
    cache         = list(),
    request_count = 0,
    last_reset    = NULL,

    initialize = function(api_key,
                          model = "gemini-2.5-flash") {
      self$api_key    <- api_key
      self$model      <- model
      self$last_reset <- Sys.time()
    },

    # Respect de la limite 60 req/min de l'API Gemini
    check_rate_limit = function() {
      elapsed <- as.numeric(difftime(Sys.time(), self$last_reset,
                                     units = "mins"))
      if (elapsed >= 1) {
        self$request_count <- 0
        self$last_reset    <- Sys.time()
      }
      if (self$request_count >= 55) {
        wait_time <- 60 - as.numeric(difftime(Sys.time(), self$last_reset,
                                              units = "secs"))
        if (wait_time > 0) Sys.sleep(wait_time + 1)
        self$request_count <- 0
        self$last_reset    <- Sys.time()
      }
    },

    generate = function(prompt,
                        temperature   = 0.7,
                        max_tokens    = 8192,
                        enable_search = FALSE,
                        json_mode     = FALSE,
                        cache_key     = NULL) {

      # Retour cache si disponible
      if (!is.null(cache_key) && !is.null(self$cache[[cache_key]])) {
        return(self$cache[[cache_key]])
      }

      self$check_rate_limit()

      url <- sprintf(
        paste0(
          "https://generativelanguage.googleapis.com/v1beta/models/%s:",
          "generateContent"
        ),
        self$model
      )

      body <- list(
        contents = list(
          list(role = "user", parts = list(list(text = prompt)))
        ),
        generationConfig = list(
          temperature       = temperature,
          topP              = 0.95,
          topK              = 64,
          maxOutputTokens   = max_tokens,
          responseMimeType  = if (json_mode) {
                               "application/json"
                              } else {
                                "text/plain"
                              }
        )
      )

      # Ajout Google Search si demandé (requiert tier payant)
      if (enable_search) {
        body$tools <- list(
          list(googleSearchRetrieval = list(
            dynamicRetrievalConfig = list(dynamicThreshold = 0.6)
          ))
        )
      }

      # 3 tentatives avec backoff exponentiel
      last_error <- NULL
      for (i in seq_len(3)) {
        result <- tryCatch({
          resp <- httr2::request(url) |>
            httr2::req_method("POST") |>
            httr2::req_headers("Content-Type" = "application/json",
                               "x-goog-api-key" = self$api_key) |>
            httr2::req_body_json(body) |>
            httr2::req_timeout(seconds = 120) |>
            httr2::req_perform()

          self$request_count <- self$request_count + 1
          raw <- httr2::resp_body_json(resp)

          list(
            text        = raw$candidates[[1]]$content$parts[[1]]$text,
            grounding   = raw$candidates[[1]]$groundingMetadata,
            tokens      = raw$usageMetadata$totalTokenCount %||% 0L,
            json_parsed = if (json_mode) {
               tryCatch(
                 jsonlite::fromJSON(
                   raw$candidates[[1]]$content$parts[[1]]$text,
                   simplifyVector = FALSE
                 ),
                 error = function(e) NULL
               )
            } else {
               NULL
            }
          )
        }, error = function(e) {
          last_error <<- e
          NULL
        })

        if (!is.null(result)) {
          if (!is.null(cache_key)) self$cache[[cache_key]] <- result
          return(result)
        }
        Sys.sleep(2^i)
      }

      stop("Gemini API inaccessible après 3 tentatives : ",
           conditionMessage(last_error))
    }
  )
)


# -----------------------------------------------------------------------------
# Mémoire persistante SQLite
# -----------------------------------------------------------------------------

#' @keywords internal
PersistentMemoryV4 <- R6::R6Class("PersistentMemoryV4",
  public = list(
    conn = NULL,

    initialize = function(db_path = "data/agent_v4_memory.sqlite") {
      dir.create(dirname(db_path), showWarnings = FALSE, recursive = TRUE)
      self$conn <- DBI::dbConnect(RSQLite::SQLite(), db_path)
      self$init_schema()
    },

    init_schema = function() {
      tryCatch({
        DBI::dbExecute(self$conn, "
          CREATE TABLE IF NOT EXISTS analyses (
            id                INTEGER PRIMARY KEY AUTOINCREMENT,
            timestamp         DATETIME DEFAULT CURRENT_TIMESTAMP,
            query             TEXT,
            task_type         TEXT,
            depth             TEXT,
            synthesis         TEXT,
            validation_score  REAL,
            tokens_used       INTEGER,
            duration_minutes  REAL,
            cache_key         TEXT UNIQUE
          )
        ")
        DBI::dbExecute(self$conn, "
          CREATE TABLE IF NOT EXISTS reasoning_chains (
            id          INTEGER PRIMARY KEY AUTOINCREMENT,
            analysis_id INTEGER,
            step_name   TEXT,
            step_output TEXT,
            FOREIGN KEY (analysis_id) REFERENCES analyses(id)
          )
        ")
      }, error = function(e) {
        logger::log_warn("PersistentMemoryV4 init_schema: {e$message}")
      })
      invisible(self)
    },

    save = function(query, task_type, depth, final_text,
                    validation_score, tokens, duration) {
      tryCatch({
        cache_key <- digest::digest(query)
        existing <- DBI::dbGetQuery(
          self$conn,
          "SELECT id FROM analyses WHERE cache_key = ?",
          params = list(cache_key)
        )
        if (nrow(existing) > 0) return(invisible(existing$id[1]))
        DBI::dbExecute(self$conn, "
          INSERT INTO analyses
            (query, task_type, depth, synthesis, validation_score, 
             tokens_used, duration_minutes, cache_key)
          VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
          params = list(query, task_type, depth, final_text,
                        validation_score, tokens, duration, cache_key)
        )
        res <- DBI::dbGetQuery(
          self$conn, "SELECT last_insert_rowid() AS id"
        )
        invisible(res$id)
      }, error = function(e) {
        logger::log_warn("PersistentMemoryV4 save: {e$message}")
        invisible(NULL)
      })
    },

    get_history = function(limit = 20) {
      limit <- suppressWarnings(as.integer(limit)[1])
      if (is.na(limit) || limit < 1L) limit <- 20L
      limit <- min(limit, 500L)
      DBI::dbGetQuery(self$conn, sprintf("
        SELECT id, timestamp, query, task_type, depth,
               validation_score, tokens_used, duration_minutes
        FROM analyses
        ORDER BY timestamp DESC
        LIMIT %d", limit))
    },

    get_by_id = function(id) {
      DBI::dbGetQuery(
        self$conn,
        "SELECT * FROM analyses WHERE id = ?",
        params = list(id)
      )
    }
  ),

  private = list(
    finalize = function() {
      if (!is.null(self$conn) && DBI::dbIsValid(self$conn)) {
        DBI::dbDisconnect(self$conn)
      }
    }
  )
)


# -----------------------------------------------------------------------------
# Moteur statistique léger
# -----------------------------------------------------------------------------

#' @keywords internal
StatisticsEngineV4 <- R6::R6Class("StatisticsEngineV4",
  public = list(

    # Résumé complet d'un vecteur ou data.frame
    full_describe = function(data) {
      if (is.data.frame(data)) {
        lapply(data, private$describe_vector)
      } else {
        private$describe_vector(data)
      }
    },

    # Contexte épidémiologique formaté pour le LLM
    epidemio_context = function(df) {
      if (is.null(df) || nrow(df) == 0) return("Aucune donnée disponible.")

      parties <- character(0)
      parties <- c(parties, sprintf(
        "Dataset: %d observations, %d variables.",
        nrow(df), ncol(df)))

      # Plage temporelle
      if ("date" %in% names(df)) {
        dt <- suppressWarnings(as.Date(df$date))
        dt <- dt[!is.na(dt)]
        if (length(dt)) parties <- c(parties, sprintf(
          "Période couverte: %s → %s", min(dt), max(dt)))
      }

      # Numériques
      num_cols <- names(df)[sapply(df, is.numeric)]
      for (col in head(num_cols, 20)) {
        vals <- df[[col]][!is.na(df[[col]])]
        if (!length(vals)) next
        parties <- c(parties, sprintf(
          "%s (numérique): moy=%.2f, méd=%.2f, min=%.2f, max=%.2f, manquants=%.0f",
          col, mean(vals), stats::median(vals),
          min(vals), max(vals), sum(is.na(df[[col]]))))
      }

      # Catégorielles : modalités + effectifs
      cat_cols <- setdiff(names(df)[sapply(df, function(x)
        is.character(x) || is.factor(x))], c("id", "subject_id"))
      for (col in head(cat_cols, 10)) {
        t <- sort(table(df[[col]]), decreasing = TRUE)
        top <- paste(sprintf("%s (%d)", names(t), t), collapse = ", ")
        parties <- c(parties, sprintf("%s (catégorielle): %s",
                                      col, substr(top, 1, 200)))
      }

      paste(parties, collapse = "\n")
    }
  ),

  private = list(
    describe_vector = function(x) {
      if (is.numeric(x)) {
        list(
          type       = "numeric",
          n          = length(x),
          n_missing  = sum(is.na(x)),
          mean       = mean(x, na.rm = TRUE),
          median     = median(x, na.rm = TRUE),
          sd         = sd(x, na.rm = TRUE),
          min        = min(x, na.rm = TRUE),
          max        = max(x, na.rm = TRUE),
          q25        = quantile(x, 0.25, na.rm = TRUE),
          q75        = quantile(x, 0.75, na.rm = TRUE)
        )
      } else {
        tbl <- sort(table(x), decreasing = TRUE)
        list(
          type       = "categorical",
          n          = length(x),
          n_missing  = sum(is.na(x)),
          n_unique   = length(tbl),
          top5       = head(tbl, 5)
        )
      }
    }
  )
)


# -----------------------------------------------------------------------------
# Agent principal
# -----------------------------------------------------------------------------

#' Agent IA V4 pour analyses épidémiologiques
#'
#' Orchestre plusieurs appels LLM (Gemini) pour produire une analyse
#' structurée, validée et auto-raffinée à partir d'une requête en langage
#' naturel, avec contexte de données épidémiologiques optionnel.
#'
#' @export
SuperAgentV4 <- R6::R6Class("SuperAgentV4",

  public = list(
    llm    = NULL,
    memory = NULL,
    stats  = NULL,

    #' @param api_key Clé API Google Gemini
    #' @param db_path Chemin vers la base SQLite de mémoire
    initialize = function(api_key,
                          db_path = "data/agent_v4_memory.sqlite") {
      self$llm    <- GeminiClientV4$new(api_key)
      self$memory <- PersistentMemoryV4$new(db_path)
      self$stats  <- StatisticsEngineV4$new()
    },

    # ------------------------------------------------------------------
    # Point d'entrée principal
    # ------------------------------------------------------------------

    #' Analyser une requête
    #'
    #' @param query Question ou tâche en langage naturel
    #' @param data  data.frame de données épidémiologiques (optionnel)
    #' @param depth Profondeur : "rapide" | "standard" | "profonde" |
    #'   "recherche" (ignoré en Code Assistant)
    #' @return Liste structurée avec champs
    analyze = function(query, data = NULL, depth = "standard") {
      start_time <- Sys.time()

      # Contexte données
      data_ctx <- if (!is.null(data) && nrow(data) > 0) {
        self$stats$epidemio_context(data)
      } else {
        "Aucune donnée fournie."
      }

      # Mémoire conversationnelle : derniers échanges (contexte continu)
      historique <- tryCatch({
        h <- self$memory$get_history(limit = 4)
        if (is.null(h) || nrow(h) == 0) return("")
        vapply(seq_len(nrow(h)), function(i) {
          detail <- ""
          if (i <= 2) {
            byid <- tryCatch(self$memory$get_by_id(h$id[i]),
                             error = function(e) NULL)
            if (!is.null(byid) && nrow(byid) == 1 &&
                "final_text" %in% names(byid)) {
              detail <- paste0("
  Assistant (extrait): ",
                               substr(byid$final_text[1], 1, 220))
            }
          }
          sprintf("Utilisateur: %s%s",
                  substr(h$query[i], 1, 150), detail)
        }, character(1)) |>
          paste(collapse = "
---
")
      }, error = function(e) "")

      prompt <- sprintf(
"Tu es un EXPERT DE RANG MONDIAL en épidémiologie du paludisme et Data Scientist R,
membre de l'équipe DSAMID (Malaria AI Decision System).

## TES CONNAISSANCES DU DOMAINE
- Indicateurs OMS/GTS : incidence pour 1 000 hab., TPR (taux de positivité des tests,
  seuils OMS : < 5%% faible, 5-20%% modéré, > 35%% épidémique), létalité (CFR : < 1%% acceptable,
  > 5%% critique), couvertures MII/IRS/TPI (cible GTS : > 80 %%), Rt (épidémie si > 1).
- Interventions : MII/moustiquaires, IRS (pulvérisation intradomiciliaire), TPI (traitement
  préventif intermittent), ACT (artéméthine-luméfantrine), chimioprévention saisonnière (CPS).
- Espèces Plasmodium : falciparum (90+ %% en Afrique, forme grave), vivax, ovale, malariae, knowlesi.
- Bulletins : la surveillance s'appuie sur CUSUM, Farrington, Rt de Cori, cartographie BYM/SPDE.

## L'APPLICATION (Malaria AI Decision System)
Modules disponibles : Import (CSV/Excel/KoBo/ODK/DHIS2/REDCap), Dashboard (KPIs),
Console R, Tendances, Statistiques, Régression, Tests statistiques, Cartes interactive/statique,
Hotspots (DBSCAN/K-means/LISA), Modélisation INLA (SIR/BYM/CAR/SPDE), Assistant IA (toi),
Prédictions (ARIMA/ETS/XGBoost), ML Dynamique, Risque, Anomalies, Survie (KM/Cox), Climat,
Simulation, Épidémiologie (Rt/CUSUM/Farrington), TES (essais thérapeutiques), Cas-Témoins,
Longitudinales, Transversales, Alertes, Notifications, Qualité, Audit, DHIS2, Rapports.

## RÈGLES DE CODE R
- Le dataset est DÉJÀ chargé sous la variable `d_app` — ne charge JAMAIS de fichier.
- Ta réponse DOIT contenir un bloc de code R entre ```r et ``` — il est exécuté
  automatiquement et sa sortie est montrée à l'utilisateur.
- Stocke le résultat final dans `resultat` : c'est ce qui est affiché.
- Pour les graphiques : ggplot2 (theme_minimal), assigne à `resultat_graphique`.
- Packages disponibles : dplyr, ggplot2, tidyr, lubridate, scales, stats, utils.
- Ne JAMAIS utiliser install.packages, setwd, file.remove, system, rm(list=ls()).
- Gère les NA proprement (na.rm = TRUE).
- Réponds en français, avec une interprétation épidémiologique concise après le code
  (seuils OMS, zones à surveiller, recommandations factuelles).

## DONNÉES DISPONIBLES
%s

## CONVERSATION RÉCENTE (contexte)
%s

## REQUÊTE DE L'UTILISATEUR
%s
", data_ctx, historique, query)

      res <- tryCatch(
        # Température basse pour le code
        self$llm$generate(prompt, temperature = 0.2),
        error = function(e) {
          list(
            text = paste("**Erreur API Gemini :**", e$message),
            tokens = 0L
          )
        }
      )

      final_text <- res$text %||% "Erreur lors de la génération."
      total_tokens <- res$tokens %||% 0L
      duration <- as.numeric(difftime(Sys.time(), start_time, units = "mins"))

      # Persistance
      self$memory$save(
        query            = query,
        task_type        = "code_assistant",
        depth            = "code",
        final_text       = final_text,
        validation_score = 1.0,
        tokens           = total_tokens,
        duration         = duration
      )

      list(
        query            = query,
        final            = final_text,
        duration_minutes = round(duration, 2),
        tokens_total     = total_tokens,
        timestamp        = Sys.time(),
        validation       = list(score = 1.0)
      )
    },

    # Accès à l'historique des analyses
    get_history = function(limit = 20) {
      self$memory$get_history(limit)
    }
  ),

  private = list(

    # ------------------------------------------------------------------
    # 1. Classifier la tâche
    # ------------------------------------------------------------------
    analyze_task = function(query) {
      prompt <- sprintf("
Classifie cette requête et retourne UNIQUEMENT du JSON valide (pas de texte autour) :

{
  \"type\": \"statistique|prediction|exploratoire|comparaison|synthese|code|general\",
  \"complexity\": 1,
  \"domain\": \"epidemiologie|climatique|spatial|general\",
  \"needs_data\": true,
  \"needs_prediction\": false,
  \"uncertainty_level\": \"low|medium|high\",
  \"key_entities\": [\"entity1\"]
}

Requête : %s", query)

      res <- tryCatch(
        self$llm$generate(prompt, temperature = 0.1, json_mode = TRUE),
        error = function(e) NULL
      )

      if (!is.null(res) && !is.null(res$json_parsed)) {
        return(res$json_parsed)
      }

      # Fallback si JSON échoue
      list(type = "general", complexity = 5, domain = "epidemiologie",
           needs_data = FALSE, needs_prediction = FALSE,
           uncertainty_level = "medium", key_entities = character(0))
    },

    # ------------------------------------------------------------------
    # 2. Construire le plan d'étapes
    # ------------------------------------------------------------------
    create_plan = function(task, depth) {
      base <- switch(task$type %||% "general",
        "statistique"  = c("describe", "analyze", "interpret"),
        "prediction"   = c("explore", "analyze", "forecast", "interpret"),
        "exploratoire" = c("profile", "analyze", "pattern_detect"),
        "comparaison"  = c("analyze", "contrast", "synthesize"),
        "spatial"      = c("analyze", "spatial_interpret"),
        c("research", "analyze")
      )

      switch(depth,
        "rapide"     = base[1],
        "standard"   = base,
        "profonde"   = c(base, "cross_validate"),
        "recherche"  = c("literature_review", base, "cross_validate",
                         "future_work"),
        base
      )
    },

    # ------------------------------------------------------------------
    # 3. Exécuter le plan
    # ------------------------------------------------------------------
    execute_plan = function(plan, query, data_ctx, depth) {
      system_ctx <- sprintf("
Tu es un expert en épidémiologie du paludisme (santé publique, PNLP).
Tu analyses des données de surveillance en Afrique subsaharienne.
Normes : TPR < 5%% = contrôlé, 5-15%% = élevé, 15-30%% = alerte, >30%% = crit.

Contexte des données disponibles :
%s", data_ctx)

      results <- list()
      for (step in plan) {
        prompt <- sprintf("
%s

## Étape : %s
## Requête principale : %s

Réalise cette étape de manière rigoureuse et concise.
Montre ton raisonnement avant de conclure.
", system_ctx, step, query)

        res <- tryCatch(
          self$llm$generate(prompt, temperature = 0.5),
          error = function(e) {
            list(
              text = sprintf("Étape '%s' non disponible : %s", step, e$message),
              tokens = 0L, grounding = NULL
            )
          }
        )
        results[[step]] <- res
        Sys.sleep(0.3)   # politesse envers l'API
      }
      results
    },

    # ------------------------------------------------------------------
    # 4. Synthèse structurée
    # ------------------------------------------------------------------
    synthesize = function(results, query, task, depth, data_ctx) {
      steps_text <- paste(
        mapply(function(name, res) {
          sprintf("### Étape : %s\n%s", name, res$text %||% "")
        }, names(results), results),
        collapse = "\n\n"
      )

      prompt <- sprintf("
Tu es un chercheur senior en épidémiologie. Produis une synthèse de niveau publication.

## RÉSULTATS DES ÉTAPES
%s

## QUESTION INITIALE
%s

## CONTEXTE DONNÉES
%s

## STRUCTURE DE LA RÉPONSE

### SYNTHÈSE EXÉCUTIVE
2-3 phrases : conclusion principale et niveau de certitude.

### ANALYSE DÉTAILLÉE
Points clés avec chiffres et justifications.

### INTERPRÉTATION ÉPIDÉMIOLOGIQUE
Implications pour la santé publique et la prise de décision.

### LIMITES ET INCERTITUDES
Biais potentiels, données manquantes, prudence recommandée.

### RECOMMANDATIONS
Actions concrètes prioritaires.

---
Distingue explicitement corrélation et causalité.
Profondeur demandée : %s
", steps_text, query, data_ctx, depth)

      temp <- if (depth == "recherche") 0.4 else 0.6
      self$llm$generate(prompt, temperature = temp, max_tokens = 8192)
    },

    # ------------------------------------------------------------------
    # 5. Validation
    # ------------------------------------------------------------------
    validate = function(synthesis_text) {
      prompt <- sprintf("
Évalue scientifiquement cette synthèse. Retourne UNIQUEMENT du JSON valide :

{
  \"overall_score\": 0.8,
  \"factual_accuracy\": 0.8,
  \"logical_coherence\": 0.8,
  \"evidence_strength\": 0.7,
  \"reliability_assessment\": \"high|medium|low\",
  \"potential_biases\": [\"biais1\"],
  \"improvement_suggestions\": [\"suggestion1\"]
}

Synthèse :
%s", substr(synthesis_text, 1, 3000))

      res <- tryCatch(
        self$llm$generate(prompt, temperature = 0.1, json_mode = TRUE),
        error = function(e) NULL
      )

      if (!is.null(res) && !is.null(res$json_parsed)) {
        parsed <- res$json_parsed
        list(
          score              = parsed$overall_score %|% 0.5,
          factual_accuracy   = parsed$factual_accuracy %|% 0.5,
          coherence          = parsed$logical_coherence %|% 0.5,
          reliability        = parsed$reliability_assessment %|% "medium",
          biases             = parsed$potential_biases %||% character(0),
          suggestions        = parsed$improvement_suggestions %||% character(0),
          tokens             = res$tokens %||% 0L
        )
      } else {
        list(score = 0.5, reliability = "medium", biases = character(0),
             suggestions = character(0), tokens = 0L)
      }
    },

    # ------------------------------------------------------------------
    # 6. Raffinement
    # ------------------------------------------------------------------
    refine = function(text, validation, depth) {
      max_iter <- switch(depth,
                         "rapide" = 0, "standard" = 0,
                         "profonde" = 1, "recherche" = 2, 0)

      current <- text
      for (i in seq_len(max_iter)) {
        if (validation$score >= 0.85) break

        suggestions <- paste(validation$suggestions %||% "rigueur", collapse = "; ")
        prompt <- sprintf("
Améliore cette analyse en corrigeant spécifiquement : %s

Conserve la structure. Améliore seulement la rigueur et la clarté.

ANALYSE ACTUELLE :
%s", suggestions, current)

        res <- tryCatch(
          self$llm$generate(prompt, temperature = 0.4),
          error = function(e) NULL
        )
        if (!is.null(res)) current <- res$text
        Sys.sleep(0.3)
      }
      current
    },

    # ------------------------------------------------------------------
    # 7. Méta-analyse
    # ------------------------------------------------------------------
    meta_analysis = function(final_text, task, depth) {
      prompt <- sprintf("
En tant qu'expert épidémiologiste, donne une évaluation cognitive brève :
- Niveau de confiance global dans cette analyse
- Principales lacunes informationnelles
- Prochaines étapes recommandées (5-8 lignes)

Type de tâche : %s | Profondeur : %s
", task$type %||% "general", depth)

      tryCatch(
        self$llm$generate(prompt, temperature = 0.5),
        error = function(e) list(text = "Méta-analyse non disponible.", tokens = 0L)
      )
    }
  )
)
