# Prompt Expert — Architecture Shiny / DuckDB / DataProvider
# Malaria AI Decision System
# Version finale — Niveau production

---

```
You are a principal R/Shiny and DuckDB architect specializing in production-grade
epidemiological data applications, with deep expertise in:
- R6 object-oriented design
- DuckDB internals and connection lifecycle
- Shiny reactive programming at scale
- Secure sandboxed code execution in R
- Database schema migration patterns

I am building a scalable Shiny application for malaria epidemiological studies.
The app contains modular dashboards for:
  - case-control
  - cross-sectional
  - longitudinal
  - clinical trials

---

## ⚠️ EXISTING ARCHITECTURE — EXTEND ONLY, DO NOT REPLACE

The following already exists and must NOT be modified unless explicitly instructed:

| File                    | Role                                               |
|-------------------------|----------------------------------------------------|
| run_app.R               | Opens single shared app-level `.app_con` DuckDB    |
| db_utils.R              | inserer_cas(), requeter_cas(), optimize_db()       |
| mod_import.R            | Multi-format file import + API connectors          |
| mod_authentification.R  | Role-based auth (admin / analyst / viewer)         |
| data_dictionary.R       | Maps 200+ field variants to 60 standard variables  |
| rv_global               | Shared reactiveValues: user, date_debut, date_fin, |
|                         | granularite, last_refresh                          |

Critical constraint:
  DuckDB supports only ONE read-write connection per .duckdb file.
  NEVER open a new connection per session.
  All sessions reuse the app-level `.app_con` opened in run_app.R.

---

## 🧠 CORE REQUIREMENTS

---

### 1. ADAPTIVE BACKEND — BackendSelector

Detect data size before choosing a backend. Route to DuckDB or in-memory dplyr
transparently. The rest of the app must never depend on which backend is active.

Detection logic (in order of priority):
  1. Check row count via SQL COUNT(*) — never collect() for this
  2. Estimate memory footprint: rows × avg_bytes_per_row
  3. Compare against available system memory (read /proc/meminfo on Linux,
     utils::memory.limit() on Windows)
  4. Apply configurable threshold:
       options(malaria_app.memory_threshold_rows  = 500000)
       options(malaria_app.memory_threshold_mb    = 200)
       options(malaria_app.memory_safety_factor   = 0.30)  # use max 30% of free RAM

Implementation:

```r
# /R/data_access/backend_selector.R

select_backend <- function(con, table_name, filters = list()) {

  row_count <- DBI::dbGetQuery(
    con,
    DBI::sqlInterpolate(con,
      "SELECT COUNT(*) AS n FROM ?table",
      table = DBI::dbQuoteIdentifier(con, table_name)
    )
  )$n

  threshold_rows <- getOption("malaria_app.memory_threshold_rows", 500000)
  threshold_mb   <- getOption("malaria_app.memory_threshold_mb",   200)
  safety_factor  <- getOption("malaria_app.memory_safety_factor",  0.30)

  # Estimate memory cost
  avg_bytes <- 150  # conservative estimate per cell × cols
  ncols     <- length(DBI::dbListFields(con, table_name))
  est_mb    <- (row_count * ncols * avg_bytes) / 1e6

  # Available RAM
  avail_mb <- tryCatch({
    if (.Platform$OS.type == "unix") {
      mem_info <- readLines("/proc/meminfo")
      avail_kb <- as.numeric(gsub("[^0-9]", "",
                    grep("MemAvailable", mem_info, value = TRUE)))
      avail_kb / 1024
    } else {
      utils::memory.limit() * 0.5  # conservative on Windows
    }
  }, error = function(e) Inf)

  use_memory <- row_count  <= threshold_rows &&
                est_mb     <= threshold_mb    &&
                est_mb     <= avail_mb * safety_factor

  if (use_memory) {
    logger::log_info(
      "Backend: IN-MEMORY (dplyr) — {scales::comma(row_count)} rows,
       ~{round(est_mb)} MB"
    )
    df <- DBI::dbReadTable(con, table_name) |> tibble::as_tibble()
    DplyrProvider$new(data = df)
  } else {
    logger::log_info(
      "Backend: DUCKDB (SQL) — {scales::comma(row_count)} rows,
       ~{round(est_mb)} MB estimated"
    )
    DuckDBProvider$new(con = con, table = table_name)
  }
}
```

---

### 2. DATA PROVIDER — R6 with enforced interface

#### 2a. Abstract base class with interface enforcement

```r
# /R/data_access/provider_base.R

ProviderBase <- R6::R6Class("ProviderBase",
  public = list(

    # Interface contract — all subclasses MUST override these
    get_data          = function(...)      { private$.not_implemented("get_data") },
    get_subset        = function(filters)  { private$.not_implemented("get_subset") },
    get_summary       = function()         { private$.not_implemented("get_summary") },
    get_aggregated    = function(group_vars, agg_vars) {
                                             private$.not_implemented("get_aggregated") },
    row_count         = function()         { private$.not_implemented("row_count") },
    backend_type      = function()         { private$.not_implemented("backend_type") },

    # Shared utility: validate filters
    validate_filters = function(filters) {
      stopifnot(is.list(filters))
      allowed_keys <- c("date_debut", "date_fin", "region", "district",
                        "granularite", "espece", "age_groupe", "sexe")
      unknown <- setdiff(names(filters), allowed_keys)
      if (length(unknown) > 0)
        logger::log_warn("Unknown filter keys ignored: {paste(unknown, collapse=', ')}")
      filters[intersect(names(filters), allowed_keys)]
    }
  ),

  private = list(
    .not_implemented = function(method_name) {
      stop(
        sprintf(
          "Method `%s()` is not implemented in provider class `%s`.\n",
          method_name, class(self)[1]
        ),
        "All ProviderBase subclasses must implement the full interface.",
        call. = FALSE
      )
    }
  )
)
```

#### 2b. DuckDBProvider — SQL backend

```r
# /R/data_access/provider_duckdb.R

DuckDBProvider <- R6::R6Class("DuckDBProvider",
  inherit = ProviderBase,

  public = list(
    initialize = function(con, table) {
      private$.con   <- con
      private$.table <- table
      private$.row_cache <- NULL
      invisible(self)
    },

    backend_type = function() "duckdb",

    row_count = function() {
      # Cache the count — invalidated only when last_refresh changes
      if (!is.null(private$.row_cache)) return(private$.row_cache)
      private$.row_cache <- private$.timed_query(
        "SELECT COUNT(*) AS n FROM ?table",
        table = DBI::dbQuoteIdentifier(private$.con, private$.table)
      )$n
      private$.row_cache
    },

    get_subset = function(filters = list()) {
      filters <- self$validate_filters(filters)
      sql     <- private$.build_where(filters)
      private$.timed_query(sql$query, .params = sql$params)
    },

    get_summary = function() {
      private$.timed_query(
        "SELECT
           COUNT(*)                          AS total_cas,
           SUM(cas_confirmes)                AS cas_confirmes,
           SUM(deces)                        AS deces,
           ROUND(AVG(tpr) * 100, 1)          AS tpr_moyen_pct,
           MIN(date)                         AS date_min,
           MAX(date)                         AS date_max,
           COUNT(DISTINCT district_sanitaire) AS n_districts
         FROM ?table",
        table = DBI::dbQuoteIdentifier(private$.con, private$.table)
      )
    },

    get_aggregated = function(group_vars, agg_vars) {
      grp_sql <- paste(
        vapply(group_vars, function(v)
          DBI::dbQuoteIdentifier(private$.con, v), character(1)),
        collapse = ", "
      )
      agg_sql <- paste(
        vapply(names(agg_vars), function(nm)
          sprintf("SUM(%s) AS %s",
            DBI::dbQuoteIdentifier(private$.con, agg_vars[[nm]]),
            DBI::dbQuoteIdentifier(private$.con, nm)
          ), character(1)),
        collapse = ", "
      )
      private$.timed_query(
        sprintf("SELECT %s, %s FROM %s GROUP BY %s",
          grp_sql, agg_sql,
          DBI::dbQuoteIdentifier(private$.con, private$.table),
          grp_sql
        )
      )
    }
  ),

  private = list(
    .con        = NULL,
    .table      = NULL,
    .row_cache  = NULL,

    # Parameterized, timed query wrapper
    .timed_query = function(sql, ...) {
      t0     <- proc.time()
      result <- DBI::dbGetQuery(
        private$.con,
        DBI::sqlInterpolate(private$.con, sql, ...),
      )
      elapsed <- (proc.time() - t0)[["elapsed"]]
      if (elapsed > 2)
        logger::log_warn("Slow DuckDB query ({round(elapsed, 2)}s): {substr(sql,1,80)}")
      tibble::as_tibble(result)
    },

    .build_where = function(filters) {
      clauses <- list()
      params  <- list()

      if (!is.null(filters$date_debut)) {
        clauses <- c(clauses, "date >= ?date_debut")
        params$date_debut <- filters$date_debut
      }
      if (!is.null(filters$date_fin)) {
        clauses <- c(clauses, "date <= ?date_fin")
        params$date_fin <- filters$date_fin
      }
      if (!is.null(filters$district)) {
        clauses <- c(clauses, "district_sanitaire = ?district")
        params$district <- filters$district
      }
      if (!is.null(filters$region)) {
        clauses <- c(clauses, "region_nom = ?region")
        params$region <- filters$region
      }

      where <- if (length(clauses) > 0)
        paste("WHERE", paste(clauses, collapse = " AND "))
      else ""

      list(
        query = sprintf("SELECT * FROM %s %s",
          DBI::dbQuoteIdentifier(private$.con, private$.table), where),
        params = params
      )
    }
  )
)
```

#### 2c. DplyrProvider — in-memory backend

```r
# /R/data_access/provider_dplyr.R

DplyrProvider <- R6::R6Class("DplyrProvider",
  inherit = ProviderBase,

  public = list(
    initialize = function(data) {
      private$.data <- tibble::as_tibble(data)
      invisible(self)
    },

    backend_type = function() "memory",

    row_count = function() nrow(private$.data),

    get_subset = function(filters = list()) {
      filters <- self$validate_filters(filters)
      df      <- private$.data

      if (!is.null(filters$date_debut))
        df <- df |> dplyr::filter(date >= as.Date(filters$date_debut))
      if (!is.null(filters$date_fin))
        df <- df |> dplyr::filter(date <= as.Date(filters$date_fin))
      if (!is.null(filters$district))
        df <- df |> dplyr::filter(district_sanitaire == filters$district)
      if (!is.null(filters$region))
        df <- df |> dplyr::filter(region_nom == filters$region)
      df
    },

    get_summary = function() {
      private$.data |>
        dplyr::summarise(
          total_cas    = dplyr::n(),
          cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
          deces        = sum(deces, na.rm = TRUE),
          tpr_moyen_pct = round(mean(tpr, na.rm = TRUE) * 100, 1),
          date_min     = min(date, na.rm = TRUE),
          date_max     = max(date, na.rm = TRUE),
          n_districts  = dplyr::n_distinct(district_sanitaire)
        )
    },

    get_aggregated = function(group_vars, agg_vars) {
      private$.data |>
        dplyr::summarise(
          dplyr::across(dplyr::all_of(unlist(agg_vars)), sum, na.rm = TRUE,
                        .names = "{.col}"),
          .by = dplyr::all_of(group_vars)
        )
    }
  ),

  private = list(
    .data = NULL
  )
)
```

---

### 3. TRANSACTION MANAGEMENT

All multi-step write operations MUST use explicit DuckDB transactions.
Never let a partial import corrupt the database.

```r
# /R/db/db_transactions.R

#' Execute a multi-step write operation atomically
with_transaction <- function(con, expr) {
  DBI::dbBegin(con)
  result <- tryCatch({
    force(expr)
    DBI::dbCommit(con)
    list(success = TRUE, result = result)
  }, error = function(e) {
    DBI::dbRollback(con)
    logger::log_error("Transaction rolled back: {e$message}")
    list(success = FALSE, error = e$message)
  })
  result
}

# Usage in inserer_cas():
with_transaction(con, {
  inserer_cas_internal(con, df)
  log_audit(con, "IMPORT", "cas_paludisme",
            glue::glue("{nrow(df)} rows from {source}"))
})
```

---

### 4. SQL PARAMETERIZATION — MANDATORY

Never build SQL by string concatenation. Always use DBI::sqlInterpolate()
or DBI::dbGetQuery(params = ...) for ALL queries — even internal ones.

```r
# ✗ FORBIDDEN — SQL injection risk
query <- glue::glue("SELECT * FROM cas WHERE district = '{district}'")

# ✓ CORRECT — parameterized
DBI::dbGetQuery(con,
  DBI::sqlInterpolate(con,
    "SELECT * FROM cas WHERE district = ?d AND date >= ?start",
    d     = district_value,
    start = date_start
  )
)
```

---

### 5. QUERY OBSERVABILITY

Wrap all DuckDB queries in a timing + logging layer.
Flag slow queries (> 2s) and trace all queries in debug mode.

```r
# /R/utils/query_monitor.R

#' Timed, logged DuckDB query
#' @param con DBI connection
#' @param sql Parameterized SQL string
#' @param ... Named parameters for sqlInterpolate
#' @param .label Optional label for log context
db_query <- function(con, sql, ..., .label = NULL) {

  label <- .label %||% substr(trimws(sql), 1, 60)

  if (!DBI::dbIsValid(con)) {
    stop("DuckDB connection is no longer valid. Check .app_con in run_app.R.",
         call. = FALSE)
  }

  t0 <- proc.time()

  result <- tryCatch(
    DBI::dbGetQuery(
      con,
      DBI::sqlInterpolate(con, sql, ...)
    ),
    error = function(e) {
      logger::log_error("Query FAILED [{label}]: {e$message}")
      stop(e)
    }
  )

  elapsed <- (proc.time() - t0)[["elapsed"]]

  if (getOption("malaria_app.debug_queries", FALSE))
    logger::log_debug("Query [{label}] OK in {round(elapsed, 3)}s")

  if (elapsed > 2)
    logger::log_warn("Slow query [{label}] took {round(elapsed, 1)}s")

  if (elapsed > 10)
    rlang::warn(
      glue::glue("Query took {round(elapsed, 1)}s — consider adding an index."),
      class = "slow_query_warning"
    )

  tibble::as_tibble(result)
}
```

---

### 6. SCHEMA MIGRATIONS

Implement a versioned migration system. On app startup, run_app.R must
call run_pending_migrations(con) before opening to users.

```r
# /R/db/db_migrations.R

# Each migration: named by version, idempotent SQL
MIGRATIONS <- list(
  "001_initial_schema" = NULL,  # handled by initialize_schema()

  "002_add_si_grave" = "
    ALTER TABLE cas_paludisme
    ADD COLUMN IF NOT EXISTS si_grave BOOLEAN DEFAULT FALSE;
  ",

  "003_add_indexes" = "
    CREATE INDEX IF NOT EXISTS idx_cas_date
      ON cas_paludisme(date);
    CREATE INDEX IF NOT EXISTS idx_cas_district
      ON cas_paludisme(district_sanitaire);
    CREATE INDEX IF NOT EXISTS idx_cas_region
      ON cas_paludisme(region_nom);
  ",

  "004_add_cas_individuels_fk" = "
    ALTER TABLE cas_individuels
    ADD COLUMN IF NOT EXISTS imported_at TIMESTAMP DEFAULT NOW();
  "
)

run_pending_migrations <- function(con) {
  # Create migration tracking table if absent
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS schema_migrations (
      version    VARCHAR PRIMARY KEY,
      applied_at TIMESTAMP DEFAULT NOW()
    )
  ")

  applied <- DBI::dbGetQuery(con,
    "SELECT version FROM schema_migrations")$version

  pending <- setdiff(names(MIGRATIONS), applied)

  if (length(pending) == 0) {
    logger::log_info("Schema up to date — no migrations pending.")
    return(invisible(NULL))
  }

  for (ver in sort(pending)) {
    sql <- MIGRATIONS[[ver]]
    if (is.null(sql)) next

    logger::log_info("Applying migration: {ver}")
    DBI::dbWithTransaction(con, {
      DBI::dbExecute(con, sql)
      DBI::dbExecute(con,
        DBI::sqlInterpolate(con,
          "INSERT INTO schema_migrations (version) VALUES (?ver)",
          ver = ver
        )
      )
    })
    logger::log_info("Migration {ver} applied successfully.")
  }
}
```

---

### 7. STUDY TYPE DETECTION (schema-aware, both backends)

```r
# /R/utils/study_detection.R

detect_study_type <- function(provider) {

  if (provider$backend_type() == "duckdb") {
    fields <- DBI::dbListFields(provider$.__enclos_env__$private$.con,
                                provider$.__enclos_env__$private$.table)
  } else {
    fields <- names(provider$get_data())
  }

  fields <- tolower(fields)

  rules <- list(
    case_control   = c("exposition", "cas_temoin", "odds_ratio"),
    cross_sectional = c("tpr", "prevalence", "cas_testes"),
    longitudinal   = c("date", "district_sanitaire", "cas_confirmes"),
    clinical_trial = c("bras_etude", "protocol_id", "date_inclusion",
                       "guerison_parasitologique_j28")
  )

  scores <- vapply(rules, function(req_cols) {
    mean(req_cols %in% fields)
  }, numeric(1))

  best       <- which.max(scores)
  confidence <- scores[[best]]

  if (confidence < 0.4) {
    logger::log_warn(
      "Low study type confidence ({round(confidence,2)}) — defaulting to longitudinal"
    )
  }

  list(
    type        = names(best),
    confidence  = round(confidence, 3),
    all_scores  = scores,
    key_columns = fields
  )
}
```

---

### 8. MODULE REGISTRY + DYNAMIC INJECTION

```r
# /R/modules/mod_registry.R

MODULE_REGISTRY <- list(
  list(
    id               = "longitudinal",
    label            = "Longitudinal",
    icon             = "chart-line",
    ui_fn            = mod_longitudinal_ui,
    server_fn        = mod_longitudinal_server,
    required_columns = c("date", "district_sanitaire", "cas_confirmes"),
    min_role         = "viewer"
  ),
  list(
    id               = "case_control",
    label            = "Cas-Témoins",
    icon             = "people-arrows",
    ui_fn            = mod_cc_ui,
    server_fn        = mod_cc_server,
    required_columns = c("exposition", "cas_temoin"),
    min_role         = "analyst"
  ),
  list(
    id               = "cross_sectional",
    label            = "Transversale",
    icon             = "table",
    ui_fn            = mod_cross_ui,
    server_fn        = mod_cross_server,
    required_columns = c("tpr", "cas_testes"),
    min_role         = "viewer"
  ),
  list(
    id               = "clinical_trial",
    label            = "Essai Clinique",
    icon             = "flask",
    ui_fn            = mod_trial_ui,
    server_fn        = mod_trial_server,
    required_columns = c("bras_etude", "protocol_id"),
    min_role         = "analyst"
  ),
  list(
    id               = "r_console",
    label            = "Console R",
    icon             = "terminal",
    ui_fn            = mod_r_console_ui,
    server_fn        = mod_r_console_server,
    required_columns = character(0),
    min_role         = "analyst"   # analyst + admin only
  )
)

#' Filter registry to modules whose required columns exist in provider
#' and that the current user role can access
available_modules <- function(provider, user_role) {
  if (provider$backend_type() == "duckdb") {
    available_cols <- DBI::dbListFields(
      provider$.__enclos_env__$private$.con,
      provider$.__enclos_env__$private$.table
    )
  } else {
    available_cols <- names(provider$get_data())
  }

  role_rank <- c(viewer = 1L, analyst = 2L, admin = 3L)
  user_rank <- role_rank[[user_role]] %||% 0L

  Filter(function(m) {
    cols_ok <- all(m$required_columns %in% available_cols)
    role_ok <- user_rank >= role_rank[[m$min_role]]
    cols_ok && role_ok
  }, MODULE_REGISTRY)
}
```

---

### 9. REACTIVE PIPELINE

```r
# /R/app_server.R (extension to existing server)

# Filters as a single reactive object — NOT individual input reactives
filters_reactive <- reactive({
  list(
    date_debut   = rv_global$date_debut,
    date_fin     = rv_global$date_fin,
    region       = input$filter_region   %||% NULL,
    district     = input$filter_district %||% NULL,
    granularite  = rv_global$granularite
  )
})

# Provider instantiated once, cached by last_refresh
provider_reactive <- reactive({
  req(!is.null(con), DBI::dbIsValid(con))
  # Invalidate cache when new data is imported
  rv_global$last_refresh
  select_backend(con, "cas_paludisme")
}) |> bindCache(rv_global$last_refresh)

# Summary cached by filters + last_refresh
summary_reactive <- reactive({
  provider_reactive()$get_summary()
}) |> bindCache(rv_global$last_refresh)

# Filtered data cached by filter combination + last_refresh
filtered_reactive <- reactive({
  provider_reactive()$get_subset(filters_reactive())
}) |> bindCache(filters_reactive(), rv_global$last_refresh)
```

---

### 10. INTERACTIVE R CONSOLE MODULE — mod_r_console

This module provides a sandboxed R code editor for analyst/admin users.
True isolation via callr::r() (separate OS process), NOT just a new env.

Security assumptions (internal research tool — documented):
  - Users are authenticated researchers with analyst/admin role
  - Network access from callr subprocess is NOT restricted (internal tool)
  - File system write access from subprocess IS a known risk — acceptable
    for internal deployment; add AppArmor/seccomp if exposed externally

```r
# /R/modules/mod_r_console.R

mod_r_console_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::card(
    bslib::card_header(
      shiny::icon("terminal"), " Console R interactive",
      bslib::tooltip(
        shiny::icon("circle-info"),
        "Exécution dans un processus R isolé via callr. Timeout: 30s."
      )
    ),

    bslib::layout_columns(
      col_widths = c(8, 4),

      # ── Éditeur de code ────────────────────────────────────────────────
      bslib::card(
        shinyAce::aceEditor(
          ns("code_editor"),
          value = paste0(
            "# Variables disponibles : df, provider, con\n",
            "# Exemples :\n",
            "#   df |> dplyr::count(region_nom)\n",
            "#   provider$get_summary()\n",
            "#   DBI::dbGetQuery(con, 'SELECT COUNT(*) FROM cas_paludisme')\n\n"
          ),
          mode     = "r",
          theme    = "tomorrow",
          height   = "320px",
          fontSize = 14,
          showLineNumbers = TRUE,
          highlightActiveLine = TRUE,
          autoComplete = "live"
        ),

        shiny::fluidRow(
          shiny::column(6,
            shiny::actionButton(
              ns("btn_run"),
              shiny::tagList(shiny::icon("play"), " Exécuter"),
              class = "btn-success",
              title = "Ctrl+Enter"
            ),
            shiny::actionButton(
              ns("btn_clear"),
              shiny::tagList(shiny::icon("eraser"), " Effacer sortie"),
              class = "btn-outline-secondary ms-2"
            )
          ),
          shiny::column(6,
            shiny::actionButton(
              ns("btn_reset_env"),
              shiny::tagList(shiny::icon("rotate"), " Réinitialiser l'env"),
              class = "btn-outline-warning"
            ),
            shiny::numericInput(
              ns("timeout_sec"), "Timeout (s)",
              value = 30, min = 5, max = 120, step = 5,
              width = "100px"
            )
          )
        )
      ),

      # ── Variables disponibles ──────────────────────────────────────────
      bslib::card(
        bslib::card_header("Variables disponibles"),
        shiny::tableOutput(ns("env_vars_table")),

        bslib::accordion(
          open = FALSE,
          bslib::accordion_panel(
            "Aide rapide",
            shiny::tags$ul(
              shiny::tags$li(shiny::code("df"),
                " — données filtrées (tibble)"),
              shiny::tags$li(shiny::code("provider"),
                " — DataProvider actif"),
              shiny::tags$li(shiny::code("con"),
                " — connexion DuckDB (lecture)"),
              shiny::tags$li(shiny::code("library(tidyverse)"),
                " — disponible")
            )
          )
        )
      )
    ),

    # ── Sorties ─────────────────────────────────────────────────────────
    bslib::card(
      bslib::card_header("Résultats"),
      shiny::uiOutput(ns("console_output"))
    )
  )
}


mod_r_console_server <- function(id, provider_r, filtered_data_r,
                                  con, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {

    # ── Vérification du rôle ───────────────────────────────────────────
    shiny::observe({
      role <- rv_global$user$role %||% "viewer"
      if (!role %in% c("analyst", "admin")) {
        shinyjs::disable("btn_run")
        shinyWidgets::sendSweetAlert(
          session,
          title = "Accès refusé",
          text  = "La console R est réservée aux rôles analyst et admin.",
          type  = "error"
        )
      }
    })

    # ── Variables de l'environnement ──────────────────────────────────
    output$env_vars_table <- shiny::renderTable({
      df       <- filtered_data_r()
      provider <- provider_r()

      tibble::tibble(
        Variable = c("df", "provider", "con"),
        Type     = c(
          paste0("tibble [", scales::comma(nrow(df)), " × ", ncol(df), "]"),
          paste0("DataProvider (", provider$backend_type(), ")"),
          "DuckDB connection"
        )
      )
    }, striped = TRUE, hover = TRUE, bordered = TRUE)

    # ── Exécution du code ─────────────────────────────────────────────
    shiny::observeEvent(input$btn_run, {
      code     <- input$code_editor
      timeout  <- input$timeout_sec %||% 30

      shiny::req(nzchar(trimws(code)))

      # Snapshot des données pour le subprocess (sérialisation propre)
      df_snapshot       <- filtered_data_r()
      provider_snapshot <- provider_r()

      # Log de l'exécution pour l'audit
      log_audit(
        con, "R_CONSOLE", "interactive",
        glue::glue("User: {rv_global$user$login} | Code: {substr(trimws(code), 1, 120)}")
      )

      result <- withProgress(message = "Exécution en cours…", value = 0.5, {

        # ── Exécution dans un processus R séparé via callr ────────────
        tryCatch(
          callr::r(
            func = function(code, df, pkg_path) {
              # Charger les packages dans le subprocess
              suppressMessages({
                library(dplyr,   warn.conflicts = FALSE)
                library(ggplot2, warn.conflicts = FALSE)
                library(tibble,  warn.conflicts = FALSE)
                library(tidyr,   warn.conflicts = FALSE)
                library(stringr, warn.conflicts = FALSE)
              })

              # Environnement d'exécution avec les variables injectées
              exec_env <- new.env(parent = baseenv())
              exec_env$df <- df

              # Capturer toutes les sorties
              output_capture <- evaluate::evaluate(
                code,
                envir     = exec_env,
                stop_on_error = 0  # capture errors, don't stop
              )

              output_capture
            },
            args    = list(code = code, df = df_snapshot),
            timeout = timeout,
            error   = "error"
          ),
          error = function(e) {
            if (grepl("timed out", e$message, ignore.case = TRUE)) {
              list(list(
                class   = "error",
                message = glue::glue("Timeout atteint ({timeout}s). ",
                  "Simplifiez votre code ou augmentez le timeout.")
              ))
            } else {
              list(list(class = "error", message = e$message))
            }
          }
        )
      })

      # ── Rendu des résultats ───────────────────────────────────────
      output$console_output <- shiny::renderUI({
        render_console_output(result, ns = session$ns)
      })
    })

    # ── Effacer sortie ────────────────────────────────────────────────
    shiny::observeEvent(input$btn_clear, {
      output$console_output <- shiny::renderUI(shiny::div())
    })
  })
}


#' Render evaluate() output to Shiny UI elements
render_console_output <- function(eval_result, ns) {
  if (is.null(eval_result)) return(shiny::div())

  items <- lapply(eval_result, function(item) {

    cls <- class(item)

    if (inherits(item, "source")) {
      return(NULL)  # skip echoed source lines

    } else if (inherits(item, "character")) {
      shiny::pre(
        paste(item, collapse = "\n"),
        class = "bg-light p-2 rounded border font-monospace",
        style = "font-size: 13px; max-height: 400px; overflow-y: auto;"
      )

    } else if (inherits(item, "data.frame")) {
      DT::renderDT(
        DT::datatable(item,
          options  = list(pageLength = 10, scrollX = TRUE),
          class    = "cell-border stripe compact"
        )
      )

    } else if (inherits(item, "gg") || inherits(item, "recordedplot")) {
      shiny::plotOutput(ns(paste0("plot_", sample(1e6, 1))))

    } else if (inherits(item, "error") || inherits(item, "simpleError")) {
      shiny::div(
        class = "alert alert-danger",
        shiny::icon("circle-xmark"), " ",
        shiny::strong("Erreur : "),
        conditionMessage(item)
      )

    } else if (inherits(item, "warning") || inherits(item, "simpleWarning")) {
      shiny::div(
        class = "alert alert-warning",
        shiny::icon("triangle-exclamation"), " ",
        shiny::strong("Avertissement : "),
        conditionMessage(item)
      )

    } else if (inherits(item, "message")) {
      shiny::div(
        class = "alert alert-info",
        shiny::icon("circle-info"), " ",
        conditionMessage(item)
      )
    } else {
      NULL
    }
  })

  do.call(shiny::tagList, Filter(Negate(is.null), items))
}
```

---

### 11. EXAMPLE QUERIES — SQL + dplyr equivalents

#### Case-control: 2×2 contingency table + OR with CI

```sql
-- DuckDB SQL
SELECT
  SUM(CASE WHEN exposition = 1 AND cas_temoin = 'cas'    THEN 1 ELSE 0 END) AS a,
  SUM(CASE WHEN exposition = 0 AND cas_temoin = 'cas'    THEN 1 ELSE 0 END) AS b,
  SUM(CASE WHEN exposition = 1 AND cas_temoin = 'temoin' THEN 1 ELSE 0 END) AS c,
  SUM(CASE WHEN exposition = 0 AND cas_temoin = 'temoin' THEN 1 ELSE 0 END) AS d,
  ROUND((
    SUM(CASE WHEN exposition = 1 AND cas_temoin = 'cas'    THEN 1.0 ELSE 0 END) *
    SUM(CASE WHEN exposition = 0 AND cas_temoin = 'temoin' THEN 1.0 ELSE 0 END)
  ) / NULLIF(
    SUM(CASE WHEN exposition = 0 AND cas_temoin = 'cas'    THEN 1.0 ELSE 0 END) *
    SUM(CASE WHEN exposition = 1 AND cas_temoin = 'temoin' THEN 1.0 ELSE 0 END),
    0
  ), 3) AS odds_ratio
FROM cas_paludisme
WHERE date BETWEEN ?date_debut AND ?date_fin;
```

```r
# dplyr equivalent
df |>
  dplyr::summarise(
    a  = sum(exposition == 1 & cas_temoin == "cas",    na.rm = TRUE),
    b  = sum(exposition == 0 & cas_temoin == "cas",    na.rm = TRUE),
    c  = sum(exposition == 1 & cas_temoin == "temoin", na.rm = TRUE),
    d  = sum(exposition == 0 & cas_temoin == "temoin", na.rm = TRUE)
  ) |>
  dplyr::mutate(
    odds_ratio = (a * d) / (b * c),
    ci_low     = exp(log(odds_ratio) - 1.96 * sqrt(1/a + 1/b + 1/c + 1/d)),
    ci_high    = exp(log(odds_ratio) + 1.96 * sqrt(1/a + 1/b + 1/c + 1/d))
  )
```

#### Cross-sectional: prevalence by district

```sql
-- DuckDB SQL
SELECT
  district_sanitaire,
  SUM(cas_confirmes)                           AS cas_confirmes,
  SUM(cas_testes)                              AS cas_testes,
  ROUND(SUM(cas_confirmes) * 100.0
        / NULLIF(SUM(cas_testes), 0), 2)       AS prevalence_pct,
  SUM(population_totale)                       AS population
FROM cas_paludisme
WHERE date BETWEEN ?date_debut AND ?date_fin
GROUP BY district_sanitaire
ORDER BY prevalence_pct DESC;
```

```r
# dplyr equivalent
df |>
  dplyr::summarise(
    cas_confirmes   = sum(cas_confirmes,   na.rm = TRUE),
    cas_testes      = sum(cas_testes,      na.rm = TRUE),
    population      = sum(population_totale, na.rm = TRUE),
    .by = district_sanitaire
  ) |>
  dplyr::mutate(
    prevalence_pct = round(cas_confirmes * 100 / cas_testes, 2)
  ) |>
  dplyr::arrange(dplyr::desc(prevalence_pct))
```

#### Longitudinal: monthly time series with 3-month rolling average

```sql
-- DuckDB SQL (window function)
SELECT
  DATE_TRUNC('month', date)              AS mois,
  SUM(cas_confirmes)                     AS cas_confirmes,
  ROUND(AVG(SUM(cas_confirmes)) OVER (
    ORDER BY DATE_TRUNC('month', date)
    ROWS BETWEEN 2 PRECEDING AND CURRENT ROW
  ), 1)                                  AS moyenne_mobile_3m
FROM cas_paludisme
WHERE district_sanitaire = ?district
GROUP BY DATE_TRUNC('month', date)
ORDER BY mois;
```

```r
# dplyr + slider equivalent
df |>
  dplyr::filter(district_sanitaire == district_value) |>
  dplyr::mutate(mois = lubridate::floor_date(date, "month")) |>
  dplyr::summarise(cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
                   .by = mois) |>
  dplyr::arrange(mois) |>
  dplyr::mutate(
    moyenne_mobile_3m = slider::slide_dbl(
      cas_confirmes, mean, na.rm = TRUE,
      .before = 2, .complete = FALSE
    )
  )
```

#### Clinical trial: per-arm summary

```sql
-- DuckDB SQL
SELECT
  bras_etude,
  COUNT(*)                                     AS n,
  ROUND(AVG(hemoglobine_g_dl), 2)              AS hb_moyenne,
  ROUND(STDDEV(hemoglobine_g_dl), 2)           AS hb_sd,
  ROUND(MEDIAN(hemoglobine_g_dl), 2)           AS hb_mediane,
  ROUND(AVG(guerison_parasitologique_j28), 3)  AS taux_guerison
FROM cas_paludisme
WHERE protocol_id = ?protocol
GROUP BY bras_etude;
```

```r
# dplyr equivalent
df |>
  dplyr::filter(protocol_id == protocol_value) |>
  dplyr::summarise(
    n              = dplyr::n(),
    hb_moyenne     = round(mean(hemoglobine_g_dl, na.rm = TRUE), 2),
    hb_sd          = round(sd(hemoglobine_g_dl,   na.rm = TRUE), 2),
    hb_mediane     = round(median(hemoglobine_g_dl, na.rm = TRUE), 2),
    taux_guerison  = round(mean(guerison_parasitologique_j28, na.rm = TRUE), 3),
    .by = bras_etude
  )
```

---

## 🎯 OUTPUT — Deliver in this order

1. BackendSelector (backend_selector.R)
2. ProviderBase + DuckDBProvider + DplyrProvider (full R6 code)
3. db_transactions.R (with_transaction helper)
4. db_migrations.R (MIGRATIONS list + run_pending_migrations)
5. query_monitor.R (db_query with timing + health check)
6. study_detection.R (detect_study_type for both backends)
7. mod_registry.R (MODULE_REGISTRY + available_modules)
8. mod_r_console.R (full UI + server with callr sandboxing)
9. Reactive pipeline snippet (app_server.R extension)
10. All SQL + dplyr equivalents for the 4 study types

---

## ⚠️ FINAL CONSTRAINTS

- Single app-level DuckDB connection — NEVER per session
- ALL SQL must use DBI::sqlInterpolate() — no string concatenation
- ALL multi-step writes must use DBI::dbWithTransaction()
- mod_r_console must use callr::r() — NOT eval() in globalenv
- New code must integrate with rv_global$last_refresh for cache invalidation
- Required packages: R6, callr, evaluate, shinyAce, slider, logger
- Write production-level, commented code with explicit error handling
```
