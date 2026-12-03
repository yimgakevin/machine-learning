# Extrait de app_v2_final.R — i18n, palette, authentification, réactifs de base, géo, chatbot, audit trail

  # ── Bandeau global des erreurs d'analyse ───────────────────────────────────
  # Les moteurs journalisent leurs erreurs interceptées via nutri_log_error() ;
  # ce bandeau les rend visibles au lieu de laisser un résultat vide inexpliqué.
  output$nutri_error_banner <- renderUI({
    shiny::invalidateLater(3000)
    errs <- nutri_errors(3)
    if (length(errs) == 0) return(NULL)

    tags$div(
      class = "alert alert-warning nutri-error-banner",
      style = "margin:10px 15px 0;",
      tags$strong(icon("triangle-exclamation"),
                  " Certaines analyses ont rencontré une erreur"),
      tags$ul(
        style = "margin:6px 0 0 18px;padding-left:0;",
        lapply(errs, function(e) {
          tags$li(sprintf("%s — %s : %s", e$time, e$context, e$message))
        })
      ),
      actionButton("nutri_clear_error_log", "Masquer",
                   class = "btn-sm btn-default", style = "margin-top:6px;")
    )
  })

  observeEvent(input$nutri_clear_error_log, {
    nutri_clear_errors()
  }, ignoreInit = TRUE)

  # ── i18n — Langue active ─────────────────────────────────────────────────────
  # TRANSLATIONS et tr() sont déjà chargés globalement via source("i18n.R") en tête de fichier
  lang <- reactiveVal("fr")

  observeEvent(input$lang_fr, { lang("fr") }, ignoreInit = TRUE)
  observeEvent(input$lang_en, { lang("en") }, ignoreInit = TRUE)

  # Highlight du bouton actif
  observe({
    l <- lang()
    if (l == "fr") {
      shinyjs::runjs("
        document.getElementById('lang_fr').style.background='#D4A843';document.getElementById('lang_fr').style.color='#0B3954';
        document.getElementById('lang_en').style.background='rgba(255,255,255,.2)';
      ")
    } else {
      shinyjs::runjs("
        document.getElementById('lang_fr').style.background='rgba(255,255,255,.2)';
        document.getElementById('lang_en').style.background='#D4A843';document.getElementById('lang_en').style.color='#0B3954';
      ")
    }
  })

  # ── Palette globale — reactive helper ──────────────────────────────────────
  # Raccourci : gpal(n, type) retourne n couleurs selon le thème choisi
  gpal <- function(n, type = "cat") {
    pn <- input$global_palette
    if (is.null(pn)) pn <- "OMS officiel"
    get_global_pal(n, type, pn)
  }
  # Nom de la palette active (pour passer aux fonctions)
  gpal_name <- reactive({
    pn <- input$global_palette
    if (is.null(pn)) "OMS officiel" else pn
  })
  # Couleur primaire et secondaire du thème actif
  gprimary   <- function() get_primary_color(gpal_name())
  gsecondary <- function() get_secondary_color(gpal_name())

  # ── Outputs i18n — sidebar upload ──────────────────────────────────────────
  output$sidebar_upload_label <- renderUI({ tr("sidebar_upload", lang()) })
  output$sidebar_btn_label    <- renderUI({ tr("sidebar_btn",    lang()) })
  output$sidebar_formats_label<- renderUI({ tr("sidebar_formats",lang()) })
  output$sidebar_geo_label    <- renderUI({
    tags$span(tags$span("🌐"), "  ", tr("sidebar_geo_config", lang()))
  })

  # ── Outputs i18n — login page ──────────────────────────────────────────────
  output$login_subtitle_out <- renderUI({ tr("login_subtitle",lang()) })
  output$login_user_out     <- renderUI({ tr("login_user",    lang()) })
  output$login_pass_out     <- renderUI({ tr("login_pass",    lang()) })
  output$login_btn_out      <- renderUI({ tr("login_btn",     lang()) })
  output$login_error_out    <- renderUI({ tr("login_error",   lang()) })
  output$login_footer_out   <- renderUI({ tr("login_footer",  lang()) })

  # ── Menu dynamique i18n ────────────────────────────────────────────────────
  output$dynamic_menu <- renderMenu({
    l <- lang()
    sidebarMenu(
      id = "menu",
      menuItem(tr("nav_dashboard",  l), tabName="accueil",    icon=icon("tachometer-alt"), selected=TRUE),
      menuItem(tr("nav_import",     l), tabName="import",     icon=icon("magic")),
      menuItem(tr("nav_explor",     l), tabName="explor",     icon=icon("search")),
      menuItem(tr("nav_dplyr",      l), tabName="dplyr",      icon=icon("filter")),
      menuItem(tr("nav_graphs",     l), icon=icon("chart-bar"),
        menuSubItem(tr("nav_uni",     l), tabName="uni",      icon=icon("chart-bar")),
        menuSubItem(tr("nav_biv",     l), tabName="biv",      icon=icon("braille")),
        menuSubItem(tr("nav_descoms", l), tabName="descoms",  icon=icon("table"))
      ),
      menuItem(tr("nav_infer",      l), tabName="infer",      icon=icon("flask")),
      menuItem(tr("nav_rdim",       l), tabName="rdim",       icon=icon("sitemap")),
      menuItem(tr("nav_clust",      l), tabName="clust",      icon=icon("object-group")),
      menuItem(tr("nav_qualite",    l), tabName="qualite",    icon=icon("check-double")),
      menuItem(tr("nav_prevalence", l), tabName="prevalence", icon=icon("chart-line")),
      menuItem(tr("nav_secu",       l), tabName="secu_alim",  icon=icon("utensils")),
      menuItem(tr("nav_mortalite", l), tabName="mortalite",  icon=icon("skull-crossbones")),
      menuItem(tr("nav_iycf",     l), tabName="iycf",       icon=icon("baby")),
      menuItem(tr("nav_anemie",   l), tabName="anemie",     icon=icon("tint")),
      menuItem(tr("nav_paludisme",l), tabName="paludisme",  icon=icon("bug")),
      menuItem(tr("nav_wash",     l), tabName="wash",       icon=icon("shower")),
      menuItem(tr("nav_menage",   l), tabName="menage",     icon=icon("house-user")),
      menuItem(tr("nav_handicap", l), tabName="handicap",   icon=icon("wheelchair")),
      menuItem(tr("nav_zscore",     l), tabName="zscore",     icon=icon("calculator")),
      menuItem(tr("nav_oms",        l), tabName="oms",        icon=icon("heartbeat")),
      menuItem(tr("nav_carto",      l), tabName="carto",      icon=icon("map")),
      menuItem(tr("nav_epidemio",   l), tabName="epidemio",   icon=icon("virus")),
      menuItem(tr("nav_survie",     l), tabName="survie",     icon=icon("hourglass-half")),
      menuItem(tr("nav_predictif",  l), tabName="predictif",  icon=icon("brain")),
      menuItem(tr("nav_rapport",    l), tabName="rapport",    icon=icon("download")),
      tags$hr(style="border-color:rgba(255,255,255,.15);margin:6px 12px;"),
      menuItem(tr("nav_expert",     l), icon=icon("star"), startExpanded=FALSE,
        menuSubItem(tr("nav_exec_dash",    l), tabName="exec_dash",      icon=icon("tachometer-alt")),
        menuSubItem(tr("nav_qualite_auto", l), tabName="qualite_auto",   icon=icon("shield-alt")),
        menuSubItem(tr("nav_audit",        l), tabName="audit_trail",    icon=icon("history")),
        menuSubItem(tr("nav_temporal",     l), tabName="temporal_tests", icon=icon("chart-line"))
      ),
      tags$hr(style="border-color:rgba(255,255,255,.15);margin:6px 12px;"),
      menuItem(tr("nav_advanced",   l), icon=icon("flask"), startExpanded=FALSE,
        menuSubItem(tr("nav_forecasting", l), tabName="advanced_forecasting", icon=icon("line-chart")),
        menuSubItem(tr("nav_geoloc",      l), tabName="advanced_geolocation", icon=icon("map")),
        menuSubItem(tr("nav_nlp",         l), tabName="advanced_nlp",         icon=icon("comments")),
        menuSubItem(tr("nav_benchmark",   l), tabName="advanced_benchmarking",icon=icon("chart-bar"))
      ),
      tags$hr(style="border-color:rgba(255,255,255,.15);margin:6px 12px;"),
      menuItem(tr("nav_databases",  l), icon=icon("database"), startExpanded=FALSE,
        menuSubItem(tr("nav_db_sql",    l), tabName="db_sql",    icon=icon("table")),
        menuSubItem(tr("nav_dhis2",     l), tabName="db_dhis2",  icon=icon("globe")),
        menuSubItem(tr("nav_odk",       l), tabName="db_odk",    icon=icon("wpforms")),
        menuSubItem(tr("nav_redcap",    l), tabName="db_redcap", icon=icon("hospital"))
      ),
      menuItem(tr("nav_about",      l), tabName="about", icon=icon("info-circle"))
    )
  })

  # ── Réactifs de base (déclarés EN PREMIER — utilisés par tous les modules) ───
  raw_data    <- reactiveVal(NULL)
  mapped_data <- reactiveVal(NULL)
  map_cols    <- reactiveVal(NULL)
  rdim_res    <- reactiveVal(NULL)
  clust_res   <- reactiveVal(NULL)

  # ── AUTHENTIFICATION ────────────────────────────────────────────────────────
  credentials <- shinyauthr::loginServer(
    id            = "login",
    data          = USER_BASE,
    user_col      = user,
    pwd_col       = password,
    sodium_hashed = TRUE,
    log_out       = reactive(input$logout_btn)
  )

  # Afficher l'app uniquement après connexion réussie
  observe({
    req(credentials()$user_auth)
    shinyjs::show("main_app_content")
  })

  # Infos utilisateur connecté (tous les comptes ont les mêmes droits)
  current_user <- reactive({
    req(credentials()$user_auth)
    info <- USER_BASE[USER_BASE$user == credentials()$info$user, ]
    list(
      user = credentials()$info$user,
      name = info$name[1]
    )
  })

  # Badge utilisateur dans le header
  output$header_status <- renderUI({
    if (!isTRUE(credentials()$user_auth)) return(NULL)
    u <- current_user()
    tags$span(
      tags$span(style = "color:#008DC9;font-weight:600;", "👤 Utilisateur"),
      tags$span(style = "opacity:.7;margin-left:6px;", u$name),
      actionLink("logout_btn",
                 label     = tags$span(icon("sign-out-alt"), "Déconnexion"),
                 style     = "color:rgba(255,255,255,.7);margin-left:12px;font-size:11px;")
    )
  })

  # ── SOURCE : Intégration Shiny cartographie (local=TRUE = scope server) ──────
  source("carto_server_outputs.R",   local = TRUE)
  source("carto_expert_integration.R", local = TRUE)
  source("carto_server_pro.R",       local = TRUE)

  # ── SOURCE : Server expert descriptif + inférentiel ────────────────────────
  source("server_desc_infer_expert.R", local = TRUE)

  # ── SÉLECTEUR GÉOGRAPHIQUE MONDIAL ──────────────────────────────────────────
  selected_geo <- carto_country_selector_Server("country_selector")

  observe({
    geo_config <- selected_geo()
    if (isTRUE(geo_config$is_complete)) {
      message(sprintf("✅ GÉOGRAPHIE: %s → %s → %s",
                      geo_config$country_name,
                      geo_config$region,
                      geo_config$department))
    }
  })

  # ── PAYS CARTOGRAPHIQUE : le sélecteur pilote load_gadm() ───────────────────
  observeEvent(selected_geo()$country_code, {
    cc <- selected_geo()$country_code
    if (!is.null(cc) && nzchar(cc)) {
      set_carto_country(cc)
      showNotification(
        sprintf("🗺️ Cartographie alignée sur : %s", get_country_name(cc)),
        type = "message", duration = 3)
    }
  }, ignoreInit = FALSE)

  # ── DÉTECTION AUTOMATIQUE DU PAYS depuis les zones des données ──────────────
  observeEvent(mapped_data(), {
    d <- mapped_data()
    if (is.null(d) || !nrow(d)) return()
    mc <- map_cols()
    col_geo <- if (!is.null(mc$region) && mc$region %in% names(d)) mc$region
               else if (!is.null(mc$dept) && mc$dept %in% names(d)) mc$dept
               else NULL
    if (is.null(col_geo)) return()
    det <- tryCatch(auto_detect_country(d[[col_geo]]), error = function(e) NULL)
    if (!is.null(det)) {
      set_carto_country(det$country)
      showNotification(
        sprintf("🌍 Pays détecté depuis les données : %s (%d %% des zones reconnues)",
                get_country_name(det$country), round(det$ratio * 100)),
        type = "message", duration = 5)
    }
  }, ignoreInit = TRUE)

  # ── NIVEAU 3: CHATBOT IA — Gemini multi-tour + Boutons d'exécution ──────────
  chat_outputs <- chatbot_server("ai_chat",
                                 df          = reactive(mapped_data()),
                                 col_mapping = reactive(map_cols()))

  # Navigation vers l'onglet suggéré par l'IA
  observeEvent(input[["ai_chat-goto_tab"]], {
    tab_target <- input[["ai_chat-goto_tab"]]
    if (!is.null(tab_target) && nzchar(tab_target)) {
      shinydashboard::updateTabItems(session, "menu", selected = tab_target)
      showNotification(sprintf("📍 Navigation : %s", tab_target),
                       type = "message", duration = 3)
    }
  })

  # ── Audit Trail — Journal d'analyse horodaté (Expert) ───────────────────
  # Le journal de session reste en mémoire pour l'UI ; chaque entrée est aussi
  # ajoutée au journal persistant JSON Lines avec chaîne de hachage SHA-256.
  audit_log_rv <- reactiveVal(list())
  audit_path <- audit_default_path()
  session$userData$nutri_audit_user <- "anonyme"

  # Fonction pour ajouter une entrée au journal (isolate pour usage hors contexte réactif)
  add_audit_entry <- function(entry) {
    entry$timestamp  <- entry$timestamp %||% Sys.time()
    entry$session_id <- entry$session_id %||% session$token
    entry$user       <- entry$user %||% session$userData$nutri_audit_user %||% "anonyme"
    entry$app_version <- entry$app_version %||% "2.0"
    entry$details    <- nutri_redact_secrets(entry$details %||% "")

    tryCatch(
      audit_append(entry, path = audit_path, user = entry$user,
                   session_id = entry$session_id),
      error = function(e) nutri_log_error("server_core.R:add_audit_entry", e)
    )

    current <- isolate(audit_log_rv())
    current[[length(current) + 1]] <- entry
    audit_log_rv(current)
  }

  # Auto-log de la session au démarrage (flag pour exécution unique)
  .session_logged <- reactiveVal(FALSE)
  observe({
    if (!isolate(.session_logged())) {
      add_audit_entry(list(
        timestamp = Sys.time(),
        action = "session_start",
        module = "Système",
        details = "Session démarrée — NutriAnalyse Pro v2 Expert"
      ))
      .session_logged(TRUE)
    }
  })

  # Identifier l'utilisateur authentifié dans le journal persistant
  observeEvent(credentials(), {
    if (isTRUE(credentials()$user_auth)) {
      u <- credentials()$info$user
      if (!identical(session$userData$nutri_audit_user, u)) {
        session$userData$nutri_audit_user <- u
        add_audit_entry(list(
          timestamp = Sys.time(), action = "login", module = "Système",
          details = paste0("Connexion: ", u)
        ))
      }
    }
  }, ignoreInit = TRUE)

  observeEvent(input$logout_btn, {
    add_audit_entry(list(
      timestamp = Sys.time(), action = "logout", module = "Système",
      details = paste0("Déconnexion: ", session$userData$nutri_audit_user)
    ))
  }, ignoreInit = TRUE)

  session$onSessionEnded(function() {
    try(
      audit_append(
        list(timestamp = Sys.time(), action = "session_end", module = "Système",
             details = "Session terminée"),
        path = audit_path,
        user = session$userData$nutri_audit_user,
        session_id = session$token
      ),
      silent = TRUE
    )
  })

