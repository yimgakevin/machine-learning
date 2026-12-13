# =============================================================================
# R/mod_manipulation_r.R
# Module de Manipulation de Données avec R
# Éditeur de code interactif + tidyverse + visualisation
# Malaria AI Decision System — DSAMID
# =============================================================================

#' UI du module Manipulation R
#' @param id Namespace Shiny
#' @export
mod_manipulation_r_ui <- function(id) {

  ns <- shiny::NS(id)

  shiny::tagList(

    # ── Callout pédagogique ──────────────────────────────────────────────────
    shiny::div(
      class = "callout callout-info",
      shiny::h5(shiny::icon("code"), " Console R Interactive"),
      shiny::p(
        "Manipulez vos données directement avec du code R. ",
        "Les packages ", shiny::strong("tidyverse"), " (dplyr, tidyr, ggplot2, ",
        "stringr, forcats, lubridate, purrr) sont pré-chargés. ",
        "La variable ", shiny::code("donnees"), " contient le jeu de données ",
        "importé. Utilisez ", shiny::code("resultat"), " pour stocker vos ",
        "résultats et les afficher."
      )
    ),

    shiny::fluidRow(

      # ── Panneau gauche : éditeur + contrôles ─────────────────────────────
      shiny::column(
        6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("terminal"), " Éditeur de Code R"),
          status = "primary", solidHeader = TRUE, width = 12,
          collapsible = FALSE,

          # Barre d'outils
          shiny::div(
            style = "margin-bottom: 10px; display: flex; gap: 8px; flex-wrap: wrap;",

            shiny::actionButton(
              ns("btn_exec"), shiny::tagList(shiny::icon("play"), " Exécuter"),
              class = "btn-success btn-sm"
            ),
            shiny::actionButton(
              ns("btn_clear_code"), shiny::tagList(shiny::icon("eraser"), " Effacer"),
              class = "btn-warning btn-sm"
            ),
            shiny::actionButton(
              ns("btn_clear_console"),
              shiny::tagList(shiny::icon("broom"), " Vider console"),
              class = "btn-secondary btn-sm"
            ),
            shiny::downloadButton(
              ns("btn_download_result"), "Télécharger résultat",
              class = "btn-info btn-sm"
            )
          ),

          # Éditeur de code
          shinyAce::aceEditor(
            ns("code_editor"),
            mode = "r",
            theme = "tomorrow",
            value = paste(
              "# === Manipulation de données avec R ===",
              "# La variable 'donnees' contient vos données importées",
              "# Utilisez 'resultat' pour stocker et afficher le résultat",
              "",
              "# Exemple 1 : Aperçu des données",
              "resultat <- head(donnees, 20)",
              "",
              "# Exemple 2 : Résumé statistique",
              "# resultat <- donnees |> summary()",
              "",
              "# Exemple 3 : Filtrage avec dplyr",
              "# resultat <- donnees |>",
              "#   filter(!is.na(cas_confirmes)) |>",
              "#   group_by(region_nom) |>",
              "#   summarise(",
              "#     total_cas = sum(cas_confirmes, na.rm = TRUE),",
              "#     moyenne = mean(cas_confirmes, na.rm = TRUE),",
              "#     n = n()",
              "#   ) |>",
              "#   arrange(desc(total_cas))",
              "",
              "# Exemple 4 : Graphique ggplot2",
              "# resultat <- donnees |>",
              "#   ggplot(aes(x = date, y = cas_confirmes)) +",
              "#   geom_line() +",
              "#   theme_minimal() +",
              "#   labs(title = 'Évolution des cas')",
              sep = "\n"
            ),
            height = "400px",
            fontSize = 14,
            showLineNumbers = TRUE,
            tabSize = 2,
            autoComplete = "live",
            placeholder = "Écrivez votre code R ici..."
          ),

          # Raccourci clavier
          shiny::p(
            shiny::icon("keyboard"), " ",
            shiny::tags$kbd("Ctrl"), " + ", shiny::tags$kbd("Entrée"),
            " pour exécuter",
            style = "color: #7f8c8d; font-size: 12px; margin-top: 5px;"
          )
        ),

        # ── Snippets prédéfinis ────────────────────────────────────────────
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("magic-wand-sparkles"), " Snippets Prédéfinis"
          ),
          status = "info", solidHeader = TRUE, width = 12,
          collapsed = TRUE, collapsible = TRUE,

          shiny::div(
            style = "display: flex; gap: 6px; flex-wrap: wrap;",

            shiny::actionButton(
              ns("snip_summary"), "Résumé",
              class = "btn-outline-primary btn-sm", icon = shiny::icon("table")
            ),
            shiny::actionButton(
              ns("snip_missing"), "Valeurs manquantes",
              class = "btn-outline-warning btn-sm", icon = shiny::icon("question")
            ),
            shiny::actionButton(
              ns("snip_group"), "Grouper & résumer",
              class = "btn-outline-success btn-sm", icon = shiny::icon("layer-group")
            ),
            shiny::actionButton(
              ns("snip_plot_hist"), "Histogramme",
              class = "btn-outline-info btn-sm", icon = shiny::icon("chart-bar")
            ),
            shiny::actionButton(
              ns("snip_plot_scatter"), "Nuage de points",
              class = "btn-outline-info btn-sm", icon = shiny::icon("braille")
            ),
            shiny::actionButton(
              ns("snip_plot_box"), "Boxplot",
              class = "btn-outline-info btn-sm", icon = shiny::icon("chart-area")
            ),
            shiny::actionButton(
              ns("snip_pivot"), "Pivoter",
              class = "btn-outline-secondary btn-sm", icon = shiny::icon("rotate")
            ),
            shiny::actionButton(
              ns("snip_correlation"), "Corrélations",
              class = "btn-outline-danger btn-sm", icon = shiny::icon("link")
            ),
            shiny::actionButton(
              ns("snip_top_n"), "Top N",
              class = "btn-outline-dark btn-sm", icon = shiny::icon("ranking-star")
            ),
            shiny::actionButton(
              ns("snip_date_agg"), "Agrégation temporelle",
              class = "btn-outline-primary btn-sm", icon = shiny::icon("calendar")
            )
          )
        ),

        # ── Bibliothèque de codes AED ────────────────────────────────────
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("book-open"), " Bibliothèque de codes — Analyse Exploratoire (AED)"
          ),
          status = "success", solidHeader = TRUE, width = 12,
          collapsed = TRUE, collapsible = TRUE,
          shiny::p(style = "font-size:12.5px; color:#607983;",
            "Cliquez « Insérer » pour charger le code dans l'éditeur, ",
            "puis « Exécuter ». La variable ", shiny::tags$code("donnees"),
            " contient votre dataset, ", shiny::tags$code("resultat"),
            " le résultat affiché."),
          shiny::uiOutput(ns("aed_library"))
        )
      ),

      # ── Panneau droit : résultats ────────────────────────────────────────
      shiny::column(
        6,

        # Console de sortie
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("display"), " Console de Sortie"),
          status = "success", solidHeader = TRUE, width = 12,
          collapsible = FALSE,

          # Messages d'exécution
          shiny::uiOutput(ns("exec_status")),

          # Sortie texte
          shiny::verbatimTextOutput(ns("console_output")),

          # Sortie graphique
          shiny::plotOutput(ns("plot_output"), height = "400px"),

          # Sortie tableau
          DT::DTOutput(ns("table_output"))
        ),

        # Infos sur les données
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("circle-info"), " Informations sur les Données"
          ),
          status = "secondary", solidHeader = TRUE, width = 12,
          collapsed = TRUE, collapsible = TRUE,

          shiny::verbatimTextOutput(ns("data_info"))
        )
      )
    )
  )
}


# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Manipulation R
#' @param id Namespace
#' @param df Reactive contenant le data.frame
#' @export
mod_manipulation_r_server <- function(id, df = NULL, rv_global = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Historique de la console ────────────────────────────────────────────
    console_history <- shiny::reactiveVal("")
    last_result <- shiny::reactiveVal(NULL)
    last_plot <- shiny::reactiveVal(NULL)
    last_table <- shiny::reactiveVal(NULL)
    exec_msg <- shiny::reactiveVal(NULL)

    # ── Environnement d'exécution isolé (sandbox) ─────────────────────────
    # parent = baseenv() : le code utilisateur n'hérite ni de l'environnement
    # de l'application (con, session, rv...) ni de la search path globale.
    # Les fonctions des packages courants sont exposées explicitement
    # (même patron que le sandbox de l'agent IA).
    exec_env <- new.env(parent = baseenv())

    # Pré-charger les packages dans l'environnement (exports assignés)
    shiny::observe(sans_erreur(function() {
      tryCatch({
        for (pkg in c("dplyr", "tidyr", "ggplot2", "stringr", "forcats",
                      "lubridate", "purrr", "tibble", "readr", "scales",
                      "stats", "utils", "grDevices", "graphics", "MASS",
                      "zoo", "survival", "forecast", "data.table",
                      "classInt", "RColorBrewer")) {
          if (!requireNamespace(pkg, quietly = TRUE)) next
          ns_pkg <- asNamespace(pkg)
          for (fn in getNamespaceExports(ns_pkg)) {
            if (!exists(fn, envir = exec_env, inherits = FALSE)) {
              assign(fn, get(fn, envir = ns_pkg), envir = exec_env)
            }
          }
        }
      }, error = function(e) {
        logger::log_warn("Chargement packages manipulation: {e$message}")
      })
    }, contexte = "[MANIP-R] packages"))

    # library()/require() dans le sandbox : exposent les exports du package
    # dans exec_env (le library() de base attacherait hors du sandbox).
    assign("library", function(package, ...) {
      pkg <- deparse(substitute(package))
      if (!requireNamespace(pkg, quietly = TRUE))
        stop("Package non installé : ", pkg)
      ns_pkg <- asNamespace(pkg)
      for (fn in getNamespaceExports(ns_pkg)) {
        if (!exists(fn, envir = exec_env, inherits = FALSE))
          assign(fn, get(fn, envir = ns_pkg), envir = exec_env)
      }
      invisible(pkg)
    }, envir = exec_env)
    assign("require", function(package, ...) {
      pkg <- deparse(substitute(package))
      if (!requireNamespace(pkg, quietly = TRUE)) return(FALSE)
      ns_pkg <- asNamespace(pkg)
      for (fn in getNamespaceExports(ns_pkg)) {
        if (!exists(fn, envir = exec_env, inherits = FALSE))
          assign(fn, get(fn, envir = ns_pkg), envir = exec_env)
      }
      TRUE
    }, envir = exec_env)

    # Injecter les données dans l'environnement d'exécution
    shiny::observe(sans_erreur(function() {
      shiny::req(df)
      d <- tryCatch(df(), error = function(e) NULL)
      if (!is.null(d) && nrow(d) > 0) {
        exec_env$donnees <- d
      }
    }, contexte = "[MANIP-R] injection données"))

    # ── Exécution du code ──────────────────────────────────────────────────
    run_code <- function() {
      if (!is.null(rv_global) && !verifier_droits(rv_global, "manipulation_r")) {
        exec_msg(shiny::div(
          class = "alert alert-danger",
          shiny::icon("lock"), " Accès refusé : module non autorisé pour votre rôle."
        ))
        return()
      }
      code <- input$code_editor
      if (is.null(code) || trimws(code) == "") {
        exec_msg(shiny::div(
          class = "alert alert-warning",
          shiny::icon("exclamation-triangle"), " Aucun code à exécuter."
        ))
        return()
      }

      # Réinitialiser
      last_plot(NULL)
      last_table(NULL)
      last_result(NULL)

      start_time <- Sys.time()

      # Capturer sortie + erreurs
      output_text <- ""
      result <- NULL
      plot_captured <- NULL

      tryCatch({
        # Exécuter et capturer la sortie texte
        output_text <- utils::capture.output({
          # Capturer un éventuel graphique
          grDevices::png(tf <- tempfile(fileext = ".png"),
                        width = 800, height = 500, res = 100)
          on.exit(grDevices::dev.off(), add = TRUE)

          result <<- eval(parse(text = code), envir = exec_env)
        }, type = "output")

        grDevices::dev.off()
        on.exit()

        # Vérifier si un graphique a été produit
        if (file.exists(tf) && file.info(tf)$size > 1000) {
          plot_captured <- tf
        }

        elapsed <- round(as.numeric(difftime(Sys.time(), start_time,
                                             units = "secs")), 3)

        # Déterminer le type de résultat
        if (inherits(result, "gg") || inherits(result, "ggplot")) {
          last_plot(result)
          exec_msg(shiny::div(
            class = "alert alert-success",
            shiny::icon("check-circle"),
            sprintf(" Graphique généré avec succès (%.3fs)", elapsed)
          ))
        } else if (is.data.frame(result)) {
          last_table(result)
          exec_env$resultat <- result
          exec_msg(shiny::div(
            class = "alert alert-success",
            shiny::icon("check-circle"),
            sprintf(" Tableau : %d lignes x %d colonnes (%.3fs)",
                    nrow(result), ncol(result), elapsed)
          ))
        } else if (!is.null(plot_captured)) {
          # Base R plot detected
          last_result(paste(output_text, collapse = "\n"))
          exec_msg(shiny::div(
            class = "alert alert-success",
            shiny::icon("check-circle"),
            sprintf(" Graphique base R détecté (%.3fs)", elapsed)
          ))
        } else {
          # Texte / autre
          if (!is.null(result)) {
            exec_env$resultat <- result
          }
          full_output <- paste(
            c(output_text, if (!is.null(result)) utils::capture.output(print(result))),
            collapse = "\n"
          )
          last_result(full_output)
          exec_msg(shiny::div(
            class = "alert alert-success",
            shiny::icon("check-circle"),
            sprintf(" Code exécuté avec succès (%.3fs)", elapsed)
          ))
        }

        # Ajouter à l'historique
        old <- console_history()
        timestamp <- format(Sys.time(), "[%H:%M:%S]")
        new_entry <- paste0(
          timestamp, "\n> ", gsub("\n", "\n+ ", code), "\n",
          paste(output_text, collapse = "\n"), "\n"
        )
        console_history(paste0(old, new_entry))

      }, error = function(e) {
        exec_msg(shiny::div(
          class = "alert alert-danger",
          shiny::icon("times-circle"),
          shiny::strong(" Erreur : "), e$message
        ))
        last_result(paste("ERREUR:", e$message))
      }, warning = function(w) {
        exec_msg(shiny::div(
          class = "alert alert-warning",
          shiny::icon("exclamation-triangle"),
          shiny::strong(" Avertissement : "), w$message
        ))
      })
    }

    # ── Bouton exécuter ────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_exec, sans_erreur(function() run_code(),
      contexte = "[MANIP-R] exécution"))

    # ── Raccourci Ctrl+Entrée ──────────────────────────────────────────────
    shiny::observeEvent(input$code_editor_shinyAce_hotkey, sans_erreur(function() {
      run_code()
    }, contexte = "[MANIP-R] hotkey"))

    # ── Effacer le code ────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_clear_code, sans_erreur(function() {
      shinyAce::updateAceEditor(session, "code_editor", value = "")
    }, contexte = "[MANIP-R] clear code"))

    # ── Vider la console ───────────────────────────────────────────────────
    shiny::observeEvent(input$btn_clear_console, sans_erreur(function() {
      console_history("")
      last_result(NULL)
      last_plot(NULL)
      last_table(NULL)
      exec_msg(NULL)
    }, contexte = "[MANIP-R] clear console"))

    # ── Snippets prédéfinis ────────────────────────────────────────────────
    snippets <- list(
      snip_summary = paste(
        "# Résumé statistique des données",
        "resultat <- donnees |>",
        "  summary() |>",
        "  as.data.frame()",
        sep = "\n"
      ),
      snip_missing = paste(
        "# Analyse des valeurs manquantes",
        "resultat <- donnees |>",
        "  summarise(across(everything(), ~sum(is.na(.)))) |>",
        "  tidyr::pivot_longer(everything(),",
        "    names_to = 'variable',",
        "    values_to = 'nb_manquants'",
        "  ) |>",
        "  mutate(pct = round(nb_manquants / nrow(donnees) * 100, 2)) |>",
        "  filter(nb_manquants > 0) |>",
        "  arrange(desc(nb_manquants))",
        sep = "\n"
      ),
      snip_group = paste(
        "# Grouper et résumer",
        "# Remplacez 'colonne_groupe' et 'colonne_valeur'",
        "resultat <- donnees |>",
        "  group_by(colonne_groupe) |>",
        "  summarise(",
        "    n = n(),",
        "    moyenne = mean(colonne_valeur, na.rm = TRUE),",
        "    ecart_type = sd(colonne_valeur, na.rm = TRUE),",
        "    mediane = median(colonne_valeur, na.rm = TRUE),",
        "    min = min(colonne_valeur, na.rm = TRUE),",
        "    max = max(colonne_valeur, na.rm = TRUE)",
        "  ) |>",
        "  arrange(desc(n))",
        sep = "\n"
      ),
      snip_plot_hist = paste(
        "# Histogramme",
        "# Remplacez 'colonne_numerique'",
        "resultat <- donnees |>",
        "  ggplot(aes(x = colonne_numerique)) +",
        "  geom_histogram(fill = '#3498db', color = 'white', bins = 30) +",
        "  theme_minimal() +",
        "  labs(",
        "    title = 'Distribution',",
        "    x = 'Valeur',",
        "    y = 'Fréquence'",
        "  )",
        sep = "\n"
      ),
      snip_plot_scatter = paste(
        "# Nuage de points",
        "# Remplacez 'col_x' et 'col_y'",
        "resultat <- donnees |>",
        "  ggplot(aes(x = col_x, y = col_y)) +",
        "  geom_point(alpha = 0.5) +",
        "  geom_smooth(method = 'lm', se = TRUE) +",
        "  theme_minimal() +",
        "  labs(title = 'Relation entre X et Y')",
        sep = "\n"
      ),
      snip_plot_box = paste(
        "# Boxplot",
        "# Remplacez 'col_groupe' et 'col_valeur'",
        "resultat <- donnees |>",
        "  ggplot(aes(x = col_groupe, y = col_valeur, fill = col_groupe)) +",
        "  geom_boxplot() +",
        "  theme_minimal() +",
        "  theme(legend.position = 'none') +",
        "  labs(title = 'Distribution par groupe')",
        sep = "\n"
      ),
      snip_pivot = paste(
        "# Pivoter les données (large -> long)",
        "resultat <- donnees |>",
        "  tidyr::pivot_longer(",
        "    cols = where(is.numeric),",
        "    names_to = 'variable',",
        "    values_to = 'valeur'",
        "  )",
        sep = "\n"
      ),
      snip_correlation = paste(
        "# Matrice de corrélation",
        "resultat <- donnees |>",
        "  select(where(is.numeric)) |>",
        "  cor(use = 'pairwise.complete.obs') |>",
        "  round(3) |>",
        "  as.data.frame()",
        sep = "\n"
      ),
      snip_top_n = paste(
        "# Top 10 par une variable",
        "# Remplacez 'colonne_valeur'",
        "resultat <- donnees |>",
        "  slice_max(order_by = colonne_valeur, n = 10)",
        sep = "\n"
      ),
      snip_date_agg = paste(
        "# Agrégation temporelle",
        "# Remplacez 'date' et 'cas_confirmes'",
        "resultat <- donnees |>",
        "  mutate(mois = floor_date(date, 'month')) |>",
        "  group_by(mois) |>",
        "  summarise(",
        "    total = sum(cas_confirmes, na.rm = TRUE),",
        "    moyenne = mean(cas_confirmes, na.rm = TRUE)",
        "  ) |>",
        "  ggplot(aes(x = mois, y = total)) +",
        "  geom_line(linewidth = 1) +",
        "  geom_point() +",
        "  theme_minimal() +",
        "  labs(title = 'Évolution mensuelle', x = 'Mois', y = 'Total')",
        sep = "\n"
      )
    )

    # Fusionner les codes AED dans les snippets (même mécanisme d'insertion)
    snippets <- c(
      snippets,
      setNames(
        vapply(AED_CODES, function(x) x$code, character(1)),
        paste0("ins_", vapply(AED_CODES, function(x) x$key, character(1)))
      )
    )

    # Observer chaque snippet
    purrr::iwalk(snippets, function(code, name) {
      shiny::observeEvent(input[[name]], sans_erreur(function() {
        shinyAce::updateAceEditor(session, "code_editor", value = code)
      }, contexte = "[MANIP-R] snippet"))
    })

    # ── Bibliothèque de codes AED ────────────────────────────────────────
    # Rendu groupé par catégorie, bouton « Insérer » par snippet
    output$aed_library <- shiny::renderUI({
      n_codes <- length(AED_CODES %||% list())
      cats <- unique(vapply(AED_CODES %||% list(), function(x) x$categorie, character(1)))
      blocs <- lapply(cats, function(cat) {
        entrees <- Filter(function(x) identical(x$categorie, cat), AED_CODES)
        boutons <- lapply(entrees, function(e) {
          shiny::div(
            class = "aed-item",
            shiny::div(class = "aed-item-head",
              shiny::strong(e$titre),
              shiny::actionButton(
                ns(paste0("ins_", e$key)), "Insérer dans l'éditeur",
                icon = shiny::icon("arrow-left"),
                class = "btn-outline-success btn-sm")
            ),
            shiny::div(class = "aed-item-desc", e$description)
          )
        })
        shiny::tagList(
          shiny::h6(style = "color:#087f74; font-weight:800; margin:14px 0 6px;",
                    shiny::icon("folder-open"), " ", cat),
          boutons
        )
      })
      shiny::tagList(
        shiny::p(style = "font-size:11px; color:#95a5a6;",
                 sprintf("Debug : %d snippets chargés.", n_codes)),
        blocs
      )
    })

    # La bibliothèque vit dans une carte repliée : sans ce réglage, la sortie
    # reste suspendue quand la carte est fermée et jamais réveillée par
    # bs4Dash (même mécanisme que les corrélogrammes du module Forecast).
    tryCatch(
      shiny::outputOptions(output, "aed_library", suspendWhenHidden = FALSE),
      error = function(e) NULL
    )


    # ── Outputs ────────────────────────────────────────────────────────────
    output$exec_status <- shiny::renderUI(exec_msg())

    output$console_output <- shiny::renderPrint({
      r <- last_result()
      if (!is.null(r) && nchar(r) > 0) cat(r) else cat("")
    })

    output$plot_output <- shiny::renderPlot({
      p <- last_plot()
      if (!is.null(p)) {
        if (inherits(p, "gg") || inherits(p, "ggplot")) {
          print(p)
        }
      }
    })

    output$table_output <- DT::renderDT({
      tbl <- last_table()
      shiny::req(tbl)
      DT::datatable(
        tbl,
        options = list(
          pageLength = 15,
          scrollX = TRUE,
          language = list(
            search = "Rechercher :",
            lengthMenu = "Afficher _MENU_ lignes",
            info = "_START_ à _END_ sur _TOTAL_ lignes",
            paginate = list(
              previous = "Précédent",
              `next` = "Suivant"
            )
          )
        ),
        class = "table-striped table-hover table-sm"
      )
    })

    # ── Infos sur les données ──────────────────────────────────────────────
    output$data_info <- shiny::renderPrint({
      d <- tryCatch(df(), error = function(e) NULL)
      if (is.null(d) || nrow(d) == 0) {
        cat("Aucune donnée chargée. Importez d'abord un fichier dans l'onglet Import.")
        return()
      }
      cat(sprintf("Dimensions : %d lignes x %d colonnes\n\n", nrow(d), ncol(d)))
      cat("Colonnes disponibles :\n")
      col_types <- sapply(d, function(x) class(x)[1])
      for (i in seq_along(col_types)) {
        cat(sprintf("  - %s (%s)\n", names(col_types)[i], col_types[i]))
      }
      cat("\nPackages pré-chargés : dplyr, tidyr, ggplot2, stringr,")
      cat("\n  forcats, lubridate, purrr, tibble, readr, scales")
      cat("\n\nVariable 'donnees' = votre jeu de données")
    })

    # ── Téléchargement du résultat ─────────────────────────────────────────
    output$btn_download_result <- shiny::downloadHandler(
      filename = function() {
        paste0("resultat_manipulation_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")
      },
      content = function(file) {
        tbl <- last_table()
        if (!is.null(tbl)) {
          readr::write_csv(tbl, file)
        } else {
          r <- exec_env$resultat
          if (is.data.frame(r)) {
            readr::write_csv(r, file)
          } else {
            writeLines(as.character(last_result()), file)
          }
        }
      }
    )

    invisible(NULL)
  })
}
