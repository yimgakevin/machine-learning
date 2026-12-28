# =============================================================================
# R/mod_carto_inla.R
# Sous-module : MODÉLISATION SPATIALE & SPATIO-TEMPORELLE (R-INLA)
# Intégré au module Cartographie — n'affecte pas les fonctionnalités
# existantes (points, choroplèthe, hotspots).
#
# Analyses : SIR descriptif · Poisson BYM · Poisson CAR (Besag) ·
# Poisson IID · Binomial spatial · Spatio-temporel (BYM + AR1) ·
# SPDE + INLA (modélisation continue, mesh paramétrable, prédictions grille)
#
# Sorties : coefficients, effets fixes/spatiaux, RR avec IC crédibles,
# P(RR>1|données), WAIC, DIC, 4 cartes (risque observé / estimé /
# incertitude / excès de risque).
# =============================================================================

# ── UI ────────────────────────────────────────────────────────────────────────
#' @export
mod_carto_inla_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      # ── Colonne de configuration ──
      shiny::column(4,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("brain"), " Modélisation spatiale (INLA)"),
          status = "primary", solidHeader = TRUE, width = 12,

          shinyWidgets::pickerInput(
            ns("type_analyse"), "Type d'analyse",
            choices = c(
              "SIR — Standardized Incidence Ratio (descriptif)" = "sir",
              "Poisson spatial — BYM"                = "poisson_bym",
              "Poisson spatial — CAR (Besag)"        = "poisson_car",
              "Poisson spatial — IID (référence)"    = "poisson_iid",
              "Binomial spatial — BYM"               = "binom_bym",
              "Spatio-temporel — BYM + AR1"          = "spatiotemporel"
            ),
            selected = "poisson_bym"
          ),
          shiny::numericInput(ns("k_voisins"), "Nombre de voisins (graphe kNN)",
                              min = 2, max = 8, value = 3),
          shiny::hr(),

          # ── Section SPDE avancé ──
          shiny::h5(shiny::icon("layer-group"), " SPDE — modélisation continue"),
          shiny::sliderInput(ns("spde_max_edge"), "max.edge (maille max)",
                             min = 0.5, max = 8, value = 2.5, step = 0.5),
          shiny::sliderInput(ns("spde_offset"), "offset (extension du domaine)",
                             min = 0.5, max = 8, value = 2, step = 0.5),
          shiny::sliderInput(ns("spde_cutoff"), "cutoff (min. distance entre nœuds)",
                             min = 0.05, max = 3, value = 0.5, step = 0.05),
          shiny::fluidRow(
            shiny::column(6, shiny::actionButton(ns("btn_mesh"),
              "Construire le mesh", class = "btn-info btn-block", icon = shiny::icon("border-all"))),
            shiny::column(6, shiny::actionButton(ns("btn_run"), "Lancer le modèle",
              class = "btn-success btn-block", icon = shiny::icon("play")))
          ),
          shiny::hr(),
          shiny::uiOutput(ns("inla_status")),
          shiny::hr(),
          shiny::downloadButton(ns("dl_rr_csv"),
            shiny::tagList(shiny::icon("file-csv"), " Exporter le tableau RR (CSV)"),
            class = "btn-secondary btn-sm btn-block")
        )
      ),

      # ── Colonne mesh / données ──
      shiny::column(8,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("border-all"), " Mesh & domaine"),
          status = "secondary", solidHeader = TRUE, width = 12,
          shiny::plotOutput(ns("plot_mesh"), height = "420px"),
          shiny::uiOutput(ns("mesh_info"))
        )
      )
    ),

    # ── Sorties statistiques ──
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("file-lines"), " Résultats statistiques du modèle"),
          status = "success", solidHeader = TRUE, width = 12,
          shiny::verbatimTextOutput(ns("inla_summary"))
        )
      ),
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " RR par district (IC crédibles 95 %)"),
          status = "info", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_rr"))
        )
      )
    ),

    # ── 4 cartes ──
    shiny::fluidRow(
      shiny::column(6, bs4Dash::bs4Card(
        title = "Carte 1 — Risque observé (SIR)", status = "primary",
        solidHeader = TRUE, width = 12,
        shiny::plotOutput(ns("carte_obs"), height = "380px"))),
      shiny::column(6, bs4Dash::bs4Card(
        title = "Carte 2 — Risque estimé (RR posterior mean)", status = "primary",
        solidHeader = TRUE, width = 12,
        shiny::plotOutput(ns("carte_rr"), height = "380px")))
    ),
    shiny::fluidRow(
      shiny::column(6, bs4Dash::bs4Card(
        title = "Carte 3 — Incertitude (écart-type posterior)", status = "warning",
        solidHeader = TRUE, width = 12,
        shiny::plotOutput(ns("carte_sd"), height = "380px"))),
      shiny::column(6, bs4Dash::bs4Card(
        title = "Carte 4 — P(RR > 1 | données) — excès de risque", status = "danger",
        solidHeader = TRUE, width = 12,
        shiny::plotOutput(ns("carte_prob"), height = "380px")))
    ),

    # ── SPDE : prédictions continues sur grille ──
    shiny::fluidRow(
      shiny::column(6, bs4Dash::bs4Card(
        title = "SPDE — Prédictions sur grille (RR estimé)", status = "primary",
        solidHeader = TRUE, width = 12,
        shiny::plotOutput(ns("spde_pred"), height = "420px"))),
      shiny::column(6, bs4Dash::bs4Card(
        title = "SPDE — Incertitude sur grille", status = "warning",
        solidHeader = TRUE, width = 12,
        shiny::plotOutput(ns("spde_sd"), height = "420px")))
    )
  )
}

# =============================================================================
# SERVEUR
# =============================================================================

#' @export
mod_carto_inla_server <- function(id, df, con = NULL, rv_global = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    inla_dispo <- shiny::reactive({
      requireNamespace("INLA", quietly = TRUE)
    })

    output$inla_status <- shiny::renderUI({
      if (!inla_dispo()) {
        return(shiny::div(class = "alert alert-danger",
          shiny::icon("triangle-exclamation"),
          "Le package INLA n'est pas installé. Installez-le avec : ",
          shiny::tags$code("install.packages('INLA', repos = c(getOption('repos'), INLA='https://inla.r-inla-download.org/R/stable'))")
        ))
      }
      prereq <- prerequis_manquants()
      if (!is.null(prereq)) {
        return(shiny::div(class = "alert alert-warning",
          shiny::icon("triangle-exclamation"), " ", prereq))
      }
      r <- res_inla()
      if (is.null(r)) {
        return(shiny::div(class = "alert alert-info", shiny::icon("info-circle"),
          "Configurez puis lancez le modèle. Les 4 cartes et le tableau RR ",
          "se mettront à jour automatiquement."))
      }
      shiny::div(class = "alert alert-success", shiny::icon("check-circle"),
        "Modèle exécuté — ", r$n_data, " unités spatiales, ",
        "temps de calcul : ", round(r$duree, 1), " s.")
    })

    # ── Préparation des données spatiales ──────────────────────────────────
    # Retourne un tibble vide si les colonnes indispensables manquent (le
    # message explicite est porté par prerequis_manquants()). Aucune
    # exposition, aucun attendu E ni SIR n'est inventé.
    donnees_spatiales <- shiny::reactive({
      d <- df()
      if (!is.data.frame(d) || nrow(d) == 0) return(tibble::tibble())
      if (!all(c("district_id", "cas_confirmes", "latitude", "longitude") %in% names(d)))
        return(tibble::tibble())

      d$.district_nom <- if ("district_nom" %in% names(d))
        as.character(d$district_nom) else as.character(d$district_id)
      d$.lat <- suppressWarnings(as.numeric(d$latitude))
      d$.lon <- suppressWarnings(as.numeric(d$longitude))
      d$.O   <- suppressWarnings(as.numeric(d$cas_confirmes))
      d$.pop <- if ("population_totale" %in% names(d))
        suppressWarnings(as.numeric(d$population_totale)) else rep(NA_real_, nrow(d))
      d$.tests <- if ("cas_testes" %in% names(d))
        suppressWarnings(as.numeric(d$cas_testes)) else rep(NA_real_, nrow(d))

      agg <- d |>
        dplyr::group_by(district_id) |>
        dplyr::summarise(
          district_nom = {
            nm <- .district_nom[!is.na(.district_nom) & nzchar(trimws(.district_nom))]
            if (length(nm)) nm[1] else as.character(dplyr::first(district_id))
          },
          latitude   = if (all(is.na(.lat))) NA_real_ else mean(.lat, na.rm = TRUE),
          longitude  = if (all(is.na(.lon))) NA_real_ else mean(.lon, na.rm = TRUE),
          O          = if (all(is.na(.O))) NA_real_ else sum(.O, na.rm = TRUE),
          N          = if (all(is.na(.tests))) NA_real_ else sum(.tests, na.rm = TRUE),
          population = if (all(is.na(.pop))) NA_real_ else sum(.pop, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::filter(!is.na(latitude), !is.na(longitude), !is.na(O))

      # Standardisation : risque de référence = taux global observé / population
      # observée. Sans population renseignée, E et SIR restent NA (jamais
      # remplacés par mean(O) ou 0.5).
      agg$E   <- NA_real_
      agg$SIR <- NA_real_
      if (nrow(agg) > 0) {
        pop_tot <- sum(agg$population, na.rm = TRUE)
        o_tot   <- sum(agg$O, na.rm = TRUE)
        if (is.finite(pop_tot) && pop_tot > 0 && is.finite(o_tot) && o_tot > 0) {
          taux_global <- o_tot / pop_tot
          ok_e <- !is.na(agg$population) & agg$population > 0
          agg$E[ok_e] <- agg$population[ok_e] * taux_global
          agg$SIR <- ifelse(!is.na(agg$E) & agg$E > 0, agg$O / agg$E, NA_real_)
        }
      }
      agg
    })

    # ── Prérequis explicites par type d'analyse ────────────────────────────
    prerequis_manquants <- shiny::reactive({
      d <- df()
      if (!is.data.frame(d) || nrow(d) == 0) return("Aucune donnée chargée.")
      if (!all(c("district_id", "cas_confirmes") %in% names(d)))
        return("Colonnes requises manquantes : district_id, cas_confirmes.")
      if (!all(c("latitude", "longitude") %in% names(d)))
        return("Coordonnées géographiques requises absentes : latitude, longitude.")
      agg <- donnees_spatiales()
      if (nrow(agg) == 0)
        return("Aucun district avec latitude, longitude et cas_confirmes renseignés.")
      if (nrow(agg) < 3)
        return("Au moins 3 districts géolocalisés avec cas_confirmes renseignés sont nécessaires.")
      if (sum(agg$O, na.rm = TRUE) <= 0)
        return("Aucun cas confirmé (cas_confirmes = 0) : modélisation du risque impossible.")
      type <- input$type_analyse %||% "poisson_bym"
      if (type == "binom_bym") {
        if (!"cas_testes" %in% names(d))
          return("Modèle binomial : colonne cas_testes requise.")
        if (any(is.na(agg$N)))
          return("Modèle binomial : cas_testes doit être renseigné pour chaque district.")
        if (any(agg$N <= 0) || any(agg$N < agg$O))
          return("Modèle binomial : cas_testes doit être > 0 et >= cas_confirmes pour chaque district.")
      } else if (type == "spatiotemporel") {
        if (!"date" %in% names(d))
          return("Modèle spatio-temporel : colonne date requise.")
        if (!"population_totale" %in% names(d) || all(is.na(d$population_totale)))
          return("Modèle spatio-temporel : population_totale renseignée requise pour l'exposition attendue.")
      } else {
        if (!"population_totale" %in% names(d) ||
            any(is.na(agg$population)) || any(agg$population <= 0))
          return(paste0("Population requise (population_totale > 0) pour chaque district : ",
                        "SIR et exposition attendue E non calculables sans population."))
      }
      NULL
    })

    # ── Graphe de voisinage (kNN sur centroïdes) ────────────────────────────
    graphe_spatial <- shiny::reactive({
      agg <- donnees_spatiales()
      shiny::req(agg, nrow(agg) > 2, inla_dispo())
      coords <- as.matrix(agg[, c("longitude", "latitude")])
      k <- min(input$k_voisins %||% 3, nrow(agg) - 1)
      # Graphe kNN symétrique (requis par BYM/CAR : matrice de voisinage
      # symétrique) + export au format INLA via spdep::nb2INLA
      nb <- spdep::knn2nb(spdep::knearneigh(coords, k = k), sym = TRUE)
      f_graphe <- tempfile(fileext = ".graph")
      spdep::nb2INLA(f_graphe, nb)
      INLA::inla.read.graph(f_graphe)
    })

    # ── État ─────────────────────────────────────────────────────────────────
    res_inla     <- shiny::reactiveVal(NULL)
    mesh_obj     <- shiny::reactiveVal(NULL)
    spde_res     <- shiny::reactiveVal(NULL)
    grille_res   <- shiny::reactiveVal(NULL)
    inla_running <- shiny::reactiveVal(FALSE)
    spde_running <- shiny::reactiveVal(FALSE)

    # ── Lancement du modèle (spatial classique) — async worker ──────────────
    # Les fits INLA sont les plus lourds de l'application (minutes) : ils
    # tournent dans un worker future_promise, le websocket reste vivant.
    shiny::observeEvent(input$btn_run, sans_erreur(function() {
      if (!inla_dispo()) return()
      agg <- donnees_spatiales()
      msg <- prerequis_manquants()
      if (!is.null(msg)) {
        shinyWidgets::sendSweetAlert(session, title = "Prérequis manquants",
          text = msg, type = "warning")
        return()
      }
      if (isTRUE(inla_running())) return()

      graph <- graphe_spatial()
      t0 <- Sys.time()
      type <- input$type_analyse
      d_full <- df()

      inla_running(TRUE)
      future_promise_isole({
        res <- tryCatch({
          if (type == "sir") {
            list(sir_only = TRUE)
          } else if (type == "spatiotemporel") {
            # Format long : district × année
            d <- d_full
            if (!all(c("date", "cas_confirmes", "population_totale") %in% names(d))) {
              return(list(erreur = paste0(
                "Données requises manquantes : date, cas_confirmes, population_totale.")))
            }
            d$.date <- as.Date(d$date)
            d$.annee <- as.integer(format(d$.date, "%Y"))
            d$.O <- suppressWarnings(as.numeric(d$cas_confirmes))
            d$.pop <- suppressWarnings(as.numeric(d$population_totale))
            long <- d |>
              dplyr::filter(!is.na(.annee), !is.na(.O)) |>
              dplyr::group_by(district_id, annee) |>
              dplyr::summarise(
                O = sum(.O, na.rm = TRUE),
                # Population du district pour l'année (jamais la somme des
                # lignes ni une moyenne de cas)
                pop = {
                  p <- .pop[!is.na(.pop) & .pop > 0]
                  if (length(p)) max(p) else NA_real_
                },
                .groups = "drop"
              )
            long$district <- match(long$district_id, agg$district_id)
            long <- long[!is.na(long$district), ]
            if (nrow(long) == 0) {
              return(list(erreur = "Aucune observation district × année exploitable."))
            }
            if (any(is.na(long$pop)) || sum(long$pop) <= 0) {
              return(list(erreur = paste0(
                "Population renseignée (population_totale > 0) requise pour chaque ",
                "district et chaque année (exposition attendue).")))
            }
            if (sum(long$O) <= 0) {
              return(list(erreur = "Aucun cas confirmé : modèle spatio-temporel impossible."))
            }
            long$E <- long$pop * (sum(long$O) / sum(long$pop))
            form <- O ~ 1 +
              f(district, model = "bym", graph = graph) +
              f(annee, model = "ar1")
            INLA::inla(form, family = "poisson", data = long,
                       E = long$E,
                       control.predictor = list(compute = TRUE, link = 1),
                       control.compute = list(waic = TRUE, dic = TRUE),
                       verbose = FALSE)
          } else {
            fam  <- if (type == "binom_bym") "binomial" else "poisson"
            effet <- switch(sub("poisson_", "", type),
              "bym" = "bym", "car" = "besag", "iid" = "iid", "bym")
            if (fam == "binomial") {
              if ("N" %in% names(agg) && any(is.na(agg$N)))
                return(list(erreur = "Modèle binomial : cas_testes renseigné requis pour chaque district."))
              agg$pos <- agg$O
              agg$tot <- agg$N
              if (any(agg$tot <= 0) || any(agg$pos > agg$tot) || any(agg$pos < 0)) {
                # Aucun nombre d'essais n'est fabriqué (plus de pmax(N, pos+1))
                return(list(erreur = paste0(
                  "Modèle binomial : cas_testes doit être > 0 et >= cas_confirmes ",
                  "pour chaque district.")))
              }
              form <- cbind(pos, tot - pos) ~ 1 + f(district, model = effet, graph = graph)
              INLA::inla(form, family = "binomial", data = agg,
                         control.compute = list(waic = TRUE, dic = TRUE),
                         control.predictor = list(compute = TRUE))
            } else {
              if (any(is.na(agg$E)) || any(agg$E <= 0)) {
                return(list(erreur = paste0(
                  "Exposition attendue E non calculable : population_totale > 0 ",
                  "requise pour chaque district.")))
              }
              agg$district <- seq_len(nrow(agg))
              form <- O ~ 1 + f(district, model = effet, graph = graph)
              INLA::inla(form, family = "poisson", data = agg, E = agg$E,
                         control.compute = list(waic = TRUE, dic = TRUE),
                         control.predictor = list(compute = TRUE))
            }
          }
        }, error = function(e) list(erreur = conditionMessage(e)))

        if (!is.null(res$erreur)) return(res)

        # RR par district : exp de l'effet spatial (marginales fitted)
        if (is.null(res$sir_only) && !is.null(res$summary.fitted.values)) {
          fv <- res$summary.fitted.values
          agg$RR <- fv[seq_len(nrow(agg)), "mean"]
          agg$RR_inf <- fv[seq_len(nrow(agg)), "0.025quant"]
          agg$RR_sup <- fv[seq_len(nrow(agg)), "0.975quant"]
          # P(RR>1) à partir des marginales du prédicteur linéaire
          prob <- sapply(seq_len(nrow(agg)), function(i) {
            m <- res$marginals.fitted.values[[i]]
            if (is.null(m)) return(NA_real_)
            1 - INLA::inla.pmarginal(q = 0, marginal = m)
          })
          agg$prob_exces <- prob
          agg$sd_rr <- fv[seq_len(nrow(agg)), "sd"]
        }
        agg$SIR <- agg$O / agg$E

        list(
          model = res, type = type, agg = agg,
          n_data = nrow(agg),
          duree = as.numeric(difftime(Sys.time(), t0, units = "secs")),
          waic = if (!is.null(res$waic)) res$waic$waic else NA,
          dic  = if (!is.null(res$dic)) res$dic$dic else NA,
          popt = if (!is.null(res$waic)) res$waic$p.eff else NA
        )
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(r) {
            inla_running(FALSE)
            if (!is.null(r$erreur)) {
              shinyWidgets::sendSweetAlert(session, title = "Erreur INLA",
                text = r$erreur, type = "error")
              return()
            }
            # Publier pour le sous-module Decisionnel (overlay INLA sur la carte)
            rv_global$inla_results <- list(agg = r$agg, type = r$type,
                                           horodateur = Sys.time())
            res_inla(r)
          }),
          onRejected = promises_sans_risque(function(e) {
            inla_running(FALSE)
            shinyWidgets::sendSweetAlert(session, title = "Erreur INLA",
              text = conditionMessage(e), type = "error")
            logger::log_error("[INLA] worker : {conditionMessage(e)}")
          })
        )
    }, session, titre = "Modèle INLA impossible", contexte = "[INLA] modèle"))

    # ── Construction du mesh ────────────────────────────────────────────────
    shiny::observeEvent(input$btn_mesh, sans_erreur(function() {
      if (!inla_dispo()) return()
      agg <- donnees_spatiales()
      if (nrow(agg) < 3) {
        shinyWidgets::sendSweetAlert(session, title = "Mesh impossible",
          text = paste0("Au moins 3 districts géolocalisés avec latitude, longitude ",
                        "et cas_confirmes renseignés sont nécessaires."),
          type = "warning")
        return()
      }
      m <- tryCatch(
        fmesher::fm_mesh_2d(
          loc      = as.matrix(agg[, c("longitude", "latitude")]),
          max.edge = c(input$spde_max_edge, input$spde_max_edge * 2),
          offset   = input$spde_offset,
          cutoff   = input$spde_cutoff
        ),
        error = function(e) NULL
      )
      if (is.null(m)) {
        shinyWidgets::sendSweetAlert(session, title = "Mesh",
          text = "Paramètres du mesh invalides — ajustez max.edge/cutoff.",
          type = "warning")
        return()
      }
      mesh_obj(m)
    }, session, titre = "Construction du mesh impossible", contexte = "[INLA] mesh"))

    # ── SPDE : modèle continu + prédictions sur grille — async worker ──────
    shiny::observeEvent(list(input$btn_run, input$btn_mesh), sans_erreur(function() {
      if (!inla_dispo()) return()
      m <- mesh_obj()
      shiny::req(m)
      if (isTRUE(spde_running())) return()
      agg <- donnees_spatiales()
      if (nrow(agg) < 3 || any(is.na(agg$E)) || any(agg$E <= 0)) {
        shinyWidgets::sendSweetAlert(session, title = "SPDE impossible",
          text = paste0("Au moins 3 districts géolocalisés avec cas_confirmes renseignés ",
                        "et population_totale > 0 (exposition attendue E) sont requis."),
          type = "warning")
        return()
      }

      spde_running(TRUE)
      future_promise_isole({
        res <- tryCatch({
          spde <- INLA::inla.spde2.pcmatern(
            mesh = m, prior.range = c(2, 0.5), prior.sigma = c(1, 0.5))

          # ── inlabru : composants + likelihood (matrice de coordonnées
          #    comme variable unique — contourne le bug fm_crs d'inlabru 2.15
          #    avec la syntaxe 2 colonnes) ──
          agg$coords <- cbind(agg$longitude, agg$latitude)
          cmp <- ~ field(coords, model = spde) + intcpt(1)
          lik <- inlabru::bru_obs(formula = O ~ ., family = "poisson",
                                  E = agg$E, data = agg)
          fit <- inlabru::bru(cmp, lik, options = list(
            control.compute = list(waic = TRUE, dic = TRUE)))

          # ── Grille de prédiction (échelle log puis transformation) ──
          rng <- apply(as.matrix(agg[, c("longitude", "latitude")]), 2, range)
          gr <- expand.grid(
            longitude = seq(rng[1, 1], rng[2, 1], length.out = 40),
            latitude  = seq(rng[1, 2], rng[2, 2], length.out = 40))
          gr$coords <- cbind(gr$longitude, gr$latitude)
          pl <- predict(fit, gr, formula = ~ intcpt + field)  # log-RR
          gr$RR <- exp(pl$mean)
          gr$sd <- pl$sd
          gr$prob_exces <- 1 - stats::pnorm(0, mean = pl$mean, sd = pl$sd)
          list(fit = fit, grille = gr,
               waic = fit$waic$waic, dic = fit$dic$dic)
        }, error = function(e) list(erreur = conditionMessage(e)))
        res
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            spde_running(FALSE)
            if (!is.null(res$erreur)) {
              shinyWidgets::sendSweetAlert(session, title = "Erreur SPDE",
                text = res$erreur, type = "error")
              return()
            }
            spde_res(res)
            grille_res(res$grille)
          }),
          onRejected = promises_sans_risque(function(e) {
            spde_running(FALSE)
            shinyWidgets::sendSweetAlert(session, title = "Erreur SPDE",
              text = conditionMessage(e), type = "error")
            logger::log_error("[SPDE] worker : {conditionMessage(e)}")
          })
        )
    }, session, titre = "Modèle SPDE impossible", contexte = "[INLA] SPDE"))

    # ── Sorties ──────────────────────────────────────────────────────────────
    output$plot_mesh <- shiny::renderPlot({
      m <- mesh_obj()
      shiny::req(inla_dispo())
      agg <- donnees_spatiales()
      shiny::validate(shiny::need(
        nrow(agg) > 0,
        "Aucun district géolocalisé avec cas_confirmes renseigné."
      ))
      op <- graphics::par(mar = c(3, 3, 2, 1))
      on.exit(graphics::par(op), add = TRUE)
      if (!is.null(m)) {
        plot(m, main = sprintf("Mesh INLA — %d nœuds, %d triangles",
                               m$n, nrow(m$graph$tv)))
        graphics::points(agg$longitude, agg$latitude, pch = 16,
                         col = "#d7301f", cex = 1.1)
      } else {
        graphics::plot(agg$longitude, agg$latitude, pch = 16,
                       main = "Domaine spatial — cliquez « Construire le mesh »",
                       xlab = "Longitude", ylab = "Latitude",
                       col = "#087f74")
      }
    })

    output$mesh_info <- shiny::renderUI({
      m <- mesh_obj()
      if (is.null(m)) return(shiny::p("Mesh non construit — paramètres par défaut à ajuster."))
      shiny::div(class = "alert alert-success",
        sprintf("Mesh : %d nœuds — %d triangles — %d arêtes frontalières.",
                m$n, nrow(m$graph$tv), sum(m$graph$nnclk)))
    })

    output$dl_rr_csv <- shiny::downloadHandler(
      filename = function() sprintf("inla_rr_%s.csv", format(Sys.Date(), "%Y%m%d")),
      content = function(file) {
        r <- shiny::req(res_inla())
        utils::write.csv(r$agg, file, row.names = FALSE)
      })

    output$inla_summary <- shiny::renderPrint({
      r <- shiny::req(res_inla())
      if (!is.null(r$model$sir_only)) {
        cat("Analyse SIR descriptive — pas de modèle INLA requis.\n")
        cat("RR observés par district : voir Carte 1 et le tableau RR.\n")
        return()
      }
      m <- r$model
      cat("══ Modèle :", r$type, "══\n")
      cat("WAIC :", round(r$waic, 1), "   DIC :", round(r$dic, 1),
          "   p.eff :", round(r$popt, 2), "\n\n")
      if (!is.null(m$summary.fixed)) {
        cat("── Effets fixes ──\n"); print(m$summary.fixed)
      }
      if (!is.null(m$summary.hyperpar)) {
        cat("\n── Hyperparamètres ──\n"); print(m$summary.hyperpar)
      }
      if (!is.null(m$summary.random$district)) {
        cat("\n── Effet spatial (extrait, 10 premières unités) ──\n")
        print(head(m$summary.random$district, 10))
      }
    })

    output$table_rr <- DT::renderDT({
      r <- shiny::req(res_inla())
      agg <- r$agg
      DT::datatable(
        agg[, c("district_nom", "O", "E", "SIR",
                if ("RR" %in% names(agg)) c("RR", "RR_inf", "RR_sup",
                                            "prob_exces", "sd_rr") else NULL)],
        colnames = c("District", "Obs.", "Attendu", "SIR", "RR", "IC 2.5 %",
                     "IC 97.5 %", "P(RR>1)", "Écart-type")[1:ncol(agg[, c("district_nom", "O", "E", "SIR",
                if ("RR" %in% names(agg)) c("RR", "RR_inf", "RR_sup",
                                            "prob_exces", "sd_rr") else NULL)])],
        rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE),
        class = "table-striped table-hover table-sm"
      ) |>
        DT::formatRound(c("E", "SIR", if ("RR" %in% names(agg)) c("RR", "RR_inf", "RR_sup", "prob_exces", "sd_rr") else NULL), 3)
    })

    # ── 4 cartes (points = centroïdes de districts) ──────────────────────────
    carte_base <- function(agg, valeur, titre, legende, palette, inverse = FALSE) {
      ggplot2::ggplot(agg, ggplot2::aes(x = longitude, y = latitude)) +
        ggplot2::geom_point(ggplot2::aes(color = .data[[valeur]]), size = 5,
                            alpha = 0.9) +
        ggplot2::scale_color_gradient2(
          low = "#2166ac", mid = "#f7f7f7", high = "#b2182b",
          midpoint = stats::median(agg[[valeur]], na.rm = TRUE)) +
        ggplot2::labs(title = titre, color = legende, x = NULL, y = NULL) +
        ggplot2::theme_minimal(base_size = 11) +
        ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))
    }

    output$carte_obs <- shiny::renderPlot({
      r <- shiny::req(res_inla())
      shiny::req(r$agg)
      carte_base(r$agg, "SIR", "Risque observé (SIR = O/E)", "SIR")
    })

    output$carte_rr <- shiny::renderPlot({
      r <- shiny::req(res_inla())
      shiny::req(r$agg, "RR" %in% names(r$agg))
      carte_base(r$agg, "RR", "Risque estimé — RR posterior mean", "RR")
    })

    output$carte_sd <- shiny::renderPlot({
      r <- shiny::req(res_inla())
      shiny::req(r$agg, "sd_rr" %in% names(r$agg))
      carte_base(r$agg, "sd_rr", "Incertitude — écart-type posterior", "SD")
    })

    output$carte_prob <- shiny::renderPlot({
      r <- shiny::req(res_inla())
      shiny::req(r$agg, "prob_exces" %in% names(r$agg))
      agg <- r$agg
      ggplot2::ggplot(agg, ggplot2::aes(x = longitude, y = latitude)) +
        ggplot2::geom_point(ggplot2::aes(color = prob_exces), size = 5, alpha = 0.9) +
        ggplot2::scale_color_gradient(low = "#f7f7f7", high = "#b2182b",
                                      limits = c(0, 1), name = "P(RR>1)") +
        ggplot2::labs(title = "Probabilité posterior d'excès de risque",
                      x = NULL, y = NULL) +
        ggplot2::theme_minimal(base_size = 11) +
        ggplot2::theme(plot.title = ggplot2::element_text(face = "bold"))
    })

    # ── SPDE : cartes de prédiction sur grille ──────────────────────────────
    output$spde_pred <- shiny::renderPlot({
      g <- shiny::req(grille_res())
      ggplot2::ggplot(g, ggplot2::aes(x = longitude, y = latitude)) +
        ggplot2::geom_tile(ggplot2::aes(fill = RR), alpha = 0.85) +
        ggplot2::scale_fill_viridis_c(option = "magma", name = "RR") +
        ggplot2::labs(title = "Prédiction continue — RR sur grille INLA SPDE",
                      x = NULL, y = NULL) +
        ggplot2::theme_minimal(base_size = 11)
    })

    output$spde_sd <- shiny::renderPlot({
      g <- shiny::req(grille_res())
      ggplot2::ggplot(g, ggplot2::aes(x = longitude, y = latitude)) +
        ggplot2::geom_tile(ggplot2::aes(fill = sd), alpha = 0.85) +
        ggplot2::scale_fill_viridis_c(option = "cividis", name = "SD") +
        ggplot2::labs(title = "Incertitude de prédiction — écart-type posterior",
                      x = NULL, y = NULL) +
        ggplot2::theme_minimal(base_size = 11)
    })
  })
}
