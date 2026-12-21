# mod_aide.R
# Module Aide : bouton flottant → guide complet en fenêtre modale
# + tour guidé interactif (rintrojs).
# =============================================================================

# ── Catalogue des modules (table du guide) ──────────────────────────────────
.CATALOGUE_MODULES <- data.frame(
  Module = c("Dashboard", "Console R", "Tendances", "Statistiques",
             "Régression", "Tests", "Carte interactive", "Carte statique",
             "Hotspots", "Modélisation INLA", "Assistant IA", "Prédictions",
             "ML Dynamique", "Risque", "Anomalies", "Survie", "Cox",
             "Climat", "Simulation", "Épidémiologie (Rt)", "Forecast",
             "TS Forecast", "OMS", "TES", "KPIs Avancés", "Cas-Témoin",
             "Longitudinales", "Transversales", "Alertes", "Notifications",
             "Qualité", "Audit", "DHIS2", "Rapports", "Accessibilité", "Admin"),
  Role = c(
    "Vue d'ensemble : KPIs personnalisables, graphiques et tableau filtré",
    "Exécuter du R librement sur les données chargées (d_exp)",
    "Saisonnalité, moyenne mobile, comparaison inter-annuelle",
    "Distribution, boxplots, tableaux de synthèse",
    "Régressions linéaire/logistique avec métriques et calibration",
    "t-test, ANOVA, chi², Wilcoxon, Kruskal-Wallis, corrélations",
    "Carte Leaflet : points, choroplèthe pays, symboles proportionnels",
    "Choroplèthe statique (polygones GADM), export PNG 300 dpi",
    "Clusters spatiaux : DBSCAN, K-means, Moran local (LISA)",
    "SIR, BYM, CAR, Binomial, spatio-temporel, SPDE+INLA, 4 cartes de risque",
    "Agent IA (clé Gemini) interrogeant vos données",
    "Prévisions par modèles classiques (ARIMA, ETS...)",
    "ML dynamique : XGBoost/ranger sur vos variables",
    "Score de risque par district (pondérations réglables)",
    "Détection d'anomalies statistiques (IQR, z-score)",
    "Kaplan-Meier par strate",
    "Modèle de Cox à covariables",
    "Corrélations climat (pluie, température) × paludisme",
    "Impact simulé des interventions (MII, IRS, TPI)",
    "Rt, courbes épi, CUSUM, Farrington, alertes",
    "Prévision avec backtest et scénarios d'intervention",
    "Séries temporelles avancées (STL, ACF/PACF, 10 modèles)",
    "Indicateurs OMS : score GTS, cibles 2025/2030",
    "Saisie patients/visites d'essai, classification OMS, ETF",
    "KPIs d'essai : incidence, RRR, TCT, rétention, abandons",
    "Odds ratios, McNemar, régression logistique, ROC, E-value",
    "Incidence, rétention, biomarqueurs, modèles mixtes (LME)",
    "Prévalence, ratios, standardisation, Mantel-Haenszel",
    "Liste des alertes par niveau et district",
    "Canaux e-mail / SMS / webhook, seuils",
    "Complétude, cohérence, doublons du dataset",
    "Journal des actions utilisateurs",
    "Export SDMX-ADX / CSV / Parquet vers DHIS2",
    "Rapports Word/PDF/HTML paramétrables",
    "Taille de police, contraste, daltonisme",
    "Utilisateurs, rôles, sauvegarde"
  ),
  Donnees = c(
    "Toutes les tables", "Toutes les tables", "date + cas_confirmes",
    "≥ 1 variable numérique", "≥ 2 variables numériques",
    "≥ 1 variable (numérique ou binaire)", "latitude/longitude ou districts",
    "latitude/longitude ou districts", "latitude/longitude",
    "cas_confirmes par district", "Toutes les tables",
    "date + cas_confirmes", "≥ 1 cible + variables explicatives",
    "district + indicateurs", "date + ≥ 1 variable numérique",
    "date_inclusion + issue (visites)", "survie + covariables",
    "district + table climat", "district + indicateurs",
    "date + cas_confirmes + deces", "date + cas_confirmes",
    "date + ≥ 1 mesure", "indicateurs agrégés",
    "subject_id + bras + visites", "TES + suivi", "statut cas + exposition",
    "sujets + visites répétées", "statut cas + strates",
    "alertes (auto-générées)", "configuration", "dataset chargé",
    "actions journalisées", "indicateurs agrégés", "dataset + paramètres",
    "—", "—"
  ),
  stringsAsFactors = FALSE
)

#' UI du module Aide — bouton flottant discret (bas droite)
#' @param id Namespace Shiny
#' @export
mod_aide_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tags$div(
    class = "aide-float",
    shiny::actionButton(
      ns("btn_guide"), shiny::tagList(shiny::icon("circle-question"), " Aide"),
      class = "btn-primary btn-sm",
      style = "border-radius: 999px; box-shadow: 0 8px 20px rgba(8,127,116,.35);"
    )
  )
}

# ── Contenu du guide (réutilisé par la fenêtre modale) ──────────────────────
.guide_contenu <- function(ns) {
  shiny::tagList(
    shiny::h4("Démarrer en 5 minutes", style = "margin-top:0;"),
    shiny::tags$ol(
      shiny::tags$li("Connectez-vous (comptes de démonstration : ",
                     shiny::tags$code("admin / admin123"), ")."),
      shiny::tags$li(shiny::strong("Import"), " : glissez un CSV/Excel, puis ",
                     shiny::strong("« Analyser le fichier »"), " — l'onglet ",
                     shiny::strong("Compatibilité"), " liste les modules activés."),
      shiny::tags$li("Cliquez ", shiny::strong("« Valider l'import »"),
                     " (Simulation = test sans écriture)."),
      shiny::tags$li("Chaque module analytique a un bouton d'action ",
                     "(Analyser / Détecter / Prévision / Entraîner...).")
    ),
    shiny::h4("Quelles données pour quels modules ?"),
    shiny::p("Alias FR/EN/DHIS2 reconnus automatiquement ",
             "(CAS_POSITIFS → cas_confirmes, RDT → test_TDR...). ",
             "Sinon : onglet ", shiny::strong("Mapping manuel"), "."),
    shiny::h4("Catalogue des modules"),
    DT::DTOutput(ns("catalogue")),
    shiny::h4("FAQ"),
    shiny::tags$ul(
      shiny::tags$li(shiny::strong("Un graphique est vide ?"),
                     " Sélectionnez la variable puis cliquez le bouton d'action."),
      shiny::tags$li(shiny::strong("« Module indisponible » ?"),
                     " Colonnes requises manquantes — voir Compatibilité."),
      shiny::tags$li(shiny::strong("Gros volumes ?"),
                     " Affichage interactif limité aux 30 000 dernières observations.")
    )
  )
}

# =============================================================================
# SERVEUR
# =============================================================================
#' Serveur du module Aide
#' @param id Namespace
#' @export
mod_aide_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$catalogue <- DT::renderDT({
      DT::datatable(
        .CATALOGUE_MODULES,
        options = list(
          pageLength = 8, scrollX = TRUE,
          language = list(
            search = "Rechercher :", lengthMenu = "Afficher _MENU_ modules",
            info = "_START_ à _END_ sur _TOTAL_",
            paginate = list(previous = "Précédent", `next` = "Suivant")
          )
        ),
        rownames = FALSE, class = "table-striped table-hover table-sm"
      )
    })

    # ── Guide complet en fenêtre modale ───────────────────────────────────
    shiny::observeEvent(input$btn_guide, sans_erreur(function() {
      shiny::showModal(shiny::modalDialog(
        title = shiny::tagList(shiny::icon("book-open"), " Guide Utilisateur"),
        size = "xl", easyClose = TRUE, fade = TRUE,
        footer = shiny::tagList(
          shiny::actionButton(ns("btn_walkthrough"),
            shiny::tagList(shiny::icon("play-circle"), " Lancer le tour guidé"),
            class = "btn-success btn-sm"),
          shiny::modalButton("Fermer")
        ),
        .guide_contenu(ns),
        shiny::hr(),
        shiny::fluidRow(
          shiny::column(6,
            shiny::p(shiny::icon("cloud-arrow-up"), shiny::strong(" Formats : "),
                     "CSV · Excel · Stata · SPSS · SAS · Parquet · JSON · RDS"),
            shiny::p(shiny::icon("download"), shiny::strong(" Modèles standards : "),
                     "téléchargeables dans l'Import (OMS/DHIS2/PNLP)")
          ),
          shiny::column(6,
            shiny::p(shiny::icon("shield-heart"), shiny::strong(" OMS : "),
                     shiny::tags$a("Global Malaria Programme",
                                   href = "https://www.who.int/teams/global-malaria-programme",
                                   target = "_blank")),
            shiny::p(shiny::icon("headset"), shiny::strong(" Support : "),
                     shiny::tags$code("support@dsamid-malaria.org"))
          )
        )
      ))
    }, session, titre = "Affichage du guide impossible", contexte = "[AIDE] guide"))

    # ── Tour guidé interactif (rintrojs) ──────────────────────────────────
    tour_steps <- list(
      list(element = ".nav-sidebar .nav-link[data-value=import]",
           intro = "Import : chargez vos fichiers (CSV, Excel...) ou connectez une API (KoBo, ODK, DHIS2, REDCap). Le rapport de compatibilité liste les modules activés."),
      list(element = ".nav-sidebar .nav-link[data-value=dashboard]",
           intro = "Dashboard : vue d'ensemble Power BI avec KPIs personnalisables."),
      list(element = ".nav-sidebar .nav-link[data-value=manipulation_r]",
           intro = "Console R : exécutez du R librement sur les données (d_exp)."),
      list(element = ".nav-sidebar .nav-link[data-value=tendances]",
           intro = "Analyses : tendances, statistiques, régression, tests statistiques."),
      list(element = ".nav-sidebar .nav-link[data-value=carte_interactive]",
           intro = "Cartographie : points, choroplèthe pays, symboles proportionnels, hotspots."),
      list(element = ".nav-sidebar .nav-link[data-value=carto_inla]",
           intro = "Modélisation spatiale INLA : SIR, BYM, CAR, binomial, spatio-temporel, SPDE — avec 4 cartes de risque."),
      list(element = ".nav-sidebar .nav-link[data-value=agent_ia]",
           intro = "IA & Prédictions : assistant IA, ML dynamique, risque, anomalies."),
      list(element = ".nav-sidebar .nav-link[data-value=epidemio]",
           intro = "Épidémiologie : Rt, courbes épi, CUSUM, Farrington, forecast."),
      list(element = ".nav-sidebar .nav-link[data-value=tes]",
           intro = "Études : essais thérapeutiques (TES), KPIs avancés, cas-témoins, cohortes."),
      list(element = ".nav-sidebar .nav-link[data-value=alertes]",
           intro = "Alertes & Notifications : seuils épidémiques et canaux (e-mail, SMS, webhook)."),
      list(element = ".nav-sidebar .nav-link[data-value=admin]",
           intro = "Admin : utilisateurs, rôles et sauvegarde. Bonne exploration !")
    )

    shiny::observeEvent(input$btn_walkthrough, sans_erreur(function() {
      shiny::removeModal()
      rintrojs::introjs(
        session,
        options = list(
          steps = tour_steps,
          nextLabel = "Suivant →", prevLabel = "← Précédent",
          skipLabel = "× Fermer", doneLabel = "Terminé ✓",
          showBullets = TRUE, showProgress = TRUE,
          overlayOpacity = 0.55
        )
      )
    }, session, titre = "Tour guidé impossible", contexte = "[AIDE] walkthrough"))
  })
}
