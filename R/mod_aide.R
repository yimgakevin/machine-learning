# =============================================================================
# R/mod_aide.R
# Guide contextuel interactif — rintrojs + modales Shiny
# Malaria AI Decision System
# =============================================================================

# Options globales introjs (partagées par tous les tours)
.INTROJS_OPTS <- list(
  nextLabel     = "Suivant &rarr;",
  prevLabel     = "&larr; Précédent",
  doneLabel     = "&#10003; Terminer",
  skipLabel     = "Passer",
  showBullets   = TRUE,
  showProgress  = TRUE,
  showStepNumbers = FALSE,
  scrollToElement = TRUE,
  exitOnOverlayClick = FALSE
)


# =============================================================================
# Définition des tours
# =============================================================================

#' Tour global — présentation de l'application
.tour_global <- function() {
  data.frame(
    element = c(
      NA,
      ".main-header",
      ".main-sidebar",
      ".content-wrapper",
      "#aide-fab"
    ),
    intro = c(
      paste0(
        "<h4 style='color:#2c3e50;'>&#127757; Malaria AI Decision System</h4>",
        "<p>Bienvenue dans votre système de surveillance épidémiologique du paludisme.</p>",
        "<p>Ce guide rapide vous présente les éléments clés de l'interface.</p>"
      ),
      paste0(
        "<strong>&#128197; Barre de navigation</strong><br><br>",
        "Le sélecteur de dates en haut filtre <em>tous les modules</em> simultanément. ",
        "Modifiez la période pour restreindre l'analyse à une fenêtre temporelle spécifique."
      ),
      paste0(
        "<strong>&#128203; Menu de navigation</strong><br><br>",
        "Les modules sont organisés en 5 groupes :<br>",
        "• <strong>Épidémiologie</strong> — tendances, statistiques, tests<br>",
        "• <strong>Cartographie</strong> — cartes interactives et hotspots<br>",
        "• <strong>IA & Prédictions</strong> — ML, risque, anomalies<br>",
        "• <strong>Analyses avancées</strong> — survie, Cox, simulation<br>",
        "• <strong>Administration</strong> — import, qualité, rapports"
      ),
      paste0(
        "<strong>&#128202; Zone de travail</strong><br><br>",
        "Chaque module affiche ses résultats ici. ",
        "Les graphiques Plotly sont interactifs : zoom, survol, export PNG. ",
        "Les tableaux DT sont triables et filtrables."
      ),
      paste0(
        "<strong>&#10067; Bouton d'aide</strong><br><br>",
        "Ce bouton flottant lance un tour guidé pour le module actif. ",
        "Cliquez sur n'importe quel module, puis relancez ce tour pour ",
        "obtenir une aide spécifique au contexte."
      )
    ),
    position = c("auto", "bottom", "right", "left", "left"),
    stringsAsFactors = FALSE
  )
}

#' Tour — module Prédictions ML
.tour_predictions <- function(ns_prefix = "auth-predictions") {
  data.frame(
    element = c(
      NA,
      paste0("#", ns_prefix, "-modele"),
      paste0("#", ns_prefix, "-cible"),
      paste0("#", ns_prefix, "-train_pct"),
      paste0("#", ns_prefix, "-btn_train"),
      paste0("#", ns_prefix, "-ui_resultats")
    ),
    intro = c(
      paste0(
        "<h4>&#129504; Module Prédictions ML</h4>",
        "<p>Ce module entraîne des modèles de machine learning sur vos données ",
        "et génère des prévisions pour les semaines à venir.</p>",
        "<p><em>Assurez-vous d'avoir importé des données avant de lancer.</em></p>"
      ),
      paste0(
        "<strong>Choix du modèle</strong><br><br>",
        "<strong>Random Forest</strong> : robuste, peu de paramètres, recommandé pour débuter.<br><br>",
        "<strong>XGBoost</strong> : plus performant sur des patterns complexes, ",
        "mais peut surajuster sur de petits jeux de données."
      ),
      paste0(
        "<strong>Variable cible</strong><br><br>",
        "Choisissez ce que vous voulez prédire :<br>",
        "• <strong>Cas confirmés</strong> : volume épidémique global<br>",
        "• <strong>TPR</strong> : intensité de transmission<br>",
        "• <strong>Décès</strong> : mortalité (données souvent rares)<br>",
        "• <strong>Hospitalisations</strong> : charge sanitaire"
      ),
      paste0(
        "<strong>Partition entraînement/test</strong><br><br>",
        "Le split est <em>temporel</em> : les données les plus récentes ",
        "servent de test. C'est la bonne pratique pour les séries temporelles.<br><br>",
        "80% est un bon point de départ. Réduisez si vous avez peu de données."
      ),
      paste0(
        "<strong>Entraîner le modèle</strong><br><br>",
        "Cliquez ici pour lancer l'entraînement. ",
        "Un spinner apparaît sur les graphiques pendant le calcul.<br><br>",
        "Minimum requis : <strong>30 lignes</strong> de données agrégées par date."
      ),
      paste0(
        "<strong>Résultats</strong><br><br>",
        "Trois métriques s'affichent :<br>",
        "• <strong>RMSE</strong> : erreur en unités de la variable cible<br>",
        "• <strong>MAE</strong> : erreur absolue moyenne<br>",
        "• <strong>R²</strong> : proportion de variance expliquée (objectif > 0.7)<br><br>",
        "Le graphique du bas montre les prévisions pour les semaines à venir."
      )
    ),
    position = c("auto", "right", "right", "right", "bottom", "top"),
    stringsAsFactors = FALSE
  )
}

#' Tour — module Score de Risque
.tour_risque <- function(ns_prefix = "auth-risque") {
  data.frame(
    element = c(
      NA,
      paste0("#", ns_prefix, "-poids_tpr"),
      paste0("#", ns_prefix, "-poids_mortalite"),
      paste0("#", ns_prefix, "-btn_calculer"),
      paste0("#", ns_prefix, "-carte_risque"),
      paste0("#", ns_prefix, "-table_risque")
    ),
    intro = c(
      paste0(
        "<h4>&#9888;&#65039; Score de Risque Épidémiologique</h4>",
        "<p>Ce module calcule un score composite de 0 à 100% pour chaque district, ",
        "en combinant plusieurs indicateurs OMS avec des poids personnalisables.</p>"
      ),
      paste0(
        "<strong>Poids du TPR</strong><br><br>",
        "Le Taux de Positivité est l'indicateur OMS prioritaire. ",
        "Seuil critique : <strong>&gt; 50%</strong>.<br><br>",
        "Normalisé sur 0.5 (50% TPR = score TPR = 1.0). ",
        "Recommandation : donner un poids élevé (30-40%)."
      ),
      paste0(
        "<strong>Poids de la mortalité (CFR)</strong><br><br>",
        "La Létalité (Case Fatality Rate) est normalisée sur 5%. ",
        "Un CFR &gt; 5% est considéré critique.<br><br>",
        "Les poids sont auto-normalisés : leur somme n'a pas besoin d'être 100."
      ),
      paste0(
        "<strong>Calculer</strong><br><br>",
        "Lance le calcul du score pour tous les districts disponibles. ",
        "Le résultat est immédiat — pas d'entraînement ML requis."
      ),
      paste0(
        "<strong>Carte des risques</strong><br><br>",
        "Chaque cercle représente un district. ",
        "La taille est proportionnelle au score, la couleur indique le niveau :<br>",
        "&#128994; Faible | &#128993; Modéré | &#128992; Élevé | &#128308; Critique"
      ),
      paste0(
        "<strong>Tableau des districts</strong><br><br>",
        "Les 20 districts les plus à risque, triés par score décroissant. ",
        "La couleur de fond indique le niveau d'urgence. ",
        "Exportable en CSV via le bouton en bas du tableau."
      )
    ),
    position = c("auto", "right", "right", "bottom", "left", "top"),
    stringsAsFactors = FALSE
  )
}

#' Tour — module Détection d'Anomalies
.tour_anomalies <- function(ns_prefix = "auth-anomalies") {
  data.frame(
    element = c(
      NA,
      paste0("#", ns_prefix, "-methode"),
      paste0("#", ns_prefix, "-seuil"),
      paste0("#", ns_prefix, "-var_analyse"),
      paste0("#", ns_prefix, "-btn_detect"),
      paste0("#", ns_prefix, "-plot_anomalies")
    ),
    intro = c(
      paste0(
        "<h4>&#128270; Détection d'Anomalies</h4>",
        "<p>Identifie automatiquement les dates où les indicateurs épidémiologiques ",
        "s'écartent de façon inhabituelle de leur comportement normal.</p>"
      ),
      paste0(
        "<strong>Méthode de détection</strong><br><br>",
        "<strong>IQR</strong> : robuste aux valeurs extrêmes, recommandé en première analyse.<br>",
        "<strong>Z-Score</strong> : suppose une distribution normale.<br>",
        "<strong>LOF</strong> : Local Outlier Factor — détecte les anomalies locales ",
        "même dans des séries non-stationnaires. Plus lent.<br>",
        "<strong>Moyenne mobile</strong> : adapté aux séries avec tendance."
      ),
      paste0(
        "<strong>Seuil de détection</strong><br><br>",
        "Contrôle la sensibilité :<br>",
        "• <strong>Seuil bas (1.5-2)</strong> : détecte plus d'anomalies, risque de faux positifs<br>",
        "• <strong>Seuil haut (3-4)</strong> : seules les anomalies très marquées sont signalées<br><br>",
        "Commencez à 3 (valeur standard), ajustez selon les résultats."
      ),
      paste0(
        "<strong>Variable à analyser</strong><br><br>",
        "• <strong>Cas confirmés</strong> : pics épidémiques ou sous-notification<br>",
        "• <strong>TPR</strong> : anomalies de dépistage<br>",
        "• <strong>Décès</strong> : épisodes de surmortalité (données rares)"
      ),
      paste0(
        "<strong>Détecter</strong><br><br>",
        "Lance l'algorithme sur la série temporelle agrégée (somme nationale quotidienne). ",
        "Les anomalies sont marquées en rouge sur le graphique."
      ),
      paste0(
        "<strong>Graphique résultat</strong><br><br>",
        "La ligne bleue = série temporelle normale. ",
        "Les <span style='color:#c0392b;'>&#10005; rouges</span> = anomalies détectées.<br><br>",
        "Survolez un point pour voir sa date et sa valeur exacte. ",
        "Zoomez avec la souris pour inspecter une période précise."
      )
    ),
    position = c("auto", "right", "right", "right", "bottom", "top"),
    stringsAsFactors = FALSE
  )
}

#' Tour — module Survie
.tour_survie <- function(ns_prefix = "auth-survie") {
  data.frame(
    element = c(
      NA,
      paste0("#", ns_prefix, "-var_strata"),
      paste0("#", ns_prefix, "-btn_analyser"),
      paste0("#", ns_prefix, "-plot_km"),
      paste0("#", ns_prefix, "-stats_survie")
    ),
    intro = c(
      paste0(
        "<h4>&#128200; Analyse de Survie Kaplan-Meier</h4>",
        "<p>Modélise le <em>temps jusqu'au premier décès</em> par district.",
        " L'unité d'analyse est le district, pas le patient individuel.</p>"
      ),
      paste0(
        "<strong>Variable de stratification</strong><br><br>",
        "Comparer les courbes de survie entre groupes (sexe, âge, district) ",
        "permet d'identifier les populations les plus vulnérables.<br><br>",
        "Choisissez <strong>Aucune</strong> pour une courbe globale d'abord."
      ),
      paste0(
        "<strong>Lancer l'analyse</strong><br><br>",
        "Calcule les courbes Kaplan-Meier et le test du log-rank si vous ",
        "avez sélectionné une stratification."
      ),
      paste0(
        "<strong>Courbe Kaplan-Meier</strong><br><br>",
        "L'axe Y = probabilité qu'un district reste sans décès. ",
        "L'axe X = jours depuis la première observation du district.<br><br>",
        "La zone grise = intervalle de confiance à 95%. ",
        "Une chute verticale = apparition soudaine de décès dans plusieurs districts."
      ),
      paste0(
        "<strong>Statistiques</strong><br><br>",
        "Le test du log-rank teste si les courbes entre groupes sont significativement ",
        "différentes. <strong>p &lt; 0.05</strong> = différence significative.<br><br>",
        "<em>Interprétez avec prudence : il s'agit de données agrégées, ",
        "pas de patients individuels.</em>"
      )
    ),
    position = c("auto", "right", "bottom", "top", "top"),
    stringsAsFactors = FALSE
  )
}

#' Index de tous les tours disponibles (pour le menu)
.TOURS_INDEX <- list(
  list(key = "global",      label = "Vue générale de l'app",      icone = "home",                couleur = "secondary"),
  list(key = "predictions", label = "Prédictions ML",             icone = "brain",               couleur = "info"),
  list(key = "risque",      label = "Score de risque",            icone = "exclamation-triangle", couleur = "danger"),
  list(key = "anomalies",   label = "Détection d'anomalies",      icone = "search",              couleur = "warning"),
  list(key = "survie",      label = "Analyse de survie (KM)",     icone = "chart-area",          couleur = "primary")
)


# =============================================================================
# UI
# =============================================================================

#' UI du module aide — bouton flottant
#' @param id Namespace
#' @export
mod_aide_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    # Bouton "?" flottant bas-droite
    shiny::tags$div(
      id    = "aide-fab",
      style = paste(
        "position:fixed; bottom:24px; right:24px; z-index:9990;",
        "width:52px; height:52px; border-radius:50%;",
        "background:#2c3e50; color:#fff;",
        "display:flex; align-items:center; justify-content:center;",
        "cursor:pointer; box-shadow:0 4px 14px rgba(0,0,0,.35);",
        "font-size:22px;"
      ),
      shiny::icon("question"),
      onclick = sprintf("Shiny.setInputValue('%s', Math.random(), {priority:'event'})",
                        ns("open_menu"))
    )
  )
}


# =============================================================================
# Server
# =============================================================================

#' Serveur du module aide
#' @param id Namespace
#' @export
mod_aide_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Menu de sélection du tour ─────────────────────────────────────────
    shiny::observeEvent(input$open_menu, {
      shiny::showModal(shiny::modalDialog(
        title     = shiny::tagList(shiny::icon("map-signs"), " Choisissez un guide"),
        size      = "m",
        easyClose = TRUE,
        footer    = shiny::modalButton(shiny::tagList(shiny::icon("times"), " Fermer")),

        shiny::p(class = "text-muted mb-3",
          "Sélectionnez un module. Un tour interactif surlignera les éléments clés."
        ),

        lapply(.TOURS_INDEX, function(t) {
          shiny::div(
            class = "mb-2",
            shiny::actionButton(
              inputId = ns(paste0("start_", t$key)),
              label   = shiny::tagList(shiny::icon(t$icone), " ", t$label),
              class   = paste0("btn btn-outline-", t$couleur, " btn-block"),
              style   = "text-align:left; font-size:14px;"
            )
          )
        })
      ))
    })

    # ── Démarrer chaque tour ──────────────────────────────────────────────
    .start_tour <- function(steps_df) {
      shiny::removeModal()
      opts        <- .INTROJS_OPTS
      opts$steps  <- steps_df
      rintrojs::introjs(session, options = opts)
    }

    shiny::observeEvent(input$start_global,      .start_tour(.tour_global()))
    shiny::observeEvent(input$start_predictions, .start_tour(.tour_predictions()))
    shiny::observeEvent(input$start_risque,      .start_tour(.tour_risque()))
    shiny::observeEvent(input$start_anomalies,   .start_tour(.tour_anomalies()))
    shiny::observeEvent(input$start_survie,      .start_tour(.tour_survie()))
  })
}
