# =============================================================================
# R/v2/modules.R
# Barre latérale de la présentation v2 et modules qu'elle monte.
# =============================================================================

# Menu complet, dans l'ordre de la barre latérale actuelle (R/app_main_ui.R).
# Les modules non montés dans v2 y apparaissent grisés, sans lien.
#
# Visibilité par rôle — mêmes règles que .render_main_app() de l'original :
#   - `droit` : module(s) dont le rôle doit disposer pour voir l'élément
#     (par défaut l'identifiant de l'élément lui-même ; NULL = toujours
#     visible). Comme dans l'original, INLA et Décisionnel dépendent du droit
#     « carte interactive » ;
#   - `si` : le libellé du groupe n'apparaît que si le rôle dispose d'au moins
#     un de ces modules ; sans `si`, il apparaît dès qu'un élément du groupe
#     est visible.
.v2_menu <- list(
  list(groupe = "Général", items = list(
    list(id = "import",         libelle = "Import",    icone = "file-import", droit = NULL),
    list(id = "dashboard",      libelle = "Dashboard", icone = "gauge"),
    list(id = "manipulation_r", libelle = "Console R", icone = "code")
  )),
  list(groupe = "Analyses", items = list(
    list(id = "tendances",   libelle = "Tendances",               icone = "chart-line"),
    list(id = "stats",       libelle = "Statistiques",            icone = "chart-column"),
    list(id = "regression",  libelle = "Régression",              icone = "arrow-trend-up"),
    list(id = "tests",       libelle = "Tests",                  icone = "calculator"),
    list(id = "multivariee", libelle = "Multivariée",             icone = "diagram-project")
  )),
  list(groupe = "Cartographie", items = list(
    list(id = "carte_interactive", libelle = "Interactive",                  icone = "map-location-dot"),
    list(id = "carte_statique",    libelle = "Statique",                     icone = "map"),
    list(id = "hotspots",          libelle = "Hotspots",                     icone = "map-pin"),
    list(id = "carto_inla",        libelle = "Modélisation spatiale (INLA)", icone = "layer-group",
         droit = "carte_interactive"),
    list(id = "map_decisionnel",   libelle = "Décisionnel",                  icone = "route",
         droit = "carte_interactive")
  )),
  list(groupe = "IA & Prédictions", si = c("predictions", "agent_ia", "ml_predictions"), items = list(
    list(id = "agent_ia",        libelle = "Assistant Chat", icone = "robot"),
    list(id = "predictions",     libelle = "Prédictions",    icone = "wand-magic-sparkles"),
    list(id = "ml_predictions",  libelle = "ML Dynamique",   icone = "brain"),
    list(id = "risque",          libelle = "Risque",         icone = "shield-halved"),
    list(id = "anomalies",       libelle = "Anomalies",      icone = "bolt")
  )),
  list(groupe = "Avancé", si = c("survie", "cox", "climat", "simulation"), items = list(
    list(id = "survie",     libelle = "Survie",     icone = "heart-pulse"),
    list(id = "cox",        libelle = "Cox",        icone = "wave-square"),
    list(id = "climat",     libelle = "Climat",     icone = "temperature-half"),
    list(id = "simulation", libelle = "Simulation", icone = "flask")
  )),
  list(groupe = "Épidémiologie", si = c("epidemio", "forecast", "ts_forecast", "indicateurs_oms"), items = list(
    list(id = "epidemio",        libelle = "Rt",        icone = "virus"),
    list(id = "forecast",        libelle = "Forecast",  icone = "chart-area"),
    list(id = "ts_forecast",     libelle = "TS Forecast", icone = "clock-rotate-left"),
    list(id = "indicateurs_oms", libelle = "OMS",       icone = "globe")
  )),
  list(groupe = "Études", si = c("tes", "tes_kpis", "cas_temoin", "longitudinales", "transversales"), items = list(
    list(id = "tes",           libelle = "TES",           icone = "capsules"),
    list(id = "tes_kpis",      libelle = "KPIs Avancés",  icone = "list-check"),
    list(id = "cas_temoin",    libelle = "Cas-Témoin",    icone = "scale-balanced"),
    list(id = "longitudinales", libelle = "Longitudinales", icone = "timeline"),
    list(id = "transversales", libelle = "Transversales", icone = "table-cells")
  )),
  list(groupe = "Alertes", items = list(
    list(id = "alertes",       libelle = "Alertes",       icone = "triangle-exclamation"),
    list(id = "notifications", libelle = "Notifications", icone = "bell")
  )),
  list(groupe = "Données", items = list(
    list(id = "qualite",      libelle = "Qualité", icone = "check-double"),
    list(id = "audit",        libelle = "Audit",   icone = "clipboard-check"),
    list(id = "dhis2_export", libelle = "DHIS2",   icone = "file-export")
  )),
  list(groupe = "Administration", items = list(
    list(id = "rapports",       libelle = "Rapports",       icone = "file-lines"),
    list(id = "accessibilite",  libelle = "Accessibilité",  icone = "universal-access"),
    list(id = "admin",          libelle = "Admin",          icone = "gears")
  ))
)

# Modules montés dans la présentation v2. L'ordre fixe celui des onglets.
# `arguments` reproduit l'appel de R/app_modules.R : les serveurs de modules
# sont montés sans modification.
.v2_pilote <- list(
  list(
    id = "epidemio", interface = "mod_epidemio_ui", serveur = "mod_epidemio_server",
    titre = "Épidémiologie",
    description = paste(
      "Courbe épidémique, canal OMS, nombre de reproduction (Rt)",
      "et détection des alertes."
    ),
    arguments = function(df, con, rv_global) list(df = df, rv_global = rv_global)
  ),
  list(
    id = "tes", interface = "mod_tes_ui", serveur = "mod_tes_server",
    titre = "Études d'efficacité thérapeutique",
    description = paste(
      "Cohorte, suivi J0–J28, classification OMS",
      "et analyse du protocole (WHO/HTM/GMP/2009.3)."
    ),
    arguments = function(df, con, rv_global) list(df = df, con = con)
  ),
  list(
    id = "cas_temoin", interface = "mod_cas_temoin_ui", serveur = "mod_cas_temoin_server",
    titre = "Études cas-témoin",
    description = paste(
      "Odds ratio, modèle ajusté, forêt, courbe ROC",
      "et valeur E."
    ),
    arguments = function(df, con, rv_global) list(df = df, con = con)
  )
)
