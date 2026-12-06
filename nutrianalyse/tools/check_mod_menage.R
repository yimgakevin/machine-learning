# Vérifie le module Ménage & Protection en isolation avec des données synthétiques.
# Scénario A : sans plan de sondage ni stratification, tous les onglets et exports.
# Scénario B : grappes + strates + poids, stratification par milieu, tests et export.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_menage_ui("menage"))
ids <- c(
  # Sélecteurs de variables (19)
  "menage-hh_size_ui", "menage-hh_u5_ui", "menage-hh_5_17_ui", "menage-hh_adults_ui",
  "menage-hh_head_sex_ui", "menage-hh_head_age_ui", "menage-hh_education_ui",
  "menage-hh_income_ui", "menage-hh_income_src_ui", "menage-hh_expenditure_ui",
  "menage-hh_food_exp_ui", "menage-hh_livelihood_ui", "menage-hh_shelter_ui",
  "menage-hh_tenure_ui", "menage-hh_registration_ui", "menage-hh_documentation_ui",
  "menage-hh_incident_ui", "menage-hh_child_labor_ui", "menage-hh_marriage_ui",
  # Configuration et plan de sondage
  "menage-hh_strat_ui", "menage-hh_use_design", "menage-hh_cluster_ui",
  "menage-hh_strata_ui", "menage-hh_weights_ui", "menage-run_menage",
  "menage-menage_tabs",
  # Onglets standards
  "menage-hh_kpi", "menage-hh_composition_table", "menage-hh_income_plot",
  "menage-hh_livelihood_table", "menage-hh_shelter_table", "menage-hh_tenure_table",
  "menage-hh_protection_plot", "menage-hh_protection_table",
  # Onglets experts
  "menage-hh_expert_note", "menage-hh_expert_table", "menage-hh_expert_plot",
  "menage-hh_test_table", "menage-hh_quality_note", "menage-hh_quality_table",
  # Exports mutualisés
  "menage-hh_mask_small", "menage-hh_dl_csv", "menage-hh_dl_xlsx",
  "menage-hh_export_info"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_MENAGE_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_MENAGE_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(16)
n <- 40
cluster <- rep(1:10, each = 4)
d <- data.frame(
  taille_menage = sample(1:8, n, replace = TRUE),
  taille_menage_0_5 = sample(0:3, n, replace = TRUE),
  taille_menage_5_17 = sample(0:4, n, replace = TRUE),
  taille_menage_adultes = sample(1:5, n, replace = TRUE),
  chef_menage_sexe = sample(c("M", "F"), n, replace = TRUE),
  chef_menage_age = sample(20:75, n, replace = TRUE),
  education_cm = sample(c("Primaire", "Secondaire", "Supérieur"), n, replace = TRUE),
  revenus = sample(0:500, n, replace = TRUE),
  source_revenus = sample(c("Commerce", "Salariat", "Agriculture"), n, replace = TRUE),
  depenses = sample(50:400, n, replace = TRUE),
  depenses_alim = sample(20:200, n, replace = TRUE),
  moyens_subsistance = sample(c("Commerce", "Salariat", "Agriculture"), n, replace = TRUE),
  type_abri = sample(c("Maison", "Tente", "Abri précaire"), n, replace = TRUE),
  statut_propriete = sample(c("Propriétaire", "Locataire"), n, replace = TRUE),
  enregistrement = sample(c("oui", "non"), n, replace = TRUE),
  documentation = sample(c("oui", "non"), n, replace = TRUE),
  incident_protection = sample(c("oui", "non"), n, replace = TRUE),
  travail_enfant = sample(c("oui", "non"), n, replace = TRUE),
  mariage_precoce = sample(c("oui", "non"), n, replace = TRUE),
  cluster = cluster,
  strate = ifelse(cluster <= 5, "Nord", "Sud"),
  milieu = ifelse(cluster %% 2 == 0, "Urbain", "Rural"),
  poids_echantillon = round(stats::runif(n, 0.6, 1.8), 2),
  stringsAsFactors = FALSE
)

selecteurs <- c(
  hh_size = "taille_menage", hh_u5 = "taille_menage_0_5",
  hh_5_17 = "taille_menage_5_17", hh_adults = "taille_menage_adultes",
  hh_head_sex = "chef_menage_sexe", hh_head_age = "chef_menage_age",
  hh_education = "education_cm", hh_income = "revenus",
  hh_income_src = "source_revenus", hh_expenditure = "depenses",
  hh_food_exp = "depenses_alim", hh_livelihood = "moyens_subsistance",
  hh_shelter = "type_abri", hh_tenure = "statut_propriete",
  hh_registration = "enregistrement", hh_documentation = "documentation",
  hh_incident = "incident_protection", hh_child_labor = "travail_enfant",
  hh_marriage = "mariage_precoce"
)

ok <- tryCatch({
  # ── Scénario A : sans design ni stratification ────────────────────────────
  shiny::testServer(mod_menage_server, args = list(df_f = shiny::reactive(d)), {
    expect_out <- function(name, classes = NULL) {
      val <- output[[name]]
      if (is.null(val)) stop("Sortie vide : ", name)
      if (!is.null(classes) && !inherits(val, classes)) {
        stop("Classe inattendue pour ", name, " : ",
             paste(class(val), collapse = "/"))
      }
      invisible(val)
    }

    session$setInputs(!!!c(selecteurs, list(hh_strat = "", run_menage = 1)))
    session$flushReact()

    # Les 19 sélecteurs sont rendus avec leur identifiant namespacé.
    for (nm in names(selecteurs)) {
      txt <- ui_text(expect_out(paste0(nm, "_ui")))
      if (!grepl(paste0('id="', session$ns(nm), '"'), txt, fixed = TRUE))
        stop("Sélecteur non rendu : ", nm)
      if (!grepl("<select", txt, fixed = TRUE))
        stop("Sélecteur sans balise select : ", nm)
    }

    # Plan de sondage optionnel et stratification.
    for (nm in c("hh_cluster_ui", "hh_strata_ui", "hh_weights_ui", "hh_strat_ui")) {
      if (!nzchar(ui_text(expect_out(nm)))) stop("Contrôle vide : ", nm)
    }

    # Onglet Profil.
    kpi <- ui_text(expect_out("hh_kpi"))
    for (mot in c("Taille ménage", "Ménages dirigés par femme",
                  "Part dépenses alimentaires")) {
      if (!grepl(mot, kpi, fixed = TRUE)) stop("KPI absent : ", mot)
    }
    comp <- expect_out("hh_composition_table", "json")
    if (nrow(hh_profile_res()$composition) != 3)
      stop("Composition : ", nrow(hh_profile_res()$composition), " lignes")

    # Onglet Économie.
    expect_out("hh_income_plot")
    viv <- expect_out("hh_livelihood_table", "json")
    if (nrow(hh_econ_res()$results$livelihood) != 3)
      stop("Moyens de subsistance : ", nrow(hh_econ_res()$results$livelihood), " lignes")

    # Onglet Abri.
    abri <- expect_out("hh_shelter_table", "json")
    if (nrow(hh_shelter_res()$results$shelter_types) != 3)
      stop("Abris : ", nrow(hh_shelter_res()$results$shelter_types), " lignes")
    tenure <- expect_out("hh_tenure_table", "json")
    if (nrow(hh_shelter_res()$results$tenure_status) != 2)
      stop("Propriété : ", nrow(hh_shelter_res()$results$tenure_status), " lignes")

    # Onglet Protection.
    expect_out("hh_protection_plot")
    prot <- expect_out("hh_protection_table", "json")
    if (nrow(hh_prot_res()$summary) != 5)
      stop("Protection : ", nrow(hh_prot_res()$summary), " lignes")

    # Onglet Prévalences & IC : méthode Wilson, pas de test sans strate.
    note <- ui_text(expect_out("hh_expert_note"))
    if (!grepl("Wilson", note, fixed = TRUE)) stop("Méthode Wilson absente")
    if (!grepl("global", note, fixed = TRUE)) stop("Mention global absente")
    expert <- expect_out("hh_expert_table", "json")
    if (nrow(hh_expert()) != 7) stop("Prévalences : ", nrow(hh_expert()), " lignes")
    if (!all(c("Indicateur", "N", "Cas", "Prév. (%)", "IC bas (%)",
               "IC haut (%)", "Methode") %in% names(hh_expert())))
      stop("Colonnes de prévalence incomplètes")
    if (!all(hh_expert()$Methode == "Wilson")) stop("Méthode non Wilson en global")
    expect_out("hh_expert_plot")
    if (!is.null(hh_tests()))
      stop("Tests calculés sans stratification")

    # Onglet Qualité.
    if (!nzchar(ui_text(expect_out("hh_quality_note"))))
      stop("Note qualité vide")
    qual <- expect_out("hh_quality_table", "json")
    if (nrow(hh_quality()) != 14) stop("Qualité : ", nrow(hh_quality()), " lignes")

    # Export : info, CSV réel, Excel réel.
    info <- gsub("[[:space:]]+", " ", ui_text(expect_out("hh_export_info")))
    if (!grepl("8 tableau(x) prêt(s)", info, fixed = TRUE))
      stop("Info d'export incorrecte : ", info)
    if (!grepl("activée", info, fixed = TRUE))
      stop("Règle petits effectifs non signalée")

    p_csv <- expect_out("hh_dl_csv", "character")
    if (!file.exists(p_csv)) stop("Export CSV absent")
    csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
    if (nrow(csv) != 40) stop("Export CSV : ", nrow(csv), " lignes")
    if (!"Table" %in% names(csv)) stop("Colonne Table absente du CSV")
    attendus <- c("Composition", "Sources revenus", "Moyens subsistance", "Abris",
                  "Propriété", "Protection", "Prévalences IC", "Qualité")
    if (!all(attendus %in% csv$Table))
      stop("Tableaux manquants dans le CSV : ",
           paste(setdiff(attendus, csv$Table), collapse = ", "))

    p_xlsx <- expect_out("hh_dl_xlsx", "character")
    if (!file.exists(p_xlsx)) stop("Export Excel absent")
    feuilles <- readxl::excel_sheets(p_xlsx)
    if (length(feuilles) != 8) stop("Excel : ", length(feuilles), " feuilles")
    if (!"Composition" %in% feuilles) stop("Feuille Composition absente")

    cat("scénario A        : sans design | 19 sélecteurs | Wilson global\n")
    cat("profils           :", nrow(hh_profile_res()$composition), "catégories |",
        nrow(hh_prot_res()$summary), "indicateurs de protection\n")
    cat("prévalences       :", nrow(hh_expert()), "indicateurs | qualité :",
        nrow(hh_quality()), "variables\n")
    cat("exports           :", nrow(csv), "lignes CSV |",
        length(feuilles), "feuilles Excel\n")
  })

  # ── Scénario B : design de sondage + stratification ───────────────────────
  shiny::testServer(mod_menage_server, args = list(df_f = shiny::reactive(d)), {
    expect_out <- function(name, classes = NULL) {
      val <- output[[name]]
      if (is.null(val)) stop("Sortie vide : ", name)
      if (!is.null(classes) && !inherits(val, classes)) {
        stop("Classe inattendue pour ", name, " : ",
             paste(class(val), collapse = "/"))
      }
      invisible(val)
    }

    session$setInputs(
      !!!c(selecteurs, list(
        hh_strat = "milieu",
        hh_use_design = TRUE,
        hh_cluster = "cluster",
        hh_strata = "strate",
        hh_weights = "poids_echantillon",
        run_menage = 2
      ))
    )
    session$flushReact()

    if (!identical(hh_method(), "Design-based"))
      stop("Méthode design-based non activée : ", hh_method())
    note <- ui_text(expect_out("hh_expert_note"))
    if (!grepl("Design-based", note, fixed = TRUE))
      stop("Mention Design-based absente")
    if (!grepl("strate : milieu", note, fixed = TRUE))
      stop("Strate active absente de la note")

    expert <- expect_out("hh_expert_table", "json")
    if (!all(c("Groupe", "Strate") %in% names(hh_expert())))
      stop("Colonnes de strate absentes des prévalences")
    if (nrow(hh_expert()) != 14)
      stop("Prévalences par strate : ", nrow(hh_expert()), " lignes")
    if (any(!grepl("Design-based", hh_expert()$Methode)))
      stop("Prévalences non design-based")
    if (!all(c("Urbain", "Rural") %in% hh_expert()$Groupe))
      stop("Groupes de milieu absents")
    expect_out("hh_expert_plot")

    tests <- expect_out("hh_test_table", "json")
    if (nrow(hh_tests()) != 7) stop("Tests de strate : ", nrow(hh_tests()), " lignes")
    if (!all(c("Indicateur", "Test", "p", "V de Cramér", "N") %in% names(hh_tests())))
      stop("Colonnes de tests incomplètes")
    if (any(is.na(hh_tests()$N)) || any(hh_tests()$N != n))
      stop("Effectifs de tests incorrects")

    # Export avec règle petits effectifs désactivée : les tests sont inclus.
    session$setInputs(hh_mask_small = FALSE)
    session$flushReact()
    info <- gsub("[[:space:]]+", " ", ui_text(expect_out("hh_export_info")))
    if (!grepl("désactivée", info, fixed = TRUE))
      stop("Règle petits effectifs non désactivée")

    p_csv <- expect_out("hh_dl_csv", "character")
    if (!file.exists(p_csv)) stop("Export CSV stratifié absent")
    csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
    if (nrow(csv) != 54) stop("Export stratifié : ", nrow(csv), " lignes")
    if (!"Tests" %in% csv$Table) stop("Table des tests absente du CSV")
    if (!"Groupe" %in% names(csv)) stop("Colonne Groupe absente du CSV")
    if (!any(csv$Table == "Prévalences IC" & !is.na(csv$Groupe) &
             csv$Groupe %in% c("Urbain", "Rural")))
      stop("Prévalences par groupe absentes du CSV")

    cat("scénario B        : design-based | grappes, strates, poids\n")
    cat("strates           :", nrow(hh_expert()), "prévalences |",
        nrow(hh_tests()), "tests d'association\n")
    cat("export stratifié  :", nrow(csv), "lignes CSV | tests inclus\n")
  })

  TRUE
}, error = function(e) {
  cat("MOD_MENAGE_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_MENAGE_OK | 2 scénarios, 40 sorties\n") else quit(status = 1)
