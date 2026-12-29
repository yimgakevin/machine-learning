# =============================================================================
# R/profil_regional_fns.R
# Fonctions du profil de risque régional (choroplèthe Admin 1 + fiches).
# NA-safe : aucune valeur inventée ; colonne absente/vide -> NA (« N/D »).
# =============================================================================

.profil_env <- new.env(parent = emptyenv())

# --- Normalisation de texte (accents / casse / ponctuation) -----------------
profil_norm_texte <- function(x) {
  x <- as.character(x)
  y <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
  bad <- is.na(y) & !is.na(x)
  y[bad] <- x[bad]
  y <- tolower(y)
  y <- gsub("[^a-z0-9]+", " ", y)
  trimws(y)
}

# Variante pour les noms de régions : retire un préfixe administratif
# (« Région Nord », « Province de l'Est » -> « nord », « est »).
profil_norm_region <- function(x) {
  y <- profil_norm_texte(x)
  sub(paste0("^(region|regions|province|provinces|zone|zones|district|",
             "districts|departement|departements|circonscription)[ ]+",
             "(de la |de l |du |des |d |de )?"), "", y)
}

# --- Mélange de couleurs (p entre 0 et 1, vectorisé) ------------------------
profil_melanger <- function(col, cible, p) {
  p <- pmin(1, pmax(0, p))
  n <- max(length(col), length(cible), length(p))
  if (n > 1) {
    col <- rep_len(col, n); cible <- rep_len(cible, n); p <- rep_len(p, n)
    return(vapply(seq_len(n), function(i) {
      profil_melanger(col[i], cible[i], p[i])
    }, character(1)))
  }
  m1 <- grDevices::col2rgb(col)
  m2 <- grDevices::col2rgb(cible)
  v <- round(m1 * (1 - p) + m2 * p)
  grDevices::rgb(v[1, ], v[2, ], v[3, ], maxColorValue = 255)
}

# --- Palettes ---------------------------------------------------------------
profil_palettes <- function() {
  list(
    ylorrd = c("#fff4cc", "#fee08b", "#fdae61", "#f46d43", "#d7301f", "#9e1c10"),
    viridis = c("#440154", "#414487", "#2a788e", "#22a884", "#7ad151", "#fde725"),
    bleus = c("#f0f6fb", "#c6dbef", "#6baed6", "#2171b5", "#08306b"),
    spectral = c("#2b6cb0", "#4fa3c7", "#8fd0b8", "#f2e8a0", "#fdae61",
                 "#f46d43", "#c0392b")
  )
}

profil_palette_fun <- function(nom = "ylorrd") {
  pals <- profil_palettes()
  cols <- pals[[nom]]
  if (is.null(cols)) cols <- pals$ylorrd
  grDevices::colorRampPalette(cols)(256)
}

# --- Couleurs par catégorie d'indicateur (badges des fiches) ----------------
profil_couleur_categorie <- function(categorie) {
  map <- c(
    "Dépistage" = "#3b76b0",
    "Surveillance" = "#2f7d8c",
    "Clinique" = "#b84a3a",
    "Prévention" = "#2e8b57",
    "Démographie" = "#8a5fa8",
    "Suivi" = "#c07a2b",
    "Général" = "#5b7a8c",
    "Autres variables" = "#6b7b8c"
  )
  out <- unname(map[as.character(categorie)])
  out[is.na(out)] <- "#6b7b8c"
  out
}

# --- Formats d'affichage ----------------------------------------------------
profil_fmt <- function(v, type = "num") {
  if (length(v) == 0 || is.null(v)) return("N/D")
  v <- suppressWarnings(as.numeric(v[1]))
  if (is.na(v) || !is.finite(v)) return("N/D")
  if (identical(type, "pct")) {
    return(paste0(formatC(v, format = "f", digits = 1, decimal.mark = ","), " %"))
  }
  if (identical(type, "n")) {
    return(formatC(round(v), format = "d", big.mark = " "))
  }
  av <- abs(v)
  dig <- if (av >= 10) 1 else if (av >= 1) 2 else 3
  s <- formatC(v, format = "f", digits = dig, decimal.mark = ",")
  s <- sub(",?0+$", "", s)
  if (!nzchar(s)) s <- "0"
  s
}

profil_fmt_axe <- function(v, type = "num") {
  if (is.na(v) || !is.finite(v)) return("N/D")
  if (identical(type, "pct")) {
    return(paste0(formatC(v, format = "f", digits = if (abs(v - round(v)) < 0.05) 0 else 1,
                           decimal.mark = ","), " %"))
  }
  if (identical(type, "n")) return(formatC(round(v), format = "d", big.mark = " "))
  profil_fmt(v, "num")
}

profil_tronquer <- function(txt, max_chars = 32) {
  txt <- as.character(txt)
  if (length(txt) == 0 || is.na(txt[1])) return("")
  txt <- txt[1]
  if (nchar(txt, type = "chars") <= max_chars) return(txt)
  paste0(substr(txt, 1, max_chars - 1), "…")
}

# --- Pays : noms français pour les libellés --------------------------------
profil_pays_fr <- c(
  "Cameroon" = "Cameroun", "Chad" = "Tchad", "Nigeria" = "Nigéria",
  "Central African Republic" = "République centrafricaine",
  "Equatorial Guinea" = "Guinée équatoriale", "Gabon" = "Gabon",
  "Congo" = "Congo", "Republic of the Congo" = "Congo",
  "Democratic Republic of the Congo" = "RD Congo",
  "Angola" = "Angola", "Niger" = "Niger", "Benin" = "Bénin",
  "Togo" = "Togo", "Ghana" = "Ghana", "Ivory Coast" = "Côte d'Ivoire",
  "Côte d'Ivoire" = "Côte d'Ivoire", "Liberia" = "Libéria",
  "Sierra Leone" = "Sierra Leone", "Guinea" = "Guinée",
  "Burkina Faso" = "Burkina Faso", "Mali" = "Mali", "Senegal" = "Sénégal",
  "Sudan" = "Soudan", "South Sudan" = "Soudan du Sud",
  "Ethiopia" = "Éthiopie", "Uganda" = "Ouganda", "Kenya" = "Kenya",
  "Tanzania" = "Tanzanie", "Rwanda" = "Rwanda", "Burundi" = "Burundi",
  "Zambia" = "Zambie", "Zimbabwe" = "Zimbabwe",
  "Mozambique" = "Mozambique", "Malawi" = "Malawi",
  "Madagascar" = "Madagascar", "Somalia" = "Somalie",
  "Eritrea" = "Érythrée", "Djibouti" = "Djibouti",
  "Mauritania" = "Mauritanie", "Gambia" = "Gambie",
  "Guinea-Bissau" = "Guinée-Bissau", "Botswana" = "Botswana",
  "Namibia" = "Namibie", "South Africa" = "Afrique du Sud",
  "Lesotho" = "Lesotho", "Eswatini" = "Eswatini", "Comoros" = "Comores",
  "Sao Tome and Principe" = "Sao Tomé-et-Principe",
  "Cape Verde" = "Cap-Vert", "Algeria" = "Algérie", "Libya" = "Libye",
  "Egypt" = "Égypte", "Morocco" = "Maroc", "Tunisia" = "Tunisie",
  "Western Sahara" = "Sahara occidental", "Israel" = "Israël",
  "Saudi Arabia" = "Arabie saoudite", "Yemen" = "Yémen", "Oman" = "Oman",
  "Iraq" = "Irak", "Syria" = "Syrie", "Jordan" = "Jordanie",
  "Turkey" = "Turquie", "Iran" = "Iran", "Afghanistan" = "Afghanistan",
  "Pakistan" = "Pakistan", "India" = "Inde", "Nepal" = "Népal",
  "Bhutan" = "Bhoutan", "Bangladesh" = "Bangladesh",
  "Myanmar" = "Myanmar", "Thailand" = "Thaïlande", "Laos" = "Laos",
  "Cambodia" = "Cambodge", "Vietnam" = "Viêt Nam", "China" = "Chine",
  "Indonesia" = "Indonésie", "Malaysia" = "Malaisie",
  "Papua New Guinea" = "Papouasie-Nouvelle-Guinée",
  "Brazil" = "Brésil", "Colombia" = "Colombie", "Peru" = "Pérou",
  "Venezuela" = "Venezuela", "Bolivia" = "Bolivie", "Guyana" = "Guyana",
  "Suriname" = "Suriname", "Haiti" = "Haïti",
  "Dominican Republic" = "République dominicaine",
  "Ecuador" = "Équateur", "Panama" = "Panama", "Costa Rica" = "Costa Rica",
  "Nicaragua" = "Nicaragua", "Honduras" = "Honduras",
  "Guatemala" = "Guatemala", "Belize" = "Belize", "Mexico" = "Mexique",
  "Sri Lanka" = "Sri Lanka", "Timor-Leste" = "Timor-Leste",
  "Solomon Islands" = "Îles Salomon", "Vanuatu" = "Vanuatu",
  "Philippines" = "Philippines"
)

profil_nom_pays <- function(x) {
  if (length(x) == 0 || is.na(x[1])) return("")
  x <- as.character(x[1])
  i <- match(x, names(profil_pays_fr))
  if (!is.na(i)) return(unname(profil_pays_fr[i]))
  keys <- .profil_env$pays_fr_norm
  if (is.null(keys)) {
    keys <- vapply(names(profil_pays_fr), profil_norm_texte, character(1))
    .profil_env$pays_fr_norm <- keys
    .profil_env$pays_fr_vals <- unname(profil_pays_fr)
    .profil_env$pays_fr_compact <- gsub(" ", "", keys)
  }
  j <- match(profil_norm_texte(x), keys)
  if (!is.na(j)) return(.profil_env$pays_fr_vals[j])
  # GADM fusionné : « CentralAfricanRepublic », « Côted'Ivoire » (sans espaces)
  j <- match(gsub(" ", "", profil_norm_texte(x)), .profil_env$pays_fr_compact)
  if (!is.na(j)) return(.profil_env$pays_fr_vals[j])
  x
}

profil_pays_maj <- function(x) toupper(profil_nom_pays(x))

# --- Catalogue d'indicateurs (pertinents pour les études paludisme) ---------
profil_construire_catalogue <- function(d) {
  vide <- list(
    catalogue = data.frame(id = character(0), libelle = character(0),
                           type = character(0), categorie = character(0),
                           stringsAsFactors = FALSE),
    calculs = list(), type_donnees = "agrégées", unite_obs = "relevés"
  )
  if (!is.data.frame(d) || nrow(d) == 0) return(vide)
  n <- nrow(d)
  cat_l <- list(); calc_l <- list(); consommees <- character(0)

  ajouter <- function(id, libelle, type, categorie, mode, val = NULL,
                      num = NULL, den = NULL, pop = NULL, district = NULL,
                      cols = NULL) {
    if (id %in% names(calc_l)) return(invisible(FALSE))
    cat_l[[length(cat_l) + 1L]] <<- data.frame(
      id = id, libelle = libelle, type = type, categorie = categorie,
      stringsAsFactors = FALSE
    )
    calc_l[[id]] <<- list(mode = mode, val = val, num = num, den = den,
                          pop = pop, district = district)
    if (length(cols)) consommees <<- unique(c(consommees, cols[!is.na(cols)]))
    invisible(TRUE)
  }

  a_donnees <- function(x) {
    if (is.null(x)) return(FALSE)
    if (is.character(x) || is.factor(x)) {
      s <- as.character(x)
      return(any(!is.na(s) & nzchar(trimws(s))))
    }
    any(!is.na(x))
  }
  col_exact <- function(nm) {
    if (nm %in% names(d) && a_donnees(d[[nm]])) nm else NULL
  }
  col_souple <- function(cands) {
    cc <- dash_col(d, cands)
    if (is.null(cc)) return(NULL)
    if (a_donnees(d[[cc]])) cc else NULL
  }
  num_exact <- function(nm) {
    cc <- col_exact(nm); if (is.null(cc)) return(NULL)
    v <- suppressWarnings(as.numeric(d[[cc]]))
    if (all(is.na(v))) NULL else v
  }
  num_souple <- function(cands) {
    cc <- col_souple(cands); if (is.null(cc)) return(NULL)
    v <- suppressWarnings(as.numeric(d[[cc]]))
    if (all(is.na(v))) NULL else v
  }

  cols_indiv <- c("subject_id", "test_TDR", "goutte_epaisse", "cas_positif",
                  "hospitalisation_paludisme", "hospitalisation_bin",
                  "evolution_clinique", "utilisation_MII", "pulverisation_IRS",
                  "guerison_parasitologique_j28")
  cols_indiv <- cols_indiv[vapply(cols_indiv, function(nm) {
    nm %in% names(d) && a_donnees(d[[nm]])
  }, logical(1))]
  cols_agr <- c("cas_confirmes", "cas_testes")[
    vapply(c("cas_confirmes", "cas_testes"), function(nm) {
      nm %in% names(d) && a_donnees(d[[nm]])
    }, logical(1))]
  indiv <- length(cols_indiv) > 0
  type_donnees <- if (indiv && length(cols_agr) == 0) "individuelles"
                  else if (length(cols_agr) > 0 && !indiv) "agrégées"
                  else if (length(cols_agr) > 0) "mixtes" else "personnalisées"
  unite_obs <- if (identical(type_donnees, "individuelles")) "observations"
               else if (identical(type_donnees, "agrégées")) "relevés" else "lignes"

  # ==========================================================================
  # 1) Données agrégées de surveillance (cas_paludisme / imports agrégés)
  # ==========================================================================
  district_id <- if ("district_id" %in% names(d)) {
    as.character(d$district_id)
  } else NULL
  cc <- num_exact("cas_confirmes")
  ct <- num_exact("cas_testes")
  ch <- num_exact("cas_hospitalises")
  cd <- num_exact("deces")
  cg <- num_exact("guerisons")
  cpop <- num_exact("population_totale")

  if (!is.null(cc) && !is.null(ct)) {
    ajouter("tpr", "TPR (%)", "pct", "Dépistage", "ratio", num = cc, den = ct,
            cols = c("cas_confirmes", "cas_testes"))
    # la colonne tpr importée est redondante avec le ratio exact
    if ("tpr" %in% names(d)) consommees <- unique(c(consommees, "tpr"))
  } else {
    tpr_col <- num_exact("tpr")
    if (!is.null(tpr_col)) {
      v <- if (max(tpr_col, na.rm = TRUE) <= 1) 100 * tpr_col else tpr_col
      ajouter("tpr", "TPR (%)", "pct", "Dépistage", "moyenne", val = v,
              cols = "tpr")
    }
  }
  inc_col <- num_exact("incidence_pour_1000")
  if (!is.null(cc) && !is.null(cpop) && any(cpop > 0, na.rm = TRUE)) {
    ajouter("incidence", "Incidence (/1 000 hab.)", "num", "Surveillance",
            "incidence", num = cc, pop = cpop, district = district_id,
            cols = "population_totale")
    if (!is.null(inc_col)) consommees <- unique(c(consommees, "incidence_pour_1000"))
  } else if (!is.null(inc_col)) {
    ajouter("incidence", "Incidence (/1 000 hab.)", "num", "Surveillance",
            "moyenne", val = inc_col, cols = "incidence_pour_1000")
  }
  if (!is.null(cc)) {
    ajouter("cas_confirmes", "Cas confirmés", "n", "Surveillance", "somme",
            val = cc, cols = "cas_confirmes")
  }
  if (!is.null(cc) && !is.null(cd)) {
    ajouter("letalite", "Létalité (%)", "pct", "Clinique", "ratio",
            num = cd, den = cc, cols = "deces")
  }
  if (!is.null(ct)) {
    ajouter("cas_testes", "Cas testés", "n", "Surveillance", "somme",
            val = ct, cols = "cas_testes")
  }
  if (!is.null(cd)) {
    ajouter("deces", "Décès", "n", "Clinique", "somme", val = cd,
            cols = "deces")
  }
  if (!is.null(cc) && !is.null(ch)) {
    ajouter("pct_hospitalisation", "% hospitalisés", "pct", "Clinique",
            "ratio", num = ch, den = cc, cols = "cas_hospitalises")
  }
  if (!is.null(ch)) {
    ajouter("cas_hospitalises", "Hospitalisations", "n", "Clinique", "somme",
            val = ch, cols = "cas_hospitalises")
  }
  if (!is.null(cc) && !is.null(cg)) {
    ajouter("pct_guerison", "% guéris", "pct", "Clinique", "ratio",
            num = cg, den = cc, cols = "guerisons")
  }
  if (!is.null(cg)) {
    ajouter("guerisons", "Guérisons", "n", "Clinique", "somme", val = cg,
            cols = "guerisons")
  }
  if (!is.null(cpop) && any(cpop > 0, na.rm = TRUE)) {
    ajouter("population_totale", "Population couverte", "n", "Démographie",
            "population", pop = cpop, district = district_id,
            cols = "population_totale")
  }

  # ==========================================================================
  # 2) Données individuelles / études (cas_individuels, cohortes, enquêtes)
  # ==========================================================================
  # Statut positif / test réalisé (NA-safe : colonne présente mais vide ignorée)
  n <- nrow(d)
  pos <- rep(NA, n)
  col_cas <- dash_col(d, c("cas_positif", "tdr_positif", "test_positif"))
  if (!is.null(col_cas) && a_donnees(d[[col_cas]])) {
    pp <- .dash_pos_vect(d[[col_cas]])
    if (any(!is.na(pp))) pos <- pp
  }
  if (all(is.na(pos))) {
    p1 <- rep(NA, n); p2 <- rep(NA, n)
    if (!is.null(ct0 <- dash_col(d, c("test_TDR", "tdr"))) && a_donnees(d[[ct0]])) {
      p1 <- dash_positif(d[[ct0]])
    }
    if (!is.null(cg0 <- dash_col(d, c("goutte_epaisse"))) && a_donnees(d[[cg0]])) {
      p2 <- dash_positif(d[[cg0]])
    }
    res <- rep(NA, n)
    res[(!is.na(p1) & p1) | (!is.na(p2) & p2)] <- TRUE
    res[is.na(res) & (!is.na(p1) | !is.na(p2))] <- FALSE
    pos <- res
  }
  teste <- dash_est_teste(d)
  if (length(teste) != n || all(is.na(teste))) {
    # test réalisé si TDR / GE renseigné (déjà couvert par dash_est_teste)
    teste <- rep(NA, n)
  }
  pos_ok <- any(!is.na(pos))
  test_cols <- unique(c(dash_col(d, c("test_TDR", "tdr")),
                        dash_col(d, c("goutte_epaisse"))))
  test_cols <- test_cols[!is.na(test_cols) & nzchar(test_cols)]
  cas_pos_col <- dash_col(d, c("cas_positif", "tdr_positif", "test_positif"))
  cols_pos <- unique(c(cas_pos_col, test_cols))
  if (pos_ok) {
    num_pos <- as.numeric(!is.na(pos) & pos)
    den_pos <- as.numeric((!is.na(teste) & teste) | !is.na(pos))
    lib_pos <- if (length(test_cols) > 0) "% positifs (TDR / GE)" else "% positifs"
    ajouter("pct_positifs", lib_pos, "pct", "Dépistage", "ratio",
            num = num_pos, den = den_pos, cols = cols_pos)
  }
  if (!is.null(cas_pos_col)) consommees <- unique(c(consommees, cas_pos_col))

  # Proportion d'un événement (parmi les cas positifs si le statut existe)
  ajouter_parmi <- function(id, lib_pos, lib_tout, categorie, event, cols) {
    if (is.null(event) || all(is.na(event))) return(invisible(FALSE))
    ev <- as.numeric(event)
    if (pos_ok) {
      den <- as.numeric(!is.na(pos) & pos & !is.na(ev))
      num <- ifelse(den == 1, ev, 0)
      lib <- lib_pos
    } else {
      den <- as.numeric(!is.na(ev))
      num <- ifelse(den == 1, ev, 0)
      lib <- lib_tout
    }
    if (!any(den == 1)) return(invisible(FALSE))
    ajouter(id, lib, "pct", categorie, "ratio", num = num, den = den,
            cols = cols)
  }

  # Hospitalisation
  ev_hosp <- NULL; cols_h <- character(0)
  col_hb <- if ("hospitalisation_bin" %in% names(d)) "hospitalisation_bin" else NULL
  col_ht <- dash_col(d, c("hospitalisation_paludisme", "hospitalisation"))
  cols_h <- unique(c(if (!is.null(col_hb)) col_hb,
                     if (!is.null(col_ht) && !is.null(col_hb) &&
                         col_ht != col_hb) col_ht))
  if (!is.null(col_hb) && a_donnees(d[[col_hb]])) {
    v <- suppressWarnings(as.numeric(d[[col_hb]]))
    if (any(!is.na(v))) {
      ev_hosp <- ifelse(is.na(v), NA_real_, as.numeric(v == 1)); cols_h <- col_hb
    }
  }
  if (is.null(ev_hosp) && !is.null(col_ht) && a_donnees(d[[col_ht]])) {
    o <- dash_oui(d[[col_ht]])
    if (any(!is.na(o))) { ev_hosp <- as.numeric(o); cols_h <- col_ht }
  }
  # Les deux colonnes d'hospitalisation sont consommées (évite un doublon brut)
  if (!is.null(col_hb) && !is.null(col_ht))
    cols_h <- unique(c(cols_h, col_hb, col_ht))
  ajouter_parmi("pct_hospitalises", "% hospitalisés (cas +)", "% hospitalisés",
                "Clinique", ev_hosp, cols_h)

  # Décès (létalité)
  ev_dec <- NULL; cols_d <- character(0)
  col_db <- if ("deces_bin" %in% names(d)) "deces_bin" else NULL
  col_ev <- dash_col(d, c("evolution_clinique"))
  if (!is.null(col_db) && a_donnees(d[[col_db]])) {
    v <- suppressWarnings(as.numeric(d[[col_db]]))
    if (any(!is.na(v))) {
      ev_dec <- ifelse(is.na(v), NA_real_, as.numeric(v == 1)); cols_d <- col_db
    }
  }
  if (is.null(ev_dec) && !is.null(col_ev) && a_donnees(d[[col_ev]])) {
    o <- dash_deces(d[[col_ev]])
    if (any(!is.na(o))) { ev_dec <- as.numeric(o); cols_d <- col_ev }
  }
  if (!is.null(col_db) && !is.null(col_ev))
    cols_d <- unique(c(cols_d, col_db, col_ev))
  ajouter_parmi("pct_deces", "Létalité (cas +, %)", "% décès", "Clinique",
                ev_dec, cols_d)

  # Guérison clinique
  ev_guer <- NULL; cols_g <- character(0)
  col_gb <- if ("guerison_bin" %in% names(d)) "guerison_bin" else NULL
  col_g28 <- dash_col(d, c("guerison_parasitologique_j28"))
  if (!is.null(col_gb) && a_donnees(d[[col_gb]])) {
    v <- suppressWarnings(as.numeric(d[[col_gb]]))
    if (any(!is.na(v))) {
      ev_guer <- ifelse(is.na(v), NA_real_, as.numeric(v == 1))
      cols_g <- col_gb
    }
  }
  if (is.null(ev_guer) && !is.null(col_ev) && a_donnees(d[[col_ev]])) {
    s <- profil_norm_texte(d[[col_ev]])
    ren <- nzchar(s)
    if (any(ren)) {
      ev_guer <- rep(NA_real_, n)
      ev_guer[ren] <- as.numeric(grepl("guerison|gueri", s[ren]))
      cols_g <- col_ev
    }
  }
  if (is.null(ev_guer) && !is.null(col_g28) && a_donnees(d[[col_g28]])) {
    o <- dash_oui(d[[col_g28]])
    if (any(!is.na(o))) { ev_guer <- as.numeric(o); cols_g <- col_g28 }
  }
  cols_g <- unique(c(cols_g,
                     if (!is.null(col_gb)) col_gb,
                     if (!is.null(col_ev)) col_ev,
                     if (!is.null(col_g28)) col_g28))
  ajouter_parmi("pct_gueris", "% guéris (cas +)", "% guéris", "Clinique",
                ev_guer, cols_g)

  # Prévention : MII / IRS
  col_mii <- dash_col(d, c("utilisation_MII", "utilisation_mii"))
  if (!is.null(col_mii) && a_donnees(d[[col_mii]])) {
    s <- tolower(trimws(as.character(d[[col_mii]])))
    ren <- !is.na(s) & nzchar(s)
    if (any(ren)) {
      ev <- rep(NA_real_, n)
      ev[ren] <- as.numeric(s[ren] %in% c("toujours", "oui", "yes", "true", "1", "o"))
      if (any(!is.na(ev))) {
        den <- as.numeric(!is.na(ev)); num <- ifelse(den == 1, ev, 0)
        ajouter("pct_mii", "% MII (toujours)", "pct", "Prévention",
                "ratio", num = num, den = den, cols = col_mii)
      }
    }
  }
  col_irs <- dash_col(d, c("pulverisation_IRS", "pulverisation_irs"))
  if (!is.null(col_irs) && a_donnees(d[[col_irs]])) {
    o <- dash_oui(d[[col_irs]])
    if (any(!is.na(o))) {
      den <- as.numeric(!is.na(o)); num <- ifelse(den == 1, as.numeric(o), 0)
      ajouter("pct_irs", "% pulvérisation IRS", "pct", "Prévention", "ratio",
              num = num, den = den, cols = col_irs)
    }
  }

  # Démographie : âge, sexe, grossesse
  col_age <- if ("age" %in% names(d)) "age" else NULL
  age_v <- if (!is.null(col_age) && a_donnees(d[[col_age]])) {
    suppressWarnings(as.numeric(d[[col_age]]))
  } else NULL
  if (!is.null(age_v) && any(!is.na(age_v))) {
    ajouter("age_moyen", "Âge moyen (ans)", "num", "Démographie", "moyenne",
            val = age_v, cols = col_age)
    den_a <- as.numeric(!is.na(age_v))
    num_a <- as.numeric(!is.na(age_v) & age_v < 5)
    ajouter("pct_moins5", "% < 5 ans", "pct", "Démographie", "ratio",
            num = num_a, den = den_a, cols = col_age)
  }
  col_sexe <- dash_col(d, c("sexe", "sex"))
  if (!is.null(col_sexe) && a_donnees(d[[col_sexe]])) {
    s <- tolower(trimws(as.character(d[[col_sexe]])))
    f <- grepl("^f", s) & nzchar(s); m <- grepl("^m", s) & nzchar(s)
    ren <- f | m
    if (any(ren)) {
      den_s <- as.numeric(ren); num_s <- as.numeric(f & ren)
      ajouter("pct_femmes", "% femmes", "pct", "Démographie", "ratio",
              num = num_s, den = den_s, cols = col_sexe)
    }
  }
  col_gr <- dash_col(d, c("grossesse"))
  if (!is.null(col_gr) && a_donnees(d[[col_gr]])) {
    o <- dash_oui(d[[col_gr]])
    if (any(!is.na(o)) && any(o, na.rm = TRUE)) {
      den_gr <- as.numeric(!is.na(o)); num_gr <- ifelse(den_gr == 1, as.numeric(o), 0)
      ajouter("pct_grossesse", "% enceinte", "pct", "Démographie", "ratio",
              num = num_gr, den = den_gr, cols = col_gr)
    }
  }

  # Mesures cliniques / biologiques / suivi
  ajouter_mesure <- function(id, cands, libelle, categorie) {
    v <- num_souple(cands); if (is.null(v)) return(invisible(FALSE))
    cc2 <- dash_col(d, cands)
    ajouter(id, libelle, "num", categorie, "moyenne", val = v, cols = cc2)
  }
  ajouter_mesure("hb_moyenne", c("hemoglobine_g_dl", "hemoglobine"),
                 "Hémoglobine moy. (g/dL)", "Clinique")
  ajouter_mesure("temp_moyenne",
                 c("temperature_axillaire_c", "temperature_c", "temperature"),
                 "Température moy. (°C)", "Clinique")
  ajouter_mesure("densite_moyenne",
                 c("densite_parasitaire_ul", "densite_parasitaire"),
                 "Densité parasitaire (/µL)", "Clinique")
  ajouter_mesure("poids_moyen", c("poids_kg"), "Poids moyen (kg)", "Clinique")
  ajouter_mesure("taille_moyenne", c("taille_cm"), "Taille moyenne (cm)", "Clinique")
  ajouter_mesure("duree_hosp_moyenne", c("hospitalisation_duree_jours"),
                 "Durée hosp. moy. (j)", "Clinique")
  ajouter_mesure("duree_trait_moyenne", c("duree_traitement_jours"),
                 "Durée traitement moy. (j)", "Clinique")
  ajouter_mesure("delai_suivi_moyen", c("delai_suivi_jours"),
                 "Délai de suivi moy. (j)", "Suivi")
  ajouter_mesure("moustiquaires_moyenne", c("nombre_moustiquaires"),
                 "Moustiquaires/ménage (moy.)", "Prévention")

  # Guérison parasitologique J28 (parmi les patients renseignés)
  if (!is.null(col_g28) && a_donnees(d[[col_g28]])) {
    o <- dash_oui(d[[col_g28]])
    if (any(!is.na(o))) {
      den_j <- as.numeric(!is.na(o)); num_j <- ifelse(den_j == 1, as.numeric(o), 0)
      ajouter("pct_guerison_j28", "Guérison parasitologique J28", "pct",
              "Clinique", "ratio", num = num_j, den = den_j, cols = col_g28)
    }
  }

  # ==========================================================================
  # 3) Variables brutes restantes du jeu de données (numériques / Oui-Non)
  # ==========================================================================
  cols_tech <- c("id", "subject_id", "district_id", "district_nom",
                 "region_nom", "date", "date_inclusion", "date_visite_1",
                 "date_visite_2", "date_import", "latitude", "longitude",
                 "valide", "source", "age_groupe")
  for (nm in names(d)) {
    if (nm %in% consommees || nm %in% cols_tech) next
    x <- d[[nm]]
    if (inherits(x, c("Date", "POSIXct", "POSIXlt", "difftime"))) next
    if (!a_donnees(x)) next
    id_raw <- paste0("raw::", nm)
    if (is.numeric(x) || is.logical(x)) {
      v <- suppressWarnings(as.numeric(x)); if (all(is.na(v))) next
      vals <- unique(v[!is.na(v)])
      if (length(vals) == 2 && all(vals %in% c(0, 1))) {
        den <- as.numeric(!is.na(v)); num <- ifelse(den == 1, v, 0)
        ajouter(id_raw, paste0("% ", nm), "pct", "Autres variables", "ratio",
                num = num, den = den, cols = nm)
      } else {
        ajouter(id_raw, paste0("Moyenne ", nm), "num", "Autres variables",
                "moyenne", val = v, cols = nm)
      }
    } else if (is.character(x) || is.factor(x)) {
      s <- tolower(trimws(as.character(x)))
      ren <- !is.na(s) & nzchar(s)
      if (!any(ren)) next
      vals <- unique(s[ren])
      if (all(vals %in% c("oui", "non", "yes", "no", "o", "n"))) {
        ev <- rep(NA_real_, n)
        ev[ren] <- as.numeric(s[ren] %in% c("oui", "yes", "o"))
        den <- as.numeric(!is.na(ev)); num <- ifelse(den == 1, ev, 0)
        ajouter(id_raw, paste0("% ", nm, " (Oui)"), "pct", "Autres variables",
                "ratio", num = num, den = den, cols = nm)
      }
    }
  }

  catalogue <- if (length(cat_l) > 0) {
    do.call(rbind, cat_l)
  } else {
    vide$catalogue
  }
  list(catalogue = catalogue, calculs = calc_l,
       type_donnees = type_donnees,
       unite_obs = unite_obs)
}

# --- Rattachement des lignes aux régions GADM Admin 1 -----------------------
# 1) correspondance normalisée region_nom -> NAME_1
# 2) repli spatial (centroïdes de districts ou points lat/lon -> polygones)
profil_associer_regions <- function(d, poly, col_region = "region_nom",
                                    col_district = "district_id") {
  out <- list(d = d, n_total = if (is.null(d)) 0L else nrow(d),
              n_ok = 0L, n_ko = if (is.null(d)) 0L else nrow(d),
              exemples_ko = character(0))
  if (is.null(d) || nrow(d) == 0 || is.null(poly) || nrow(poly) == 0) {
    return(out)
  }
  tryCatch(suppressMessages(sf::sf_use_s2(FALSE)), error = function(e) NULL)
  n <- nrow(d)
  gids <- as.character(poly$GID_1)
  noms <- as.character(poly$NAME_1)
  noms_norm <- profil_norm_texte(noms)
  rr <- if (col_region %in% names(d)) as.character(d[[col_region]]) else rep(NA_character_, n)
  rr_norm <- profil_norm_texte(rr)
  idx <- match(rr_norm, noms_norm)
  idx[is.na(rr_norm)] <- NA_integer_
  # Repli : préfixe administratif retiré (« Région Nord » -> « nord »)
  if (any(is.na(idx))) {
    idx2 <- match(profil_norm_region(rr), profil_norm_region(noms))
    rempl <- is.na(idx) & !is.na(idx2)
    idx[rempl] <- idx2[rempl]
  }

  manque <- is.na(idx)
  lat_col <- if ("latitude" %in% names(d)) "latitude" else dash_col(d, c("latitude"))
  lon_col <- if ("longitude" %in% names(d)) "longitude" else dash_col(d, c("longitude"))
  if (any(manque) && !is.null(lat_col) && !is.null(lon_col)) {
    lat <- suppressWarnings(as.numeric(d[[lat_col]]))
    lon <- suppressWarnings(as.numeric(d[[lon_col]]))
    ok_pos <- manque & !is.na(lat) & !is.na(lon)
    if (any(ok_pos)) {
      assigner_points <- function(la, lo) {
        if (!length(la)) return(character(0))
        pts <- tryCatch(
          sf::st_as_sf(data.frame(lat = la, lon = lo),
                       coords = c("lon", "lat"), crs = 4326),
          error = function(e) NULL)
        if (is.null(pts)) return(rep(NA_character_, length(la)))
        hit <- tryCatch(suppressWarnings(sf::st_intersects(pts, poly)),
                        error = function(e) NULL)
        if (is.null(hit)) return(rep(NA_character_, length(la)))
        vapply(hit, function(h) if (length(h)) gids[h[1]] else NA_character_,
               character(1))
      }
      rows_ok <- which(ok_pos)
      if (col_district %in% names(d)) {
        dist <- as.character(d[[col_district]])[rows_ok]
        has_d <- !is.na(dist) & nzchar(dist)
        if (any(has_d)) {
          dd <- data.frame(lat = lat[rows_ok][has_d], lon = lon[rows_ok][has_d],
                           dist = dist[has_d], stringsAsFactors = FALSE)
          agg <- tryCatch(stats::aggregate(cbind(lat, lon) ~ dist, data = dd,
                                           FUN = mean),
                          error = function(e) NULL)
          if (!is.null(agg) && nrow(agg) > 0) {
            gid_d <- assigner_points(agg$lat, agg$lon)
            m <- match(dist, agg$dist)
            g_d <- gid_d[m]
            idx[rows_ok[has_d]] <- match(g_d, gids)
          }
          # points sans district (ou district non résolu) : repli point par point
          reste <- rows_ok[is.na(idx[rows_ok]) & !is.na(lat[rows_ok]) & !is.na(lon[rows_ok])]
          if (length(reste)) {
            g_r <- assigner_points(lat[reste], lon[reste])
            idx[reste] <- match(g_r, gids)
          }
        } else {
          g_r <- assigner_points(lat[rows_ok], lon[rows_ok])
          idx[rows_ok] <- match(g_r, gids)
        }
      } else {
        g_r <- assigner_points(lat[rows_ok], lon[rows_ok])
        idx[rows_ok] <- match(g_r, gids)
      }
    }
  }
  idx[!is.na(idx) & (idx < 1L | idx > length(gids))] <- NA_integer_
  d$.gid_1 <- gids[idx]
  d$.nom_region <- noms[idx]
  out$d <- d
  out$n_ok <- sum(!is.na(idx))
  out$n_ko <- sum(is.na(idx))
  if (out$n_ko > 0) {
    ex <- unique(rr[is.na(idx) & !is.na(rr) & nzchar(trimws(rr))])
    if (!length(ex)) ex <- "(lignes sans région ni coordonnées exploitables)"
    out$exemples_ko <- utils::head(ex, 5)
  }
  out
}

# --- Calcul d'un indicateur pour une région (indices de lignes) -------------
profil_calculer_region <- function(calc, idx) {
  if (is.null(calc) || length(idx) == 0) return(NA_real_)
  mode <- calc$mode
  if (identical(mode, "somme")) {
    v <- calc$val[idx]
    if (is.null(v) || all(is.na(v))) return(NA_real_)
    return(sum(v, na.rm = TRUE))
  }
  if (identical(mode, "moyenne")) {
    v <- calc$val[idx]
    if (is.null(v) || all(is.na(v))) return(NA_real_)
    return(mean(v, na.rm = TRUE))
  }
  if (identical(mode, "ratio")) {
    num <- calc$num[idx]; den <- calc$den[idx]
    if (is.null(num) || is.null(den)) return(NA_real_)
    ok <- !is.na(num) & !is.na(den)
    if (!any(ok)) return(NA_real_)
    dsum <- sum(den[ok], na.rm = TRUE)
    if (!is.finite(dsum) || dsum <= 0) return(NA_real_)
    return(100 * sum(num[ok], na.rm = TRUE) / dsum)
  }
  if (identical(mode, "incidence") || identical(mode, "population")) {
    pop <- calc$pop[idx]
    if (is.null(pop) || all(is.na(pop))) return(NA_real_)
    dist <- if (!is.null(calc$district)) calc$district[idx] else NULL
    if (!is.null(dist) && any(!is.na(dist) & nzchar(as.character(dist)))) {
      sp <- split(pop, as.character(dist))
      ref <- sum(vapply(sp, function(p) {
        if (all(is.na(p))) 0 else max(p, na.rm = TRUE)
      }, numeric(1)), na.rm = TRUE)
    } else {
      ref <- sum(pop, na.rm = TRUE)
    }
    if (!is.finite(ref) || ref <= 0) return(NA_real_)
    if (identical(mode, "population")) return(ref)
    num <- calc$num[idx]
    if (is.null(num) || all(is.na(num))) return(NA_real_)
    return(1000 * sum(num, na.rm = TRUE) / ref)
  }
  NA_real_
}

# --- Agrégation par région GADM ---------------------------------------------
profil_agreger_regions <- function(d, ids, calculs, poly) {
  if (is.null(d) || nrow(d) == 0 || is.null(poly) || nrow(poly) == 0) return(NULL)
  idx_ok <- which(!is.na(d$.gid_1))
  if (!length(idx_ok)) return(NULL)
  gids_pres <- as.character(poly$GID_1)
  gids <- gids_pres[gids_pres %in% unique(d$.gid_1[idx_ok])]
  if (!length(gids)) return(NULL)
  split_idx <- split(idx_ok, d$.gid_1[idx_ok])
  n_obs <- vapply(gids, function(g) length(split_idx[[g]]), integer(1))
  out <- data.frame(
    GID_1 = gids,
    NAME_1 = as.character(poly$NAME_1[match(gids, poly$GID_1)]),
    n_obs = as.integer(n_obs),
    stringsAsFactors = FALSE
  )
  pos <- tryCatch({
    sub <- poly[match(gids, poly$GID_1), , drop = FALSE]
    pt <- suppressWarnings(sf::st_point_on_surface(sub))
    cc <- sf::st_coordinates(pt)
    if (is.null(dim(cc))) cc <- matrix(cc, ncol = 2)
    data.frame(lon = as.numeric(cc[, 1]), lat = as.numeric(cc[, 2]))
  }, error = function(e) NULL)
  if (is.null(pos) || nrow(pos) != length(gids)) {
    bb <- tryCatch(t(vapply(gids, function(g) {
      b <- sf::st_bbox(poly[match(g, poly$GID_1), , drop = FALSE])
      c(lon = mean(c(b[["xmin"]], b[["xmax"]])),
        lat = mean(c(b[["ymin"]], b[["ymax"]])))
    }, numeric(2))), error = function(e) NULL)
    pos <- if (!is.null(bb)) data.frame(lon = bb[, "lon"], lat = bb[, "lat"]) else
      data.frame(lon = rep(NA_real_, length(gids)), lat = rep(NA_real_, length(gids)))
  }
  out$lon <- pos$lon; out$lat <- pos$lat
  for (id in ids) {
    calc <- calculs[[id]]
    if (is.null(calc)) { out[[id]] <- rep(NA_real_, length(gids)); next }
    out[[id]] <- vapply(gids, function(g) {
      profil_calculer_region(calc, split_idx[[g]])
    }, numeric(1))
  }
  out
}

# --- Voisins GADM rognés autour du pays (fond de carte) ---------------------
profil_preparer_voisins <- function(poly, monde) {
  if (is.null(poly) || nrow(poly) == 0) return(list(voisins = NULL, bbox = NULL))
  tryCatch(suppressMessages(sf::sf_use_s2(FALSE)), error = function(e) NULL)
  # Le cache fusionné _all_L1.rds mêle POLYGON et MULTIPOLYGON (sfc_GEOMETRY) :
  # sa sous-indexation sf perd la classe sfc. On reconstruit un sf propre.
  if (!is.null(monde) && inherits(monde, "sf") && nrow(monde) > 0) {
    g <- tryCatch(sf::st_geometry(monde), error = function(e) NULL)
    if (!is.null(g)) {
      crs_m <- tryCatch(sf::st_crs(monde), error = function(e) 4326)
      g2 <- tryCatch(sf::st_sfc(unclass(g), crs = crs_m),
                     error = function(e) NULL)
      if (!is.null(g2)) {
        monde <- tryCatch(sf::st_sf(sf::st_drop_geometry(monde),
                                    geometry = g2),
                          error = function(e) monde)
      }
    }
  }
  bb <- sf::st_bbox(poly)
  dx <- as.numeric(bb[["xmax"]] - bb[["xmin"]])
  dy <- as.numeric(bb[["ymax"]] - bb[["ymin"]])
  padx <- max(1.2, dx * 0.28); pady <- max(1.0, dy * 0.22)
  bbc <- c(xmin = as.numeric(bb[["xmin"]]) - padx,
           xmax = as.numeric(bb[["xmax"]]) + padx,
           ymin = as.numeric(bb[["ymin"]]) - pady,
           ymax = as.numeric(bb[["ymax"]]) + pady)
  voisins <- NULL
  if (!is.null(monde) && nrow(monde) > 0) {
    bbox_sf <- tryCatch(
      sf::st_as_sfc(sf::st_bbox(bbc, crs = sf::st_crs(poly))),
      error = function(e) NULL)
    if (!is.null(bbox_sf)) {
      sel <- tryCatch(
        lengths(suppressWarnings(sf::st_intersects(monde, bbox_sf))) > 0,
        error = function(e) rep(FALSE, nrow(monde)))
      v <- monde[sel & !(monde$GID_0 %in% unique(poly$GID_0)), , drop = FALSE]
      if (nrow(v) > 0) {
        v <- v[!sf::st_is_empty(v), , drop = FALSE]
        if (nrow(v) > 0) { rownames(v) <- NULL; voisins <- v }
      }
    }
  }
  list(voisins = voisins, bbox = bbc)
}

# Message utilisateur associé à un échec de profil_preparer()
profil_message_echec <- function(p) {
  r <- if (is.list(p)) (p$raison %||% "") else ""
  code <- if (is.list(p)) (p$pays_code %||% "") else ""
  switch(as.character(r)[1],
    donnees_vides = "Aucune donnée chargée : importez un jeu de données.",
    polygone_indisponible = paste0("Polygones GADM (Admin 1) indisponibles pour le pays « ",
                                   code, " »."),
    catalogue_impossible = "Impossible de construire le catalogue d'indicateurs pour ce jeu de données.",
    rattachement_impossible = "Rattachement géographique impossible : données ou polygones invalides.",
    aucune_region = paste0(
      "Aucune ligne n'a pu être rattachée à une région de ", code,
      " : vérifiez la colonne region_nom ou les coordonnées latitude/longitude."),
    agregation_impossible = "Agrégation régionale impossible : aucune région avec des données exploitables.",
    "Préparation de la figure impossible pour ce jeu de données."
  )
}

# --- Dimensions de la figure -------------------------------------------------
profil_hauteur_canvas <- function(n_regions) {
  n <- max(1L, as.integer(n_regions %||% 1L))
  max(70, n * 13.5 + 6)
}

profil_hauteur_px <- function(n_regions, base = 620) {
  round(base * profil_hauteur_canvas(n_regions) / 70)
}

# --- Chargement GADM & pays disponibles ------------------------------------
profil_pays_index <- function(dossier = getOption("malaria.gadm_dir", "gadm_cache")) {
  if (!is.null(.profil_env$pays_index)) return(.profil_env$pays_index)
  idx <- tryCatch(readRDS(file.path(dossier, "_pays_index.rds")),
                  error = function(e) NULL)
  if (!is.null(idx) && is.data.frame(idx) && all(c("gid0", "pays") %in% names(idx))) {
    out <- data.frame(
      code = as.character(idx$gid0),
      nom = as.character(idx$pays),
      n_admin1 = suppressWarnings(as.integer(idx$n_admin1)),
      stringsAsFactors = FALSE
    )
  } else {
    fs <- list.files(dossier, pattern = "_L1[.]rds$")
    codes <- toupper(sub("_L1[.]rds$", "", fs))
    codes <- codes[grepl("^[A-Z]{3}$", codes)]
    if (!length(codes)) return(NULL)
    out <- data.frame(code = codes, nom = codes, n_admin1 = NA_integer_,
                      stringsAsFactors = FALSE)
  }
  out$present <- file.exists(file.path(dossier, paste0(out$code, "_L1.rds")))
  out <- out[out$present & grepl("^[A-Z]{3}$", out$code), , drop = FALSE]
  if (nrow(out) == 0) return(NULL)
  out$nom_fr <- vapply(out$nom, profil_nom_pays, character(1))
  vide <- !nzchar(out$nom_fr)
  out$nom_fr[vide] <- out$nom[vide]
  out$libelle <- paste0(out$nom_fr, " (", out$code, ")")
  out <- out[order(out$nom_fr), , drop = FALSE]
  rownames(out) <- NULL
  .profil_env$pays_index <- out
  out
}

profil_charger_pays <- function(code) {
  code <- toupper(as.character(code)[1])
  if (is.na(code) || !grepl("^[A-Z]{3}$", code)) return(NULL)
  dossier <- getOption("malaria.gadm_dir", "gadm_cache")
  f <- file.path(dossier, paste0(code, "_L1.rds"))
  if (!file.exists(f)) return(NULL)
  poly <- tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(poly) || !inherits(poly, "sf") || nrow(poly) == 0) return(NULL)
  rownames(poly) <- NULL
  tryCatch(suppressMessages(sf::sf_use_s2(FALSE)), error = function(e) NULL)
  if (!"GID_1" %in% names(poly)) {
    base <- if ("GID_0" %in% names(poly)) as.character(poly$GID_0) else rep(code, nrow(poly))
    poly$GID_1 <- paste0(base, ".", seq_len(nrow(poly)))
  }
  if (!"GID_0" %in% names(poly)) poly$GID_0 <- code
  if (!"NAME_1" %in% names(poly)) poly$NAME_1 <- as.character(poly$GID_1)
  poly <- tryCatch(sf::st_make_valid(poly), error = function(e) poly)
  poly <- poly[!sf::st_is_empty(poly), , drop = FALSE]
  if (nrow(poly) == 0) return(NULL)
  poly <- poly[, c("GID_1", "GID_0", "NAME_1"), drop = FALSE]
  rownames(poly) <- NULL
  g <- tryCatch(sf::st_geometry(poly), error = function(e) NULL)
  if (!is.null(g)) { rownames(g) <- NULL; poly <- sf::st_set_geometry(poly, g) }
  poly
}

# Convertit un objet sf en data.frame de sommets pour geom_polygon.
# Traite les géométries élément par élément : robuste aux objets sf hétérogènes
# (POLYGON + MULTIPOLYGON -> sfc_GEOMETRY, non supporté par st_coordinates).
profil_sf_vers_df <- function(x, id_col = NULL, prefix = "") {
  vide <- data.frame(id = character(0), piece = character(0),
                     lon = numeric(0), lat = numeric(0),
                     stringsAsFactors = FALSE)
  if (is.null(x) || nrow(x) == 0) return(vide)
  g <- tryCatch(sf::st_geometry(x), error = function(e) NULL)
  if (is.null(g)) {
    col <- attr(x, "sf_column")
    if (!is.null(col) && col %in% names(x)) g <- x[[col]]
  }
  if (is.null(g) || length(g) == 0) return(vide)
  g <- unclass(g)
  ids <- if (!is.null(id_col) && id_col %in% names(x)) {
    as.character(x[[id_col]])
  } else rep(NA_character_, length(g))
  pieces <- vector("list", length(g))
  for (i in seq_along(g)) {
    zi <- g[[i]]
    if (is.null(zi)) next
    cc <- tryCatch(sf::st_coordinates(zi), error = function(e) NULL)
    if (is.null(cc) || nrow(cc) == 0) next
    cols <- colnames(cc)
    if (!all(c("X", "Y") %in% cols)) next
    l1 <- if ("L1" %in% cols) as.integer(cc[, "L1"]) else rep(1L, nrow(cc))
    l2 <- if ("L2" %in% cols) as.integer(cc[, "L2"]) else rep(1L, nrow(cc))
    pieces[[i]] <- data.frame(
      id = rep(ids[i], nrow(cc)),
      piece = paste0(prefix, i, "_", l1, "_", l2),
      lon = as.numeric(cc[, "X"]),
      lat = as.numeric(cc[, "Y"]),
      stringsAsFactors = FALSE
    )
  }
  pieces <- Filter(Negate(is.null), pieces)
  if (!length(pieces)) return(vide)
  out <- do.call(rbind, pieces)
  out[is.finite(out$lon) & is.finite(out$lat), , drop = FALSE]
}

# Centroïdes (point sur surface) de toutes les régions d'un pays
profil_centroides_regions <- function(poly) {
  if (is.null(poly) || nrow(poly) == 0) {
    return(data.frame(GID_1 = character(0), NAME_1 = character(0),
                      lon = numeric(0), lat = numeric(0),
                      stringsAsFactors = FALSE))
  }
  gids <- as.character(poly$GID_1)
  noms <- as.character(poly$NAME_1)
  pos <- tryCatch({
    pt <- suppressWarnings(sf::st_point_on_surface(poly))
    cc <- sf::st_coordinates(pt)
    if (is.null(dim(cc))) cc <- matrix(cc, ncol = 2)
    data.frame(lon = as.numeric(cc[, 1]), lat = as.numeric(cc[, 2]))
  }, error = function(e) NULL)
  if (is.null(pos) || nrow(pos) != length(gids)) {
    pos <- do.call(rbind, lapply(seq_along(gids), function(i) {
      r <- tryCatch({
        b <- sf::st_bbox(poly[i, , drop = FALSE])
        data.frame(lon = mean(c(b[["xmin"]], b[["xmax"]])),
                   lat = mean(c(b[["ymin"]], b[["ymax"]])))
      }, error = function(e) data.frame(lon = NA_real_, lat = NA_real_))
      r
    }))
  }
  data.frame(GID_1 = gids, NAME_1 = noms, lon = pos$lon, lat = pos$lat,
             stringsAsFactors = FALSE)
}

# --- Détection automatique du pays -----------------------------------------
profil_detecter_pays <- function(d, codes_dispo = NULL) {
  idx <- profil_pays_index()
  if (is.null(codes_dispo)) {
    codes_dispo <- if (!is.null(idx)) idx$code else character(0)
  }
  codes_dispo <- unique(as.character(codes_dispo))
  codes_dispo <- codes_dispo[!is.na(codes_dispo) & nzchar(codes_dispo)]
  if (!length(codes_dispo)) return(NA_character_)
  defaut <- if ("CMR" %in% codes_dispo) "CMR" else codes_dispo[1]
  if (!is.data.frame(d) || nrow(d) == 0) return(defaut)

  # 1) colonnes de code ISO3 explicites
  for (nm in c("iso3", "pays_code", "country_code", "code_pays", "iso3_pays")) {
    if (nm %in% names(d)) {
      v <- toupper(trimws(as.character(d[[nm]])))
      v <- v[!is.na(v) & nzchar(v)]
      hit <- intersect(v, codes_dispo)
      if (length(hit)) return(hit[1])
    }
  }
  # 2) noms de pays (FR / EN / GADM)
  cand <- if (!is.null(idx)) idx[idx$code %in% codes_dispo, , drop = FALSE] else NULL
  if (!is.null(cand) && nrow(cand) > 0) {
    refs <- c(profil_norm_texte(cand$nom), profil_norm_texte(cand$nom_fr))
    refs_codes <- rep(cand$code, 2)
    for (nm in c("pays", "country", "pays_nom", "nom_pays")) {
      if (nm %in% names(d)) {
        v <- profil_norm_texte(d[[nm]])
        v <- v[!is.na(v) & nzchar(v)]
        if (length(v)) {
          hit <- refs_codes[match(v, refs)]
          hit <- hit[!is.na(hit)]
          if (length(hit)) return(hit[1])
        }
      }
    }
  }
  # 3) identifiants préfixés par l'ISO3 (CMR-D01, CMR.D01, CMR_D01)
  for (nm in intersect(c("district_id", "id_region", "district_code",
                         "code_region", "code_district", "id_district"),
                       names(d))) {
    v <- as.character(d[[nm]])
    v <- v[!is.na(v) & nzchar(v)]
    if (!length(v)) next
    iso <- rep(NA_character_, length(v))
    m <- grepl("^[A-Za-z]{3}[-_.]", v)
    if (any(m)) iso[m] <- toupper(substr(v[m], 1, 3))
    hit <- intersect(unique(stats::na.omit(iso)), codes_dispo)
    if (length(hit)) return(hit[1])
  }
  # 4) noms de régions comparés aux polygones Admin 1 (CMR prioritaire)
  reg <- if ("region_nom" %in% names(d)) d$region_nom
         else if ("region" %in% names(d)) d$region else NULL
  if (!is.null(reg)) {
    rv <- unique(profil_norm_region(reg))
    rv <- rv[!is.na(rv) & nzchar(rv)]
    if (length(rv)) {
      ordre <- unique(c(intersect("CMR", codes_dispo), codes_dispo))
      for (cd in ordre) {
        p <- tryCatch(profil_charger_pays(cd), error = function(e) NULL)
        if (is.null(p) || nrow(p) == 0) next
        if (any(rv %in% profil_norm_region(p$NAME_1))) return(cd)
      }
    }
  }
  # 5) repli spatial sur un point lat/lon
  lat_col <- if ("latitude" %in% names(d)) "latitude" else
    dash_col(d, c("latitude", "lat"))
  lon_col <- if ("longitude" %in% names(d)) "longitude" else
    dash_col(d, c("longitude", "lon", "lng"))
  if (!is.null(lat_col) && !is.null(lon_col)) {
    lat <- suppressWarnings(as.numeric(d[[lat_col]]))
    lon <- suppressWarnings(as.numeric(d[[lon_col]]))
    ok <- which(!is.na(lat) & !is.na(lon))
    if (length(ok)) {
      k <- ok[1]
      monde <- tryCatch(charger_polygones_gadm(1), error = function(e) NULL)
      if (!is.null(monde) && nrow(monde) > 0) {
        tryCatch(suppressMessages(sf::sf_use_s2(FALSE)), error = function(e) NULL)
        pt <- tryCatch(sf::st_as_sf(data.frame(lon = lon[k], lat = lat[k]),
                                    coords = c("lon", "lat"), crs = 4326),
                       error = function(e) NULL)
        if (!is.null(pt)) {
          hit <- tryCatch(suppressWarnings(sf::st_intersects(pt, monde)),
                          error = function(e) NULL)
          if (!is.null(hit) && length(hit[[1]]) > 0) {
            iso <- as.character(monde$GID_0[hit[[1]][1]])
            if (iso %in% codes_dispo) return(iso)
          }
        }
      }
    }
  }
  defaut
}

# --- Préparation complète (exécutable dans un worker futur) ----------------
profil_preparer <- function(d, code = "CMR") {
  pays_code <- toupper(as.character(code %||% "CMR")[1])
  echec <- function(raison, extra = list()) {
    c(list(ok = FALSE, raison = raison, pays_code = pays_code,
           date = Sys.Date()), extra)
  }
  if (!is.data.frame(d) || nrow(d) == 0) return(echec("donnees_vides"))
  poly <- tryCatch(profil_charger_pays(pays_code), error = function(e) NULL)
  if (is.null(poly) || nrow(poly) == 0) return(echec("polygone_indisponible"))
  cat_res <- tryCatch(profil_construire_catalogue(d), error = function(e) NULL)
  if (is.null(cat_res)) return(echec("catalogue_impossible"))
  info_cat <- list(catalogue = cat_res$catalogue,
                   type_donnees = cat_res$type_donnees,
                   unite_obs = cat_res$unite_obs)
  ids <- as.character(cat_res$catalogue$id)
  assoc <- tryCatch(profil_associer_regions(d, poly), error = function(e) NULL)
  if (is.null(assoc)) return(echec("rattachement_impossible", info_cat))
  qualite <- list(
    n_total = as.integer(assoc$n_total),
    n_ok = as.integer(assoc$n_ok),
    n_ko = as.integer(assoc$n_ko),
    exemples_ko = as.character(assoc$exemples_ko)
  )
  if (assoc$n_ok == 0) {
    return(echec("aucune_region", c(info_cat, qualite)))
  }

  regions <- tryCatch(
    profil_agreger_regions(assoc$d, ids, cat_res$calculs, poly),
    error = function(e) NULL
  )
  if (is.null(regions) || nrow(regions) == 0) {
    return(echec("agregation_impossible", c(info_cat, qualite)))
  }
  regions_all <- profil_centroides_regions(poly)
  regions_sans_donnees <- setdiff(as.character(regions_all$NAME_1),
                                  as.character(regions$NAME_1))

  poly_df <- profil_sf_vers_df(poly, "GID_1", prefix = "p")
  boundary_df <- NULL
  tryCatch({
    u <- suppressWarnings(sf::st_union(sf::st_geometry(poly)))
    if (!is.null(u)) {
      bsf <- sf::st_sf(id = "b", geometry = u)
      boundary_df <- profil_sf_vers_df(bsf, NULL, prefix = "b")
    }
  }, error = function(e) NULL)

  monde <- tryCatch(charger_polygones_gadm(1), error = function(e) NULL)
  vres <- tryCatch(profil_preparer_voisins(poly, monde),
                   error = function(e) list(voisins = NULL, bbox = NULL))
  voisins_df <- profil_sf_vers_df(vres$voisins, NULL, prefix = "v")
  voisins_labels <- data.frame(nom = character(0), lon = numeric(0),
                               lat = numeric(0), stringsAsFactors = FALSE)
  if (!is.null(vres$voisins) && nrow(vres$voisins) > 0) {
    vv <- vres$voisins
    codes_v <- unique(as.character(vv$GID_0))
    codes_v <- codes_v[!is.na(codes_v)]
    labs <- lapply(codes_v, function(g0) {
      sub <- vv[as.character(vv$GID_0) == g0, , drop = FALSE]
      pt <- tryCatch({
        u <- suppressWarnings(sf::st_union(sf::st_geometry(sub)))
        ps <- suppressWarnings(sf::st_point_on_surface(u))
        cc <- sf::st_coordinates(ps)
        if (is.null(dim(cc))) cc <- matrix(cc, ncol = 2)
        c(as.numeric(cc[1, 1]), as.numeric(cc[1, 2]))
      }, error = function(e) {
        b <- tryCatch(sf::st_bbox(sub), error = function(e2) NULL)
        if (is.null(b)) c(NA_real_, NA_real_) else
          c(mean(c(b[["xmin"]], b[["xmax"]])), mean(c(b[["ymin"]], b[["ymax"]])))
      })
      nom <- as.character(sub$COUNTRY[1] %||% g0)
      data.frame(nom = profil_nom_pays(nom), lon = pt[1], lat = pt[2],
                 stringsAsFactors = FALSE)
    })
    if (length(labs)) {
      voisins_labels <- do.call(rbind, labs)
      voisins_labels <- voisins_labels[!is.na(voisins_labels$lon) &
                                         !is.na(voisins_labels$lat), , drop = FALSE]
    }
  }

  bb <- tryCatch(sf::st_bbox(poly), error = function(e) NULL)
  bbox <- if (!is.null(bb)) {
    c(xmin = as.numeric(bb[["xmin"]]), xmax = as.numeric(bb[["xmax"]]),
      ymin = as.numeric(bb[["ymin"]]), ymax = as.numeric(bb[["ymax"]]))
  } else NULL
  nom_gadm <- ""
  if ("COUNTRY" %in% names(poly) && nrow(poly) > 0) {
    v <- as.character(poly$COUNTRY)[1]
    if (!is.na(v) && nzchar(v)) nom_gadm <- v
  }
  if (!nzchar(nom_gadm)) {
    idxp <- tryCatch(profil_pays_index(), error = function(e) NULL)
    if (!is.null(idxp) && nrow(idxp) > 0) {
      i <- match(pays_code, idxp$code)
      if (!is.na(i)) nom_gadm <- as.character(idxp$nom[i])
    }
    if (!nzchar(nom_gadm)) nom_gadm <- pays_code
  }

  c(list(
    ok = TRUE, raison = NULL, pays_code = pays_code,
    pays_nom = nom_gadm, pays_nom_fr = profil_nom_pays(nom_gadm),
    catalogue = cat_res$catalogue,
    type_donnees = cat_res$type_donnees, unite_obs = cat_res$unite_obs,
    date = Sys.Date(),
    regions = regions,
    regions_all = regions_all,
    regions_sans_donnees = regions_sans_donnees,
    poly_df = poly_df, boundary_df = boundary_df,
    voisins_df = voisins_df, voisins_labels = voisins_labels,
    bbox = bbox
  ), qualite)
}
