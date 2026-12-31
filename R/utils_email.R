# =============================================================================
# R/utils_email.R
# Envoi d'e-mails (SMTP) : validation, configuration, pièces jointes,
# corps HTML récapitulatif des résultats
# Malaria AI Decision System
# =============================================================================

# Valeur de repli sans dépendre de %||% (chargement autonome en test)
.e_val <- function(x, def = "") {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) def else x
}

#' Échapper une chaîne pour insertion dans du HTML
.html_echapper <- function(x) {
  x <- as.character(.e_val(x, ""))
  x[is.na(x)] <- ""
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x
}

#' Validation syntaxique d'une adresse e-mail
.email_valide <- function(x) {
  if (length(x) == 0) return(logical(0))
  x <- trimws(as.character(x))
  !is.na(x) & nzchar(x) &
    grepl("^[^@[:space:]]+@[^@[:space:]]+[.][a-zA-Z]{2,}$", x)
}

#' Découper une saisie de destinataires (lignes, virgules, points-virgules)
parser_destinataires <- function(txt) {
  if (is.null(txt) || length(txt) == 0) return(character(0))
  txt <- paste(as.character(txt), collapse = "\n")
  txt <- gsub("\r", "\n", txt, fixed = TRUE)
  parties <- unlist(strsplit(txt, "[[:space:],;]+"))
  parties <- trimws(parties)
  unique(parties[nzchar(parties)])
}

#' Valider une liste de destinataires ; renvoie un vecteur ou lève une erreur
valider_destinataires <- function(txt) {
  dest <- parser_destinataires(txt)
  if (length(dest) == 0) {
    stop("Aucun destinataire renseigné.", call. = FALSE)
  }
  invalides <- dest[!.email_valide(dest)]
  if (length(invalides) > 0) {
    stop("Adresse(s) e-mail invalide(s) : ", paste(invalides, collapse = ", "),
         call. = FALSE)
  }
  dest
}

#' Normaliser le mode de sécurité SMTP : "starttls", "ssl" ou "aucune"
.resoudre_securite <- function(securite = NULL, port = 587L) {
  s <- tolower(trimws(as.character(.e_val(securite, ""))))
  if (!s %in% c("starttls", "tls", "ssl", "aucune", "none")) {
    p <- suppressWarnings(as.integer(.e_val(port, 587L)))
    s <- if (!is.na(p) && p == 465L) "ssl" else "starttls"
  }
  if (s %in% c("aucune", "none")) "aucune" else if (s == "ssl") "ssl" else "starttls"
}

#' Configuration SMTP issue des variables d'environnement
config_smtp_env <- function() {
  host <- trimws(Sys.getenv("MALARIA_SMTP_HOST", ""))
  port <- suppressWarnings(as.integer(Sys.getenv("MALARIA_SMTP_PORT", "")))
  if (is.na(port) || port < 1L || port > 65535L) port <- 587L
  securite <- .resoudre_securite(Sys.getenv("MALARIA_SMTP_SECURITE", ""), port)
  list(
    host = host,
    port = port,
    user = Sys.getenv("MALARIA_SMTP_USER", ""),
    pass = Sys.getenv("MALARIA_SMTP_PASS", ""),
    from = trimws(Sys.getenv("MALARIA_SMTP_FROM", "")),
    securite = securite,
    source = if (nzchar(host)) "env" else ""
  )
}

#' Normaliser une configuration SMTP ; NULL si le serveur est absent
config_smtp_normaliser <- function(cfg) {
  if (!is.list(cfg) ||
      !nzchar(trimws(as.character(.e_val(cfg$host, ""))))) {
    return(NULL)
  }
  port <- suppressWarnings(as.integer(.e_val(cfg$port, 587L)))
  if (is.na(port) || port < 1L || port > 65535L) port <- 587L
  securite <- .resoudre_securite(.e_val(cfg$securite, ""), port)
  # Apache Commons Email (mailR) impose le port SMTPS 465 quand ssl = TRUE
  if (identical(securite, "ssl")) port <- 465L
  list(
    host = trimws(as.character(.e_val(cfg$host, ""))),
    port = port,
    user = as.character(.e_val(cfg$user, "")),
    pass = as.character(.e_val(cfg$pass, "")),
    from = trimws(as.character(.e_val(cfg$from, ""))),
    securite = securite,
    source = as.character(.e_val(cfg$source, "session"))
  )
}

#' Configuration SMTP effective : session (rv_global$smtp_config) puis env
config_smtp_effective <- function(rv_global = NULL) {
  cfg <- NULL
  if (!is.null(rv_global)) {
    cfg <- tryCatch(rv_global$smtp_config, error = function(e) NULL)
  }
  cfg <- config_smtp_normaliser(cfg)
  if (is.null(cfg)) cfg <- config_smtp_normaliser(config_smtp_env())
  cfg
}

# Message d'erreur Java/mailR lisible (sans pile d'exceptions complète)
.message_erreur_email <- function(e) {
  msg <- tryCatch(conditionMessage(e), error = function(...) "erreur inconnue")
  lignes <- trimws(strsplit(msg, "\\r?\\n")[[1]])
  lignes <- lignes[nzchar(lignes)]
  interessantes <- grep(
    paste("EmailException|Authentication|Couldn't connect|Connection refused",
          "UnknownHost|ConnectException|Timed out|timeout|invalide|invalid",
          "failed|Missing|required|pièce|introuvable", sep = "|"),
    lignes, value = TRUE, ignore.case = TRUE
  )
  if (length(interessantes)) {
    paste(unique(utils::head(interessantes, 3)), collapse = " | ")
  } else if (length(lignes)) {
    utils::head(lignes, 1)
  } else {
    "erreur inconnue"
  }
}

#' Envoyer un e-mail HTML via SMTP (mailR)
#'
#' @param destinataires Vecteur d'adresses ou texte (une par ligne / virgules)
#' @param sujet Objet du message
#' @param corps Corps HTML
#' @param smtp_host Serveur SMTP
#' @param smtp_port Port SMTP (587 par défaut ; 465 imposé en mode ssl)
#' @param smtp_user Utilisateur SMTP (vide si relais sans authentification)
#' @param smtp_pass Mot de passe SMTP
#' @param from Expéditeur (par défaut : smtp_user)
#' @param pieces_jointes Chemins de fichiers à joindre (optionnel)
#' @param securite "starttls" (défaut), "ssl" ou "aucune"
#' @param authenticate TRUE/FALSE ; NULL = automatique selon user/pass
#' @param timeout Délai réseau en millisecondes
#' @param debug Active le débogage JavaMail
#' @return TRUE invisible en cas de succès ; erreur explicite sinon
envoyer_email <- function(destinataires, sujet, corps,
                          smtp_host, smtp_port = 587L,
                          smtp_user = "", smtp_pass = "",
                          from = NULL, pieces_jointes = NULL,
                          securite = NULL, authenticate = NULL,
                          timeout = 30000, debug = FALSE) {
  if (!requireNamespace("mailR", quietly = TRUE)) {
    stop("Le package mailR n'est pas installé : impossible d'envoyer l'e-mail.",
         call. = FALSE)
  }

  dest <- valider_destinataires(destinataires)

  sujet <- trimws(as.character(.e_val(sujet, "")))
  if (!nzchar(sujet)) stop("Objet de l'e-mail manquant.", call. = FALSE)

  from_txt <- trimws(as.character(.e_val(from, "")))
  if (!nzchar(from_txt)) from_txt <- trimws(as.character(.e_val(smtp_user, "")))
  if (!nzchar(from_txt)) {
    stop("Expéditeur (From) manquant : renseignez l'utilisateur SMTP ou l'expéditeur.",
         call. = FALSE)
  }
  if (!isTRUE(.email_valide(from_txt)[1])) {
    stop("Adresse expéditrice invalide : ", from_txt, call. = FALSE)
  }

  host <- trimws(as.character(.e_val(smtp_host, "")))
  if (!nzchar(host)) stop("Serveur SMTP manquant.", call. = FALSE)

  port <- suppressWarnings(as.integer(.e_val(smtp_port, 587L)))
  if (is.na(port) || port < 1L || port > 65535L) {
    stop("Port SMTP invalide.", call. = FALSE)
  }

  securite <- .resoudre_securite(securite, port)
  if (identical(securite, "ssl")) port <- 465L

  user <- as.character(.e_val(smtp_user, ""))
  pass <- as.character(.e_val(smtp_pass, ""))
  if (is.null(authenticate)) authenticate <- nzchar(user) || nzchar(pass)
  if (isTRUE(authenticate) && (!nzchar(user) || !nzchar(pass))) {
    stop("Utilisateur et mot de passe SMTP requis pour l'authentification.",
         call. = FALSE)
  }

  smtp <- list(host.name = host, port = port)
  if (identical(securite, "ssl")) smtp$ssl <- TRUE
  if (identical(securite, "starttls")) smtp$tls <- TRUE
  if (isTRUE(authenticate)) {
    smtp$user.name <- user
    smtp$passwd <- pass
  }

  pieces <- NULL
  if (!is.null(pieces_jointes) && length(pieces_jointes) > 0) {
    pieces <- as.character(pieces_jointes)
    if (!all(nzchar(pieces)) || !all(file.exists(pieces))) {
      stop("Pièce(s) jointe(s) introuvable(s).", call. = FALSE)
    }
  }

  corps <- paste(as.character(.e_val(corps, "")), collapse = "\n")
  args <- list(
    from = from_txt,
    to = dest,
    subject = sujet,
    body = corps,
    encoding = "utf-8",
    html = TRUE,
    smtp = smtp,
    authenticate = isTRUE(authenticate),
    timeout = timeout,
    send = TRUE,
    debug = isTRUE(debug)
  )
  if (!is.null(pieces)) {
    args$attach.files <- pieces
    args$file.names <- basename(pieces)
  }

  tryCatch(
    do.call(mailR::send.mail, args),
    error = function(e) {
      stop("Échec de l'envoi SMTP (", host, ":", port, ") : ",
           .message_erreur_email(e), call. = FALSE)
    }
  )
  invisible(TRUE)
}

# -----------------------------------------------------------------------------
# Corps HTML récapitulatif des résultats (e-mail « résultats » / rapport)
# -----------------------------------------------------------------------------

.fmt_email_num <- function(x, suffix = "", digits = 0) {
  if (is.null(x) || length(x) != 1 || is.na(x) || !is.numeric(x)) return("N/D")
  paste0(formatC(as.numeric(x), format = "f", digits = digits,
                 big.mark = " ", decimal.mark = ","), suffix)
}

.fmt_email_variation <- function(x) {
  if (is.null(x) || length(x) != 1 || is.na(x) || !is.numeric(x)) {
    return("non calculable")
  }
  paste0(if (x > 0) "+" else "",
         formatC(as.numeric(x), format = "f", digits = 1, decimal.mark = ","),
         " %")
}

.fmt_email_date <- function(x) {
  d <- tryCatch(as.Date(x), error = function(e) NA)
  if (length(d) != 1 || is.na(d)) "N/D" else format(d, "%d/%m/%Y")
}

#' Construire le corps HTML d'un e-mail de résultats (KPI, comparaison,
#' districts, alertes). Aucune valeur manquante n'est remplacée par 0 : « N/D ».
.construire_corps_resultats <- function(titre, institution = "", auteur = "",
                                        dd = NULL, df_ = NULL,
                                        kp = NULL, comparaison = NULL,
                                        d = NULL, al = NULL,
                                        col_cas = "cas_confirmes",
                                        col_dec = "deces",
                                        col_tpr = "tpr",
                                        col_dist = "district_nom",
                                        note = NULL) {
  esc <- .html_echapper
  somme_na <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    if (length(x) == 0 || all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  }
  th <- function(txt) paste0(
    '<th style="text-align:left;background:#173340;color:#ffffff;',
    'padding:7px 9px;font-size:12px;">', esc(txt), "</th>")
  td <- function(txt) paste0(
    '<td style="border:1px solid #d5d8dc;padding:6px 9px;font-size:13px;">',
    esc(txt), "</td>")

  h <- c(
    "<!DOCTYPE html>",
    '<html lang="fr"><head><meta charset="utf-8">',
    "<title>", esc(titre), "</title></head>",
    '<body style="font-family:Segoe UI,Helvetica,Arial,sans-serif;color:#222;',
    'margin:0;padding:0;background:#f5f6f8;">',
    '<div style="max-width:860px;margin:0 auto;padding:24px;background:#ffffff;">',
    '<div style="background:#173340;color:#ffffff;padding:20px 24px;',
    'border-radius:6px;">',
    '<h1 style="margin:0;font-size:21px;">', esc(titre), "</h1>"
  )
  inst <- trimws(as.character(.e_val(institution, "")))
  aut <- trimws(as.character(.e_val(auteur, "")))
  if (nzchar(inst) || nzchar(aut)) {
    h <- c(h, paste0(
      '<p style="margin:6px 0 0;opacity:.85;font-size:13px;">',
      esc(inst), if (nzchar(inst) && nzchar(aut)) " — " else "",
      esc(aut), "</p>"))
  }
  h <- c(h, paste0(
    '<p style="margin:4px 0 0;opacity:.75;font-size:12px;">Période : ',
    .fmt_email_date(dd), " → ", .fmt_email_date(df_),
    " | Généré le ", format(Sys.time(), "%d/%m/%Y %H:%M"), "</p>",
    "</div>"))

  note_txt <- paste(as.character(.e_val(note, "")), collapse = " ")
  if (nzchar(trimws(note_txt))) {
    h <- c(h, paste0(
      '<p style="background:#eef6fb;border-left:4px solid #2b8cbe;',
      'padding:10px 12px;margin:16px 0;font-size:13px;">',
      esc(note_txt), "</p>"))
  }

  # ── Indicateurs clés ──────────────────────────────────────────────────
  h <- c(h, '<h2 style="font-size:16px;color:#173340;margin:22px 0 8px;">',
         "Indicateurs clés</h2>")
  if (is.null(kp) || !is.list(kp)) {
    h <- c(h, '<p style="color:#666;font-size:13px;">',
           "Indicateurs clés non disponibles (données ou mappage manquant).</p>")
  } else {
    lignes <- list(
      c("Cas confirmés", .fmt_email_num(kp$cas)),
      c("Décès", .fmt_email_num(kp$deces)),
      c("Hospitalisations", .fmt_email_num(kp$hosp)),
      c("TPR moyen", .fmt_email_num(kp$tpr, " %", 1)),
      c("Létalité (CFR)", .fmt_email_num(kp$cfr, " %", 2)),
      c("Districts touchés", .fmt_email_num(kp$districts)),
      c("Alertes actives", .fmt_email_num(kp$n_alertes))
    )
    h <- c(h, '<table style="border-collapse:collapse;width:100%;">',
           "<tr>", th("Indicateur"), th("Valeur"), "</tr>")
    for (l in lignes) {
      h <- c(h, paste0("<tr>", td(l[1]), td(l[2]), "</tr>"))
    }
    h <- c(h, "</table>")
  }

  # ── Comparaison période courante / précédente ─────────────────────────
  if (is.list(comparaison) &&
      is.list(comparaison$cur) && is.list(comparaison$prec)) {
    h <- c(h, '<h2 style="font-size:16px;color:#173340;margin:22px 0 8px;">',
           "Comparaison avec la période précédente</h2>",
           paste0('<p style="font-size:12px;color:#555;margin:0 0 6px;">',
                  "Actuelle : ", esc(.e_val(comparaison$periode_cur, "N/D")),
                  " — Précédente : ",
                  esc(.e_val(comparaison$periode_prec, "N/D")), "</p>"),
           '<table style="border-collapse:collapse;width:100%;">',
           "<tr>", th("Indicateur"), th("Période actuelle"),
           th("Période précédente"), th("Variation"), "</tr>")
    comp_lignes <- list(
      c("Cas confirmés",
        .fmt_email_num(comparaison$cur$cas),
        .fmt_email_num(comparaison$prec$cas),
        .fmt_email_variation(comparaison$cas_change)),
      c("Décès",
        .fmt_email_num(comparaison$cur$deces),
        .fmt_email_num(comparaison$prec$deces),
        .fmt_email_variation(comparaison$deces_change)),
      c("Hospitalisations",
        .fmt_email_num(comparaison$cur$hop),
        .fmt_email_num(comparaison$prec$hop),
        .fmt_email_variation(comparaison$hop_change)),
      c("TPR (%)",
        .fmt_email_num(comparaison$cur$tpr, " %", 1),
        .fmt_email_num(comparaison$prec$tpr, " %", 1),
        "—")
    )
    for (l in comp_lignes) {
      h <- c(h, paste0("<tr>", td(l[1]), td(l[2]), td(l[3]), td(l[4]),
                       "</tr>"))
    }
    h <- c(h, "</table>")
  }

  # ── Répartition par district (10 premiers) ────────────────────────────
  if (is.data.frame(d) && nrow(d) > 0 &&
      all(c(col_dist, col_cas) %in% names(d))) {
    dist_v <- trimws(as.character(d[[col_dist]]))
    keep <- !is.na(dist_v) & nzchar(dist_v)
    if (any(keep)) {
      dk <- d[keep, , drop = FALSE]
      dist_v <- dist_v[keep]
      groupes <- split(seq_len(nrow(dk)), dist_v)
      lignes_d <- lapply(names(groupes), function(nm) {
        idx <- groupes[[nm]]
        cas <- somme_na(dk[[col_cas]][idx])
        dec <- if (col_dec %in% names(dk)) somme_na(dk[[col_dec]][idx]) else NA_real_
        tpr <- NA_real_
        if (col_tpr %in% names(dk)) {
          tv <- suppressWarnings(as.numeric(dk[[col_tpr]][idx]))
          if (length(tv) > 0 && any(!is.na(tv))) {
            tpr <- round(mean(tv, na.rm = TRUE) * 100, 1)
          }
        }
        data.frame(District = nm, Cas = cas, Deces = dec, TPR = tpr,
                   stringsAsFactors = FALSE)
      })
      top <- do.call(rbind, lignes_d)
      top <- top[order(is.na(top$Cas),
                       -ifelse(is.na(top$Cas), 0, top$Cas)), , drop = FALSE]
      top <- utils::head(top, 10)
      h <- c(h, '<h2 style="font-size:16px;color:#173340;margin:22px 0 8px;">',
             "Répartition par district (10 premiers)</h2>",
             '<table style="border-collapse:collapse;width:100%;">',
             "<tr>", th("District"), th("Cas confirmés"), th("Décès"),
             th("TPR moyen (%)"), "</tr>")
      for (i in seq_len(nrow(top))) {
        h <- c(h, paste0(
          "<tr>", td(top$District[i]),
          td(.fmt_email_num(top$Cas[i])),
          td(.fmt_email_num(top$Deces[i])),
          td(.fmt_email_num(top$TPR[i], " %", 1)),
          "</tr>"))
      }
      h <- c(h, "</table>")
    } else {
      h <- c(h, paste0(
        '<p style="color:#666;font-size:13px;">Répartition par district non ',
        "disponible (aucun district renseigné).</p>"))
    }
  } else {
    h <- c(h, paste0(
      '<p style="color:#666;font-size:13px;">Répartition par district non ',
      "disponible (colonnes requises absentes).</p>"))
  }

  # ── Alertes ───────────────────────────────────────────────────────────
  h <- c(h, '<h2 style="font-size:16px;color:#173340;margin:22px 0 8px;">',
         "Alertes</h2>")
  if (!is.data.frame(al)) {
    h <- c(h, '<p style="color:#666;font-size:13px;">Alertes non disponibles.</p>')
  } else if (nrow(al) == 0) {
    h <- c(h, '<p style="color:#555;font-size:13px;">',
           "Aucune alerte active enregistrée.</p>")
  } else {
    h <- c(h, paste0(
      '<p style="color:#b03a2e;font-weight:600;font-size:13px;">', nrow(al),
      " alerte(s) active(s) enregistrée(s). Détail disponible dans l'application.</p>"))
  }

  h <- c(h, paste0(
    '<p style="margin:24px 0 0;padding-top:12px;border-top:1px solid #e5e7eb;',
    'font-size:11px;color:#888;">E-mail généré automatiquement par Malaria AI ',
    "Decision System le ", format(Sys.time(), "%d/%m/%Y à %H:%M"),
    ". Les valeurs manquantes sont affichées « N/D ».</p>",
    "</div></body></html>"))
  paste(h, collapse = "\n")
}
