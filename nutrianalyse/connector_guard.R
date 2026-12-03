# ╔══════════════════════════════════════════════════════════════════════════════╗
# ║  connector_guard.R — Garde-fous des connecteurs et du SQL                   ║
# ║  Rédaction des secrets | URL HTTPS | Analyse statique des requêtes SQL     ║
# ╚══════════════════════════════════════════════════════════════════════════════╝

# ── Rédaction des secrets dans les messages, journaux et audits ──────────────
# Ne jamais journaliser un token, un mot de passe ou une clé API en clair.
nutri_redact_secrets <- function(x, max_chars = 2000L) {
  x <- as.character(x)
  if (length(x) == 0) return(character(0))

  # Identifiants dans une URL (https://user:pass@host)
  x <- gsub("(?i)(https?://[^:/\\s]+:)[^@\\s]+@", "\\1[REDACTED]@", x, perl = TRUE)
  # En-têtes et paramètres nommés
  x <- gsub(
    "(?i)\\b(token|api[_-]?key|password|passwd|pwd|secret|client[_-]?secret)\\b\\s*[:=]\\s*[\"']?[^\\s,;\"'&]+",
    "\\1=[REDACTED]", x, perl = TRUE
  )
  x <- gsub("(?i)\\bBearer\\s+[A-Za-z0-9._~+/=-]+", "Bearer [REDACTED]", x, perl = TRUE)
  # Clés Google API
  x <- gsub("AIza[0-9A-Za-z_-]{20,}", "[REDACTED_API_KEY]", x, perl = TRUE)

  if (!is.null(max_chars) && !is.na(max_chars)) {
    trop <- !is.na(x) & nchar(x) > max_chars
    x[trop] <- paste0(substr(x[trop], 1L, max_chars), "...")
  }
  x
}

# ── Normalisation et sécurisation des URL de connecteurs ─────────────────────
# - ajoute https:// si le schéma manque ;
# - refuse les schémas autres que http(s) ;
# - force HTTPS pour tout hôte distant ;
# - tolère http:// uniquement pour localhost / 127.0.0.1 / ::1.
connector_normalize_url <- function(url, allow_local_http = TRUE) {
  u <- trimws(as.character(url)[1])
  if (is.na(u) || !nzchar(u)) stop("URL vide.")

  if (!grepl("^[A-Za-z][A-Za-z0-9+.-]*://", u)) {
    u <- paste0("https://", u)
  }

  scheme <- tolower(sub("://.*$", "", u))
  if (!scheme %in% c("http", "https")) {
    stop("Seuls les schémas http:// et https:// sont acceptés.")
  }

  host <- sub("^[A-Za-z][A-Za-z0-9+.-]*://", "", u)
  host <- sub("[:/?#].*$", "", host)
  host <- tolower(gsub("^\\[|\\]$", "", host))

  local <- host %in% c("localhost", "127.0.0.1", "::1")
  upgraded <- FALSE
  if (scheme == "http" && !(isTRUE(allow_local_http) && local)) {
    u <- sub("^http://", "https://", u, ignore.case = TRUE)
    scheme <- "https"
    upgraded <- TRUE
  }

  list(
    url = sub("/+$", "", u),
    scheme = scheme,
    host = host,
    local = local,
    upgraded = upgraded
  )
}

# ── Analyse statique du SQL ──────────────────────────────────────────────────
# Remplace le contenu des chaînes et des commentaires par des espaces afin que
# les mots-clés présents dans les données ne soient pas pris pour des commandes.
sql_strip_literals <- function(sql) {
  s <- paste(as.character(sql), collapse = "\n")
  if (!nzchar(s)) return("")

  ch <- strsplit(s, "", fixed = TRUE)[[1]]
  n <- length(ch)
  out <- ch
  state <- "normal"
  i <- 1L

  while (i <= n) {
    c1 <- ch[i]
    c2 <- if (i < n) ch[i + 1L] else ""

    if (state == "normal") {
      if (c1 == "'") {
        state <- "single"; out[i] <- "'"
      } else if (c1 == "\"") {
        state <- "double"; out[i] <- "\""
      } else if (c1 == "`") {
        state <- "backtick"; out[i] <- "`"
      } else if (c1 == "[") {
        state <- "bracket"; out[i] <- "["
      } else if (c1 == "-" && c2 == "-") {
        state <- "line"; out[i] <- " "; out[i + 1L] <- " "; i <- i + 1L
      } else if (c1 == "/" && c2 == "*") {
        state <- "block"; out[i] <- " "; out[i + 1L] <- " "; i <- i + 1L
      } else {
        out[i] <- c1
      }
    } else if (state == "single") {
      if (c1 == "'" && c2 == "'") {
        out[i] <- " "; out[i + 1L] <- " "; i <- i + 1L
      } else if (c1 == "'") {
        state <- "normal"; out[i] <- "'"
      } else {
        out[i] <- " "
      }
    } else if (state == "double") {
      if (c1 == "\"" && c2 == "\"") {
        out[i] <- " "; out[i + 1L] <- " "; i <- i + 1L
      } else if (c1 == "\"") {
        state <- "normal"; out[i] <- "\""
      } else {
        out[i] <- " "
      }
    } else if (state == "backtick") {
      if (c1 == "`") { state <- "normal"; out[i] <- "`" } else out[i] <- " "
    } else if (state == "bracket") {
      if (c1 == "]") { state <- "normal"; out[i] <- "]" } else out[i] <- " "
    } else if (state == "line") {
      if (c1 == "\n") { state <- "normal"; out[i] <- "\n" } else out[i] <- " "
    } else if (state == "block") {
      if (c1 == "*" && c2 == "/") {
        state <- "normal"; out[i] <- " "; out[i + 1L] <- " "; i <- i + 1L
      } else {
        out[i] <- " "
      }
    }
    i <- i + 1L
  }
  paste(out, collapse = "")
}

sql_statements <- function(sql) {
  s <- sql_strip_literals(sql)
  parts <- trimws(strsplit(s, ";", fixed = TRUE)[[1]])
  parts[nzchar(parts)]
}

sql_first_keyword <- function(statement) {
  kw <- sub("^[\\s\\(]*([A-Za-z]+).*$", "\\1", statement, perl = TRUE)
  toupper(kw)
}

sql_danger_keywords <- function() {
  c("INSERT", "UPDATE", "DELETE", "DROP", "TRUNCATE", "ALTER", "CREATE",
    "REPLACE", "MERGE", "GRANT", "REVOKE", "ATTACH", "DETACH", "VACUUM",
    "REINDEX", "COPY", "CALL", "EXEC", "EXECUTE", "LOAD", "SET", "PRAGMA",
    "INTO")
}

# Retourne une liste :
#   ok            : la requête peut être exécutée telle quelle ;
#   needs_confirm : en mode écriture, une confirmation explicite est requise ;
#   reasons       : explications lisibles ;
#   statements    : instructions détectées ;
#   type          : type de la première instruction (ou MULTI).
sql_guard <- function(sql, allow_write = FALSE) {
  stmts <- sql_statements(sql)
  if (length(stmts) == 0) {
    return(list(ok = FALSE, needs_confirm = FALSE,
                reasons = "Requête vide.", statements = character(0),
                type = "EMPTY"))
  }

  stripped <- sql_strip_literals(sql)
  danger <- sql_danger_keywords()
  hits <- unique(toupper(regmatches(
    stripped,
    gregexpr(paste0("\\b(", paste(danger, collapse = "|"), ")\\b"),
             stripped, ignore.case = TRUE, perl = TRUE)
  )[[1]]))
  hits <- hits[nzchar(hits)]
  first <- vapply(stmts, sql_first_keyword, character(1))
  type <- if (length(stmts) > 1) "MULTI" else first[[1]]

  if (!isTRUE(allow_write)) {
    reasons <- character(0)
    bad <- setdiff(unique(first), c("SELECT", "WITH", "SHOW", "DESCRIBE", "DESC", "EXPLAIN"))
    if (length(bad) > 0) {
      reasons <- c(reasons, paste0(
        "Instruction non autorisée en lecture seule : ",
        paste(bad, collapse = ", "), "."
      ))
    }
    if (length(hits) > 0) {
      reasons <- c(reasons, paste0(
        "Mot-clé d'écriture détecté : ", paste(hits, collapse = ", "), "."
      ))
    }
    if (length(stmts) > 1) {
      reasons <- c(reasons, "Plusieurs instructions SQL ne sont pas autorisées en lecture seule.")
    }
    return(list(
      ok = length(reasons) == 0,
      needs_confirm = FALSE,
      reasons = unique(reasons),
      statements = stmts,
      type = type
    ))
  }

  reasons <- character(0)
  if (length(stmts) > 1) {
    reasons <- c(reasons, "Plusieurs instructions SQL : vérifiez chaque instruction.")
  }
  for (k in seq_along(stmts)) {
    kw <- first[[k]]
    body <- stmts[[k]]
    if (kw %in% c("DELETE", "UPDATE") &&
        !grepl("\\bWHERE\\b", body, ignore.case = TRUE, perl = TRUE)) {
      reasons <- c(reasons, paste0(kw, " sans clause WHERE."))
    }
    if (kw %in% c("DROP", "TRUNCATE", "ALTER", "GRANT", "REVOKE",
                  "ATTACH", "DETACH", "VACUUM", "REINDEX")) {
      reasons <- c(reasons, paste0("Instruction destructrice : ", kw, "."))
    }
  }
  if (length(hits) > 0 &&
      any(hits %in% c("DROP", "TRUNCATE", "ALTER", "ATTACH", "DETACH"))) {
    reasons <- c(reasons, paste0(
      "Mot-clé destructeur détecté : ",
      paste(intersect(hits, c("DROP", "TRUNCATE", "ALTER", "ATTACH", "DETACH")),
            collapse = ", "), "."
    ))
  }

  list(
    ok = TRUE,
    needs_confirm = length(reasons) > 0,
    reasons = unique(reasons),
    statements = stmts,
    type = type
  )
}

# ── Journalisation d'audit tolérante aux pannes ──────────────────────────────
# Un connecteur ne doit jamais échouer parce que le journal d'audit est
# indisponible. Les détails sont toujours rédigés avant écriture.
connector_audit <- function(audit_log, action, module, details) {
  if (!is.function(audit_log)) return(invisible(FALSE))
  tryCatch({
    audit_log(list(
      timestamp = Sys.time(),
      action = action,
      module = module,
      details = nutri_redact_secrets(details)
    ))
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}
