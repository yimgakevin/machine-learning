# ╔══════════════════════════════════════════════════════════════════════════════╗
# ║  audit_store.R — Journal d'audit persistant et inviolable                   ║
# ║  JSON Lines + chaîne de hachage SHA-256 (append-only)                       ║
# ╚══════════════════════════════════════════════════════════════════════════════╝

# Chemin du journal. Peut être surchargé par NUTRIANALYSE_AUDIT_FILE.
audit_default_path <- function() {
  p <- Sys.getenv("NUTRIANALYSE_AUDIT_FILE", "")
  if (nzchar(p)) return(path.expand(p))
  file.path("logs", "audit.jsonl")
}

.audit_or <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

.audit_chr <- function(x, default = "") {
  x <- .audit_or(x, default)
  as.character(x)[1]
}

audit_normalize_timestamp <- function(ts = Sys.time()) {
  if (inherits(ts, "POSIXt")) {
    format(ts, "%Y-%m-%dT%H:%M:%OS3%z", tz = "UTC")
  } else {
    as.character(ts)[1]
  }
}

# Charge utile canonique : un ordre de champs fixe est indispensable pour que
# la vérification de la chaîne de hachage soit reproductible.
audit_entry_payload <- function(entry) {
  list(
    timestamp   = audit_normalize_timestamp(.audit_or(entry$timestamp, Sys.time())),
    session_id  = .audit_chr(entry$session_id, ""),
    user        = .audit_chr(entry$user, "anonyme"),
    action      = .audit_chr(entry$action, "other"),
    module      = .audit_chr(entry$module, "Système"),
    details     = nutri_redact_secrets(.audit_chr(entry$details, ""), max_chars = 1000L),
    app_version = .audit_chr(entry$app_version, "2.0")
  )
}

audit_canonical_json <- function(x) {
  jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA,
                   pretty = FALSE)
}

audit_hash_payload <- function(payload, prev_hash = "") {
  digest::digest(
    paste0(.audit_chr(prev_hash, ""), "|", audit_canonical_json(payload)),
    algo = "sha256", serialize = FALSE
  )
}

.audit_last_hash <- function(path) {
  if (!file.exists(path) || file.info(path)$size == 0) return("")
  lignes <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lignes <- lignes[nzchar(lignes)]
  if (length(lignes) == 0) return("")
  dernier <- tryCatch(
    jsonlite::fromJSON(tail(lignes, 1), simplifyVector = FALSE),
    error = function(e) NULL
  )
  if (is.null(dernier) || is.null(dernier$hash)) return("")
  as.character(dernier$hash)[1]
}

# Ajoute une entrée et retourne l'entrée complète (avec prev_hash et hash).
audit_append <- function(entry, path = audit_default_path(),
                         user = NULL, session_id = NULL) {
  path <- path.expand(path)
  dossier <- dirname(path)
  if (!dir.exists(dossier)) {
    dir.create(dossier, recursive = TRUE, showWarnings = FALSE)
  }

  entry$user <- .audit_or(user, entry$user)
  entry$session_id <- .audit_or(session_id, entry$session_id)
  payload <- audit_entry_payload(entry)
  prev_hash <- .audit_last_hash(path)
  hash <- audit_hash_payload(payload, prev_hash)

  complet <- c(payload, list(prev_hash = prev_hash, hash = hash))
  ligne <- as.character(audit_canonical_json(complet))

  con <- file(path, open = "a", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  writeLines(ligne, con, useBytes = TRUE)

  invisible(complet)
}

.audit_empty_df <- function() {
  data.frame(
    line_no = integer(0), timestamp = character(0), session_id = character(0),
    user = character(0), action = character(0), module = character(0),
    details = character(0), app_version = character(0),
    prev_hash = character(0), hash = character(0),
    parse_error = character(0), stringsAsFactors = FALSE
  )
}

# Lit le journal. Les lignes corrompues sont conservées avec parse_error afin
# que la vérification d'intégrité puisse signaler la corruption.
audit_read <- function(path = audit_default_path(), max_entries = NULL) {
  path <- path.expand(path)
  if (!file.exists(path)) return(.audit_empty_df())

  lignes <- readLines(path, warn = FALSE, encoding = "UTF-8")
  lignes <- lignes[nzchar(lignes)]
  if (length(lignes) == 0) return(.audit_empty_df())

  entrees <- lapply(seq_along(lignes), function(i) {
    obj <- tryCatch(
      jsonlite::fromJSON(lignes[[i]], simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (is.null(obj)) {
      return(data.frame(
        line_no = i, timestamp = NA_character_, session_id = NA_character_,
        user = NA_character_, action = NA_character_, module = NA_character_,
        details = NA_character_, app_version = NA_character_,
        prev_hash = NA_character_, hash = NA_character_,
        parse_error = "JSON invalide", stringsAsFactors = FALSE
      ))
    }
    data.frame(
      line_no = i,
      timestamp = .audit_chr(obj$timestamp, NA_character_),
      session_id = .audit_chr(obj$session_id, NA_character_),
      user = .audit_chr(obj$user, NA_character_),
      action = .audit_chr(obj$action, NA_character_),
      module = .audit_chr(obj$module, NA_character_),
      details = .audit_chr(obj$details, NA_character_),
      app_version = .audit_chr(obj$app_version, NA_character_),
      prev_hash = .audit_chr(obj$prev_hash, NA_character_),
      hash = .audit_chr(obj$hash, NA_character_),
      parse_error = NA_character_,
      stringsAsFactors = FALSE
    )
  })

  df <- do.call(rbind, entrees)
  if (!is.null(max_entries) && nrow(df) > max_entries) {
    df <- utils::tail(df, max_entries)
  }
  rownames(df) <- NULL
  df
}

# Vérifie la chaîne : chaque hash doit correspondre au contenu et au hash
# précédent. Retourne ok, n, first_bad et un message exploitable en UI.
audit_verify <- function(path = audit_default_path()) {
  df <- audit_read(path)
  if (nrow(df) == 0) {
    return(list(ok = TRUE, n = 0L, first_bad = NA_integer_,
                message = "Journal vide ou absent."))
  }

  precedent <- ""
  for (i in seq_len(nrow(df))) {
    e <- df[i, ]
    if (!is.na(e$parse_error)) {
      return(list(ok = FALSE, n = nrow(df), first_bad = i,
                  message = paste0("Ligne ", i, " illisible : ", e$parse_error, ".")))
    }
    if (!identical(e$prev_hash, precedent)) {
      return(list(ok = FALSE, n = nrow(df), first_bad = i,
                  message = paste0("Chaîne rompue à la ligne ", i,
                                   " : prev_hash ne correspond pas.")))
    }
    payload <- list(
      timestamp = e$timestamp,
      session_id = e$session_id,
      user = e$user,
      action = e$action,
      module = e$module,
      details = e$details,
      app_version = e$app_version
    )
    attendu <- audit_hash_payload(payload, e$prev_hash)
    if (!identical(tolower(attendu), tolower(e$hash))) {
      return(list(ok = FALSE, n = nrow(df), first_bad = i,
                  message = paste0("Hash invalide à la ligne ", i,
                                   " : le contenu a été modifié.")))
    }
    precedent <- e$hash
  }

  list(ok = TRUE, n = nrow(df), first_bad = NA_integer_,
       message = paste0("Chaîne d'audit valide (", nrow(df), " entrées)."))
}

# Dernières entrées, pratiques pour l'UI.
audit_tail <- function(path = audit_default_path(), n = 200L) {
  audit_read(path, max_entries = n)
}
