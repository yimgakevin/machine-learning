# ╔══════════════════════════════════════════════════════════════════════════════╗
# ║  geocode_client.R — Géocodage réel via OpenStreetMap / Nominatim           ║
# ║  Opt-in | cache local | limite de débit | aucune clé API                   ║
# ╚══════════════════════════════════════════════════════════════════════════════╝

geocode_cache_file <- function() {
  p <- Sys.getenv("NUTRIANALYSE_GEOCODE_CACHE", "")
  if (nzchar(p)) return(path.expand(p))
  file.path("cache", "geocode_cache.rds")
}

geocode_user_agent <- function() {
  contact <- Sys.getenv("NUTRIANALYSE_GEOCODE_CONTACT", "")
  if (!nzchar(contact)) {
    contact <- "https://github.com/yimgakevin/machine-learning"
  }
  paste0("NutriAnalysePro/2.0 (", contact, ")")
}

geocode_normalize_address <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- gsub("\\s+", " ", trimws(x))
  x
}

geocode_cache_key <- function(address) {
  tolower(geocode_normalize_address(address))
}

geocode_read_cache <- function(path = geocode_cache_file()) {
  path <- path.expand(path)
  if (!file.exists(path)) return(list())
  obj <- tryCatch(readRDS(path), error = function(e) NULL)
  if (!is.list(obj)) list() else obj
}

geocode_write_cache <- function(cache, path = geocode_cache_file()) {
  path <- path.expand(path)
  dossier <- dirname(path)
  if (!dir.exists(dossier)) {
    dir.create(dossier, recursive = TRUE, showWarnings = FALSE)
  }
  tryCatch({
    saveRDS(cache, path)
    invisible(TRUE)
  }, error = function(e) invisible(FALSE))
}

geocode_nominatim_transport <- function(address, timeout = 15,
                                        user_agent = geocode_user_agent()) {
  url <- "https://nominatim.openstreetmap.org/search"
  params <- list(q = address, format = "json", limit = 1, addressdetails = 0)

  if (requireNamespace("httr2", quietly = TRUE)) {
    req <- httr2::request(url)
    req <- httr2::req_url_query(req, !!!params)
    req <- httr2::req_user_agent(req, user_agent)
    req <- httr2::req_timeout(req, timeout)
    req <- httr2::req_headers(req, Accept = "application/json")
    resp <- httr2::req_perform(req)
    httr2::resp_check_status(resp)
    txt <- httr2::resp_body_string(resp)
  } else if (requireNamespace("httr", quietly = TRUE)) {
    r <- httr::GET(url, query = params, httr::user_agent(user_agent),
                   httr::timeout(timeout), httr::accept_json())
    httr::stop_for_status(r)
    txt <- httr::content(r, "text", encoding = "UTF-8")
  } else {
    stop("Package httr2 ou httr requis pour le géocodage réel.")
  }

  parsed <- jsonlite::fromJSON(txt, simplifyVector = FALSE)
  if (length(parsed) == 0) {
    return(list(status = "not_found", lat = NA_real_, lon = NA_real_,
                display_name = NA_character_))
  }

  premier <- parsed[[1]]
  lat <- suppressWarnings(as.numeric(premier$lat))
  lon <- suppressWarnings(as.numeric(premier$lon))
  if (length(lat) != 1 || length(lon) != 1 ||
      is.na(lat) || is.na(lon) ||
      lat < -90 || lat > 90 || lon < -180 || lon > 180) {
    return(list(status = "error", lat = NA_real_, lon = NA_real_,
                display_name = premier$display_name %||% NA_character_,
                message = "Coordonnées renvoyées invalides."))
  }

  list(
    status = "ok",
    lat = lat,
    lon = lon,
    display_name = as.character(premier$display_name %||% "")[1]
  )
}

# Géocode une série d'adresses. `transport` est injectable pour les tests et
# doit accepter (address, timeout, user_agent) et retourner une liste avec
# status / lat / lon / display_name.
geocode_nominatim <- function(addresses,
                              cache_file = geocode_cache_file(),
                              transport = geocode_nominatim_transport,
                              pause = 1.1,
                              timeout = 15,
                              user_agent = geocode_user_agent(),
                              max_unique = 250L) {
  addresses <- as.character(addresses)
  n <- length(addresses)
  if (n == 0) {
    return(data.frame(
      address = character(0), lat = numeric(0), lon = numeric(0),
      display_name = character(0), status = character(0),
      provider = character(0), from_cache = logical(0),
      stringsAsFactors = FALSE
    ))
  }

  norm <- geocode_normalize_address(addresses)
  keys <- tolower(norm)
  uniques <- unique(keys[nzchar(keys)])
  if (length(uniques) > max_unique) {
    stop("Trop d'adresses à géocoder en une fois (", length(uniques),
         "). Limitez à ", max_unique, " adresses par lot.")
  }

  cache <- geocode_read_cache(cache_file)
  deja_en_cache <- names(cache)
  appels <- 0L

  for (k in uniques) {
    if (is.list(cache[[k]]) && !is.null(cache[[k]]$status)) next

    adresse <- norm[match(k, keys)]
    res <- tryCatch(
      transport(adresse, timeout = timeout, user_agent = user_agent),
      error = function(e) {
        list(status = "error", lat = NA_real_, lon = NA_real_,
             display_name = NA_character_,
             message = nutri_redact_secrets(conditionMessage(e), max_chars = 300L))
      }
    )
    if (!is.list(res)) {
      res <- list(status = "error", lat = NA_real_, lon = NA_real_,
                  display_name = NA_character_,
                  message = "Réponse de géocodage invalide.")
    }

    res$lat <- suppressWarnings(as.numeric(res$lat %||% NA_real_))
    res$lon <- suppressWarnings(as.numeric(res$lon %||% NA_real_))
    if (length(res$lat) != 1 || length(res$lon) != 1 ||
        is.na(res$lat) || is.na(res$lon) ||
        res$lat < -90 || res$lat > 90 || res$lon < -180 || res$lon > 180) {
      if (identical(res$status, "ok")) res$status <- "error"
      res$lat <- NA_real_
      res$lon <- NA_real_
    }
    res$display_name <- as.character(res$display_name %||% "")[1]
    res$provider <- "nominatim"
    res$checked_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")
    cache[[k]] <- res
    appels <- appels + 1L

    if (appels > 0L && k != uniques[[length(uniques)]]) {
      Sys.sleep(max(0, pause))
    }
  }

  if (appels > 0L) geocode_write_cache(cache, cache_file)

  extraire <- function(k) {
    if (!nzchar(k)) {
      return(list(lat = NA_real_, lon = NA_real_, display_name = NA_character_,
                  status = "empty", from_cache = FALSE))
    }
    e <- cache[[k]]
    if (!is.list(e)) {
      return(list(lat = NA_real_, lon = NA_real_, display_name = NA_character_,
                  status = "not_found", from_cache = FALSE))
    }
    list(
      lat = suppressWarnings(as.numeric(e$lat %||% NA_real_)),
      lon = suppressWarnings(as.numeric(e$lon %||% NA_real_)),
      display_name = as.character(e$display_name %||% "")[1],
      status = as.character(e$status %||% "not_found")[1],
      from_cache = k %in% deja_en_cache
    )
  }

  lignes <- lapply(keys, extraire)
  data.frame(
    address = addresses,
    lat = vapply(lignes, function(x) x$lat, numeric(1)),
    lon = vapply(lignes, function(x) x$lon, numeric(1)),
    display_name = vapply(lignes, function(x) x$display_name, character(1)),
    status = vapply(lignes, function(x) x$status, character(1)),
    provider = "nominatim",
    from_cache = vapply(lignes, function(x) x$from_cache, logical(1)),
    stringsAsFactors = FALSE
  )
}
