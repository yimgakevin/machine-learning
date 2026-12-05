# Tests HTTP mockés des connecteurs DHIS2, ODK Central et REDCap.
# Objectif : prouver l'URL, l'authentification, les paramètres, le corps et le
# parsing sans jamais toucher le réseau réel.

source("../../utils.R", chdir = TRUE)
source("../../mod_dhis2.R", chdir = TRUE)
source("../../mod_odk_central.R", chdir = TRUE)
source("../../mod_redcap.R", chdir = TRUE)

json_response <- function(body, status = 200) {
  httr2::response(
    status,
    body = charToRaw(body),
    headers = list(`Content-Type` = "application/json")
  )
}

test_that("dhis2_get construit l'URL, l'authentification et les paramètres", {
  skip_if_not_installed("httr2")
  captured <- NULL
  httr2::local_mocked_responses(function(req) {
    captured <<- req
    json_response('{"rows":[["GAM",12]]}')
  })

  out <- .dhis2_get(
    "https://dhis.example.org", "/api/analytics", "alice", "secret",
    params = list(dimension = "dx:abc", period = "2024")
  )

  expect_equal(out$rows[[1]][[1]], "GAM")
  expect_match(captured$url, "^https://dhis\\.example\\.org/api/analytics\\?")
  expect_match(captured$url, "dimension=dx%3Aabc", fixed = TRUE)
  expect_match(captured$url, "period=2024", fixed = TRUE)
  expect_equal(captured$headers$Accept, "application/json")
  expect_true("Authorization" %in% names(captured$headers))
  expect_equal(captured$options$timeout_ms, 30000)
})

test_that("dhis2_get propage les erreurs HTTP", {
  skip_if_not_installed("httr2")
  httr2::local_mocked_responses(function(req) {
    json_response('{"message":"not found"}', status = 404)
  })

  expect_error(
    .dhis2_get("https://dhis.example.org", "/api/analytics", "alice", "secret"),
    class = "httr2_http_404"
  )
})

test_that("odk_get gère le jeton, l'URL sans slash final et le JSON", {
  skip_if_not_installed("httr2")
  captured <- NULL
  httr2::local_mocked_responses(function(req) {
    captured <<- req
    json_response('{"id":7,"name":"projet"}')
  })

  out <- .odk_get("https://odk.example.org/", "/v1/projects", token = "tok")

  expect_equal(out$name, "projet")
  expect_equal(captured$url, "https://odk.example.org/v1/projects")
  expect_equal(captured$headers$Accept, "application/json")
  expect_true("Authorization" %in% names(captured$headers))
})

test_that("odk_get retourne des octets bruts pour un export binaire", {
  skip_if_not_installed("httr2")
  payload <- as.raw(c(0x50, 0x4b, 0x03, 0x04))
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      200,
      body = payload,
      headers = list(
        `Content-Type` = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
      )
    )
  })

  out <- .odk_get("https://odk.example.org", "/v1/export", type = "xlsx")

  expect_type(out, "raw")
  expect_equal(out, payload)
})

test_that("odk_post envoie un corps JSON et parse la réponse", {
  skip_if_not_installed("httr2")
  captured <- NULL
  httr2::local_mocked_responses(function(req) {
    captured <<- req
    json_response('{"ok":true,"id":99}')
  })

  out <- .odk_post(
    "https://odk.example.org/", "/v1/submissions",
    list(a = 1, b = "x"), token = "tok"
  )

  expect_equal(out$id, 99)
  expect_equal(captured$url, "https://odk.example.org/v1/submissions")
  expect_equal(captured$body$type, "json")
  expect_equal(captured$body$data, list(a = 1, b = "x"))
  expect_true("Authorization" %in% names(captured$headers))
})

test_that("redcap_api envoie un formulaire et parse les enregistrements", {
  skip_if_not_installed("httr2")
  captured <- NULL
  httr2::local_mocked_responses(function(req) {
    captured <<- req
    json_response('[{"record_id":"1","age":24},{"record_id":"2","age":31}]')
  })

  out <- .redcap_api(
    "https://redcap.example.org/api/", "tok123", "record",
    extra = list(type = "flat")
  )

  expect_s3_class(out, "data.frame")
  expect_equal(out$record_id, c("1", "2"))
  expect_equal(out$age, c(24, 31))
  expect_equal(captured$url, "https://redcap.example.org/api/")
  expect_equal(captured$body$type, "form")
  expect_equal(as.character(captured$body$data$token), "tok123")
  expect_equal(as.character(captured$body$data$content), "record")
  expect_equal(as.character(captured$body$data$format), "json")
  expect_equal(as.character(captured$body$data$returnFormat), "json")
  expect_equal(as.character(captured$body$data$type), "flat")
  expect_equal(captured$headers$Accept, "application/json")
})

test_that("redcap_api remonte l'erreur métier renvoyée par REDCap", {
  skip_if_not_installed("httr2")
  httr2::local_mocked_responses(function(req) {
    json_response('{"error":"Invalid token"}')
  })

  expect_error(
    .redcap_api("https://redcap.example.org/api/", "mauvais", "record"),
    "Invalid token"
  )
})
