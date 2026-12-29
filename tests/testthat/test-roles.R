# =============================================================================
# tests/testthat/test-roles.R
# Rôles et permissions : source unique de vérité (R/utils.R). « viewer » et
# « standard » sont en lecture seule, un rôle inconnu retombe sur standard.
# =============================================================================

test_that("les rôles complets disposent de tous les modules et droits", {
  perms <- .permissions_par_role()
  expect_setequal(names(perms), c("admin", "analyste", "supervisor",
                                  "viewer", "standard"))
  for (r in c("admin", "analyste", "supervisor")) {
    d <- droits_pour_role(r)
    expect_length(d$modules, 38L)
    expect_true(all(c("dashboard", "import", "admin", "manipulation_r") %in%
                      d$modules))
    expect_true(isTRUE(d$can_export))
    expect_true(isTRUE(d$can_import))
    expect_true(isTRUE(d$can_delete))
    expect_true(isTRUE(d$can_manage_users))
  }
})

test_that("viewer et standard sont en lecture seule", {
  for (r in c("viewer", "standard")) {
    d <- droits_pour_role(r)
    expect_identical(role_effectif(r), r)
    expect_true("dashboard" %in% d$modules)
    expect_false("admin" %in% d$modules)
    expect_false("manipulation_r" %in% d$modules)
    expect_false("dhis2_export" %in% d$modules)
    expect_false(isTRUE(d$can_export))
    expect_false(isTRUE(d$can_import))
    expect_false(isTRUE(d$can_delete))
    expect_false(isTRUE(d$can_manage_users))
  }
  expect_identical(droits_pour_role("viewer"), droits_pour_role("standard"))
})

test_that("un rôle inconnu ou absent retombe sur les droits lecture seule", {
  for (r in list(NULL, NA_character_, "", "superadmin", "Admin", 42)) {
    expect_identical(role_effectif(r), "standard")
    expect_identical(droits_pour_role(r)$modules,
                     droits_pour_role("standard")$modules)
    expect_false(isTRUE(droits_pour_role(r)$can_import))
  }
})
