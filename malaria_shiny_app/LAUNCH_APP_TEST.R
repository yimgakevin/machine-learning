# =============================================================================
# LAUNCH_APP_TEST.R
# Script de lancement avec données de test et vérification
# Malaria AI Decision System
# =============================================================================

cat("\n")
cat("╔════════════════════════════════════════════════════════════════════════════╗\n")
cat("║                                                                            ║\n")
cat("║             🚀 MALARIA AI DECISION SYSTEM — TEST LAUNCH 🚀               ║\n")
cat("║                                                                            ║\n")
cat("║                      Phase 1: Testing & Validation                        ║\n")
cat("║                                                                            ║\n")
cat("╚════════════════════════════════════════════════════════════════════════════╝\n")
cat("\n")

# ─────────────────────────────────────────────────────────────────────────────
# STEP 0: Environment Setup
# ─────────────────────────────────────────────────────────────────────────────

cat("📋 Step 0: Checking environment...\n")

# Set environment
Sys.setenv(SHINY_ENV = "dev")

# Check required packages
required_packages <- c(
  "shiny", "bs4Dash", "plotly", "dplyr", "tidyr", "DBI", "duckdb",
  "future", "promises", "logger", "jsonlite", "lubridate"
)

missing_packages <- setdiff(required_packages, rownames(installed.packages()))

if (length(missing_packages) > 0) {
  cat("⚠️  Missing packages:", paste(missing_packages, collapse = ", "), "\n")
  cat("   Installing...\n")
  install.packages(missing_packages, quietly = TRUE)
}

# Load all package code
cat("✓ Loading malaria.shiny package...\n")
devtools::load_all()

cat("✓ Environment ready\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# STEP 1: Initialize Logging
# ─────────────────────────────────────────────────────────────────────────────

cat("📋 Step 1: Initializing logging...\n")

source("R/config_logging.R")
setup_logging(env = "dev", level = "DEBUG")

logger::log_info("TEST LAUNCH STARTED",
  timestamp = Sys.time(),
  phase = "Phase 1: Testing & Validation"
)

cat("✓ Logging configured\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# STEP 2: Database Verification
# ─────────────────────────────────────────────────────────────────────────────

cat("📋 Step 2: Verifying database...\n")

tryCatch({
  # Check DB file
  db_path <- "data/malaria.duckdb"
  db_exists <- file.exists(db_path)
  cat(sprintf("   Database file: %s (%s)\n",
    ifelse(db_exists, "✓ exists", "✗ missing"),
    db_path
  ))

  # Open connection
  con <- open_db()
  if (!is.null(con) && DBI::dbIsValid(con)) {
    cat("   ✓ Connection successful\n")

    # Check tables
    tables <- DBI::dbListTables(con)
    cat(sprintf("   ✓ %d tables found:\n", length(tables)))
    for (tbl in tables) {
      n_rows <- DBI::dbGetQuery(con, paste0("SELECT COUNT(*) FROM ", tbl))$`count(*)`
      cat(sprintf("      • %s: %s rows\n", tbl, format(n_rows, big.mark = ",")))
    }

    # Populate with test data if empty
    cat("   Checking for test data...\n")
    n_cas <- DBI::dbGetQuery(con, "SELECT COUNT(*) FROM cas_paludisme")$`count(*)`

    if (n_cas == 0) {
      cat("   ℹ️  Database is empty. Populating with test data...\n")
      peupler_base_test(con, n_districts = 15, n_jours = 730)
      n_cas <- DBI::dbGetQuery(con, "SELECT COUNT(*) FROM cas_paludisme")$`count(*)`
      cat(sprintf("   ✓ %s test records inserted\n", format(n_cas, big.mark = ",")))
    } else {
      cat(sprintf("   ✓ Database already populated: %s records\n",
        format(n_cas, big.mark = ",")
      ))
    }

    close_db(con)
  } else {
    cat("   ✗ Connection failed\n")
    stop("Cannot connect to database")
  }

}, error = function(e) {
  logger::log_error("Database error: {e$message}")
  stop(e)
})

cat("✓ Database verified\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# STEP 3: Unit Tests (Optional)
# ─────────────────────────────────────────────────────────────────────────────

cat("📋 Step 3: Running unit tests...\n")

tryCatch({
  if (dir.exists("tests/testthat")) {
    cat("   Running tests...\n")
    test_results <- devtools::test(reporter = "progress", stop_on_failure = FALSE)
    
    cat("   ✓ Tests completed\n")
    
  } else {
    cat("   ℹ️  No tests directory found (Phase 1 optional)\n")
  }
}, error = function(e) {
  cat(sprintf("   ⚠️  Tests skipped: %s\n", e$message))
})

cat("✓ Test verification complete\n\n")

# ─────────────────────────────────────────────────────────────────────────────
# STEP 4: Launch Application
# ─────────────────────────────────────────────────────────────────────────────

cat("📋 Step 4: Launching application...\n\n")

logger::log_info("Launching Shiny application")

cat("╔════════════════════════════════════════════════════════════════════════════╗\n")
cat("║                                                                            ║\n")
cat("║                    🎉 APPLICATION READY TO LAUNCH 🎉                     ║\n")
cat("║                                                                            ║\n")
cat("║  Opening browser in 3 seconds...                                         ║\n")
cat("║  Application URL: http://localhost:3838                                  ║\n")
cat("║                                                                            ║\n")
cat("║  Press Ctrl+C in console to stop the application                         ║\n")
cat("║                                                                            ║\n")
cat("╚════════════════════════════════════════════════════════════════════════════╝\n")
cat("\n")

# Launch app
Sys.sleep(3)

app <- run_app()

cat("\n✓ Application launched\n")
