# Test basic structure without Shiny
setwd("C:/Users/Yimga kevin/Documents/malaria_shiny")

cat("\n✓ Working directory set\n")

# Check files
files_ok <- all(
  file.exists("R/app_ui.R"),
  file.exists("R/app_server.R"),
  file.exists("R/run_app.R"),
  file.exists("R/config_logging.R"),
  file.exists("tests/testthat/test_utils.R"),
  dir.exists("data")
)

if (files_ok) {
  cat("✓ All critical files present\n")
} else {
  cat("✗ Missing files\n")
}

# Check test data
if (file.exists("data/malaria.duckdb")) {
  cat("✓ Database file exists\n")
} else {
  cat("⚠️  Database will be created on first run\n")
}

# Check docs
docs_ok <- all(
  file.exists("QUICK_START_TESTING.md"),
  file.exists("PHASE1_IMMEDIATE_ACTIONS.md"),
  file.exists("LAUNCH_APP_TEST.R")
)

if (docs_ok) {
  cat("✓ All documentation files present\n")
} else {
  cat("✗ Missing documentation\n")
}

cat("\n✅ Setup verification complete!\n\n")

# List what's ready
cat("Ready to execute:\n")
cat("  1. source('VALIDATE_SETUP.R')     - Full validation\n")
cat("  2. source('LAUNCH_APP_TEST.R')    - Launch app with test data\n")
cat("  3. devtools::test()               - Run unit tests\n\n")

