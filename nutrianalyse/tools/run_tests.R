# Exécute la suite testthat existante.
suppressPackageStartupMessages(library(testthat))
res <- test_dir("tests/testthat", reporter = "summary", stop_on_failure = FALSE)
df <- as.data.frame(res)
erreurs <- if ("error" %in% names(df)) sum(df$error) else 0L
cat("\nTOTAL:", nrow(df), "| FAILED:", sum(df$failed), "| ERROR:", erreurs,
    "| WARN:", sum(df$warning), "| SKIP:", sum(df$skipped), "\n")
if (any(df$failed > 0) || erreurs > 0) quit(status = 1)
