# =============================================================================
# R/config_logging.R
# Structured Logging Configuration for Malaria AI System
# =============================================================================

#' Setup Application Logging
#'
#' Initializes structured JSON logging with the {logger} package.
#' Logs are written to `logs/malaria_shiny_YYYYMMDD.log` in JSON format for
#' easy parsing and aggregation.
#'
#' @param env Environment: "dev", "staging", or "production"
#' @param level Log level threshold: "TRACE", "DEBUG", "INFO", "WARN", "ERROR", "FATAL"
#'
#' @details
#'
#' Log levels and typical use cases:
#' - TRACE: Detailed execution flow (rarely used in production)
#' - DEBUG: Diagnostic information (development/debugging)
#' - INFO: Informational messages (default, general operations)
#' - WARN: Warning messages (recoverable issues)
#' - ERROR: Error messages (failures, exceptions)
#' - FATAL: Critical failures (application stop)
#'
#' @examples
#' \dontrun{
#'   # Development environment with verbose logging
#'   setup_logging(env = "dev", level = "DEBUG")
#'
#'   # Production environment with info+ only
#'   setup_logging(env = "production", level = "INFO")
#' }
#'
#' @export
setup_logging <- function(env = Sys.getenv("SHINY_ENV", "dev"),
                         level = if (env == "production") "INFO" else "DEBUG") {

  # Validate environment
  env <- match.arg(env, c("dev", "staging", "production"))

  # Validate log level
  valid_levels <- c("TRACE", "DEBUG", "INFO", "WARN", "ERROR", "FATAL")
  level <- match.arg(toupper(level), valid_levels)

  # Create logs directory if it doesn't exist
  if (!dir.exists("logs")) {
    dir.create("logs", recursive = TRUE, showWarnings = FALSE)
  }

  # ─────────────────────────────────────────────────────────────────────────
  # Configure file appender (daily rotation)
  # ─────────────────────────────────────────────────────────────────────────

  logger::log_appender(
    logger::appender_timed_file(
      file = "logs/malaria_shiny_{time}.log",
      time_fmt = "%Y%m%d"  # New file each day
    )
  )

  # ─────────────────────────────────────────────────────────────────────────
  # Configure JSON formatter (structured logging)
  # ─────────────────────────────────────────────────────────────────────────

  logger::log_formatter(
    logger::formatter_json(
      timestamp = TRUE,  # ISO 8601 timestamp
      level = TRUE,      # Log level
      vector_quoting = "always"  # Quote vectors for valid JSON
    )
  )

  # ─────────────────────────────────────────────────────────────────────────
  # Set log threshold
  # ─────────────────────────────────────────────────────────────────────────

  logger::log_threshold(level)

  # ─────────────────────────────────────────────────────────────────────────
  # Log startup event
  # ─────────────────────────────────────────────────────────────────────────

  pkg_version <- tryCatch(
    packageDescription("malaria.shiny")$Version,
    error = function(e) "unknown"
  )

  logger::log_info(
    "Application started",
    environment = env,
    version = pkg_version,
    r_version = paste0(R.version$major, ".", R.version$minor),
    timestamp = Sys.time()
  )

  invisible(NULL)
}


#' Log User Action
#'
#' Logs user-initiated actions with context (user ID, session, module, etc.)
#'
#' @param action Character: Action name (e.g., "model_train", "export_report")
#' @param details Named list: Additional context (e.g., list(algorithm = "ARIMA"))
#' @param session Shiny session object (optional, extracts user_id and session token)
#'
#' @examples
#' \dontrun{
#'   log_user_action("import_data", 
#'     details = list(format = "CSV", rows = 1000),
#'     session = session)
#' }
#'
#' @export
log_user_action <- function(action, details = list(), session = NULL) {

  # Extract session information
  user_id <- if (!is.null(session)) {
    tryCatch(session$user$id, error = function(e) NA_character_)
  } else {
    NA_character_
  }

  session_id <- if (!is.null(session)) {
    tryCatch(session$token, error = function(e) NA_character_)
  } else {
    NA_character_
  }

  # Log with all context
  logger::log_info(
    action,
    user_id = user_id,
    session_id = session_id,
    !!! details  # Splat additional fields
  )

  invisible(NULL)
}


#' Log Algorithm Execution
#'
#' Logs execution of statistical or ML algorithms with performance metrics
#'
#' @param algorithm Character: Algorithm name (e.g., "ARIMA", "XGBoost", "Rt_Bayesian")
#' @param duration_sec Numeric: Execution time in seconds
#' @param status Character: "success" or "error" or "warning"
#' @param metrics Named list: Performance metrics (e.g., list(MAPE = 0.12, MASE = 0.95))
#' @param error_msg Character: Error message if status = "error" (optional)
#'
#' @examples
#' \dontrun{
#'   start <- Sys.time()
#'   result <- train_forecast(data)
#'   duration <- as.numeric(Sys.time() - start, units = "secs")
#'
#'   log_algorithm(
#'     algorithm = "ARIMA",
#'     duration_sec = duration,
#'     status = "success",
#'     metrics = list(MAPE = result$mape, MASE = result$mase)
#'   )
#' }
#'
#' @export
log_algorithm <- function(algorithm, duration_sec, status = "success",
                         metrics = list(), error_msg = NULL) {

  # Validate status
  status <- match.arg(status, c("success", "error", "warning"))

  # Base log message
  log_msg <- paste0(tolower(algorithm), "_executed")

  # Log level based on status
  log_fn <- switch(status,
    success = logger::log_info,
    warning = logger::log_warn,
    error = logger::log_error
  )

  # Call appropriate logger
  log_fn(
    log_msg,
    algorithm = algorithm,
    duration_sec = round(duration_sec, 2),
    status = status,
    !!! metrics,
    error_message = error_msg
  )

  invisible(NULL)
}


#' Log Database Operation
#'
#' Logs database queries and operations for performance monitoring
#'
#' @param operation Character: Operation type (e.g., "query_execute", "connection_open")
#' @param query_type Character: SQL operation (SELECT, INSERT, UPDATE, DELETE)
#' @param duration_sec Numeric: Execution time in seconds
#' @param rows_affected Numeric: Rows affected (for INSERT/UPDATE/DELETE)
#' @param status Character: "success" or "error"
#' @param error_msg Character: Error message if status = "error"
#'
#' @examples
#' \dontrun{
#'   start <- Sys.time()
#'   result <- DBI::dbGetQuery(con, query)
#'   duration <- as.numeric(Sys.time() - start, units = "secs")
#'
#'   log_database(
#'     operation = "query_execute",
#'     query_type = "SELECT",
#'     duration_sec = duration,
#'     rows_affected = nrow(result),
#'     status = "success"
#'   )
#' }
#'
#' @export
log_database <- function(operation, query_type = NA_character_, duration_sec = NA_real_,
                        rows_affected = NA_integer_, status = "success", error_msg = NULL) {

  # Log level based on status
  log_fn <- if (status == "error") logger::log_error else logger::log_info

  log_fn(
    operation,
    operation = operation,
    query_type = query_type,
    duration_sec = round(duration_sec, 3),
    rows_affected = rows_affected,
    status = status,
    error_message = error_msg
  )

  invisible(NULL)
}


#' Log Data Validation Event
#'
#' Logs data quality checks and validation results
#'
#' @param check_name Character: Name of validation check
#' @param passed Logical: Did validation pass?
#' @param n_issues Integer: Number of issues found (if failed)
#' @param details Character: Additional details about issues
#'
#' @examples
#' \dontrun{
#'   log_validation(
#'     check_name = "missing_values_check",
#'     passed = TRUE,
#'     details = "No missing values detected"
#'   )
#' }
#'
#' @export
log_validation <- function(check_name, passed, n_issues = 0L, details = NULL) {

  log_fn <- if (passed) logger::log_info else logger::log_warn

  log_fn(
    check_name,
    check_name = check_name,
    passed = passed,
    n_issues = as.integer(n_issues),
    details = details
  )

  invisible(NULL)
}


#' View Application Logs
#'
#' Helper function to read and display recent logs in R
#'
#' @param n_lines Integer: Number of recent log lines to display (default: 20)
#' @param filter_level Character: Filter logs by level (e.g., "ERROR", "WARN")
#' @param as_dataframe Logical: Return as data.frame? (requires jsonlite)
#'
#' @examples
#' \dontrun{
#'   view_logs(n_lines = 50, filter_level = "ERROR")
#'   view_logs(as_dataframe = TRUE)
#' }
#'
#' @export
view_logs <- function(n_lines = 20, filter_level = NULL, as_dataframe = FALSE) {

  # Find latest log file
  log_files <- list.files("logs/", pattern = "^malaria_shiny_.*\\.log$",
                         full.names = TRUE)

  if (length(log_files) == 0) {
    message("No log files found in logs/ directory")
    return(invisible(NULL))
  }

  latest_log <- sort(log_files, decreasing = TRUE)[1]

  # Read logs
  log_lines <- readLines(latest_log)

  # Filter by level if specified
  if (!is.null(filter_level)) {
    log_lines <- grep(filter_level, log_lines, value = TRUE)
  }

  # Get last n_lines
  n_lines <- min(n_lines, length(log_lines))
  log_lines <- tail(log_lines, n_lines)

  if (as_dataframe && requireNamespace("jsonlite", quietly = TRUE)) {
    # Parse JSON logs
    logs_list <- lapply(log_lines, jsonlite::fromJSON)
    logs_df <- dplyr::bind_rows(logs_list)
    return(logs_df)
  }

  # Display as text
  cat(paste0("Recent logs from: ", latest_log, "\n"))
  cat(paste0("(showing last ", length(log_lines), " lines)\n\n"))
  cat(paste(log_lines, collapse = "\n"))

  invisible(log_lines)
}


#' Check Log File Size
#'
#' Monitor log directory size (useful for retention policies)
#'
#' @return Data frame with log file information
#' @export
log_file_stats <- function() {

  log_files <- list.files("logs/", pattern = "\\.log$", full.names = TRUE)

  if (length(log_files) == 0) {
    return(data.frame(file = character(), size_mb = numeric()))
  }

  file_info <- file.info(log_files)
  file_info$size_mb <- file_info$size / (1024 * 1024)

  result <- data.frame(
    file = basename(rownames(file_info)),
    size_mb = round(file_info$size_mb, 2),
    modified = file_info$mtime
  )

  result <- result[order(result$modified, decreasing = TRUE), ]
  rownames(result) <- NULL

  result
}

# ─────────────────────────────────────────────────────────────────────────
# Initialize logger on package load (optional)
# ─────────────────────────────────────────────────────────────────────────

.onLoad <- function(libname, pkgname) {
  # Only auto-setup if logger is available
  if (requireNamespace("logger", quietly = TRUE)) {
    # Don't auto-setup; let user call setup_logging() explicitly
    # This prevents unwanted side effects
  }
}
