# 🚀 Phase 1: Immediate Actions (Next 2 Weeks)

**Goal**: Establish testing, logging, and documentation foundations  
**Effort**: 50 hours  
**Outcome**: Measurable code quality improvements (>70% test coverage on utilities)

---

## WEEK 1: Testing Framework Setup

### Day 1-2: testthat Infrastructure

**Step 1**: Create test directory structure
```bash
mkdir -p tests/testthat
mkdir -p tests/fixtures
mkdir -p tests/reports
```

**Step 2**: Initialize testthat in DESCRIPTION
```r
# In RStudio console
usethis::use_testthat(3)  # testthat version 3
```

This creates:
```
tests/
├── testthat.R           # Entry point
├── testthat/
│   └── test_*.R         # Test files
└── fixtures/            # Test data
```

**Step 3**: Create first test file `tests/testthat/test_utils.R`

```r
# tests/testthat/test_utils.R
library(testthat)
source("../../R/utils.R")  # Source the utilities

describe("Color Mapping Functions", {
  it("maps TPR to colors correctly", {
    # Test TPR thresholds
    expect_equal(color_tpr(0.92), "#27ae60")  # Green (good)
    expect_equal(color_tpr(0.88), "#f39c12")  # Orange (warning)
    expect_equal(color_tpr(0.82), "#c0392b")  # Red (danger)
  })
  
  it("handles edge cases (NA, Inf)", {
    expect_equal(color_tpr(NA), "#2c3e50")    # Default gray
    expect_equal(color_tpr(Inf), "#2c3e50")   # Default gray
  })
})

describe("Data Aggregation Functions", {
  it("aggregates daily data to weekly", {
    test_data <- data.frame(
      date = seq(as.Date("2026-03-01"), by = "day", length.out = 14),
      cases = c(10, 12, 15, 8, 11, 13, 9, 14, 10, 12, 11, 10, 13, 12)
    )
    
    weekly <- aggregate_weekly(test_data)
    
    expect_equal(nrow(weekly), 2)  # 2 weeks
    expect_equal(sum(weekly$cases), sum(test_data$cases))  # Conservation
  })
  
  it("handles missing dates in aggregation", {
    test_data <- data.frame(
      date = c(as.Date("2026-03-01"), as.Date("2026-03-05")),
      cases = c(10, 15)
    )
    
    expect_no_error(aggregate_weekly(test_data))
  })
})

describe("Statistical Functions", {
  it("calculates Shapiro-Wilk correctly", {
    normal_data <- rnorm(50)
    result <- shapiro_test(normal_data)
    
    expect_is(result, "list")
    expect_true(result$p_value > 0.05)  # Should be normal
    expect_equal(result$interpretation, "Normal")
  })
  
  it("handles non-normal data", {
    skewed_data <- abs(rnorm(50))  # Absolute values = skewed
    result <- shapiro_test(skewed_data)
    
    expect_true(result$p_value < 0.05)  # Should reject normality
  })
})

describe("Formatting Functions", {
  it("formats numbers with correct decimals", {
    expect_equal(format_number(1234.567, digits = 1), "1,234.6")
    expect_equal(format_number(0.00567, digits = 2), "0.01")
    expect_equal(format_number(NA, digits = 1), "NA")
  })
  
  it("formats percentages correctly", {
    expect_equal(format_pct(0.856), "85.6%")
    expect_equal(format_pct(1.0), "100.0%")
    expect_equal(format_pct(0.0), "0.0%")
  })
})
```

**Step 4**: Run tests
```r
# In RStudio console
devtools::test()  # Run all tests

# Or with coverage report
library(covr)
cov <- package_coverage()
report(cov)  # HTML report in coverage/
```

**Expected Output**:
```
Testing malaria.shiny
✓ | F W S OK | Context
✓ |   4   4 | utils
✓ |   6   6 | utils
✓ |   3   3 | utils
✓ |   4   4 | utils

══════════════════════════════════════════════════════════════════════════════
Test Results
 Tests: 17
 Failures: 0
 Skipped: 0
 Warnings: 0
══════════════════════════════════════════════════════════════════════════════
Coverage: 85% (34/40 lines)
```

---

### Day 3-5: Expand Test Coverage

**Add tests for high-priority functions**:

```r
# tests/testthat/test_utils_metrics.R
describe("ML Metrics Functions", {
  it("calculates MAPE correctly", {
    actual <- c(100, 110, 120)
    predicted <- c(105, 108, 125)
    
    mape <- calculate_mape(actual, predicted)
    expect_approximately_equal(mape, 4.24, tolerance = 0.01)  # ≈ 4.24%
  })
  
  it("handles zero actual values in MAPE", {
    actual <- c(0, 110, 120)
    predicted <- c(5, 108, 125)
    
    # Should not crash or return Inf
    mape <- calculate_mape(actual, predicted)
    expect_is(mape, "numeric")
  })
})

# tests/testthat/test_db_utils.R (mock DuckDB)
describe("Database Utilities", {
  it("initializes schema correctly", {
    # Mock DuckDB connection
    con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
    
    initialize_schema(con)
    
    tables <- DBI::dbListTables(con)
    expect_true("patients" %in% tables)
    expect_true("results" %in% tables)
    
    DBI::dbDisconnect(con)
  })
  
  it("executes queries with parameters", {
    con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
    
    # Setup
    DBI::dbCreateTable(con, "test", data.frame(id = 1, value = "a"))
    
    # Query with parameters
    query <- "SELECT * FROM test WHERE id = ?"
    result <- execute_query(con, query, params = list(1))
    
    expect_equal(nrow(result), 1)
    DBI::dbDisconnect(con)
  })
})

# tests/testthat/test_utils_surveillance.R
describe("Surveillance Algorithms", {
  it("calculates Farrington baseline correctly", {
    # Mock time series
    ts_data <- data.frame(
      week = 1:52,
      cases = c(rep(50, 13), rep(65, 13), rep(48, 13), rep(72, 13))
    )
    
    baseline <- farrington_baseline(ts_data)
    
    expect_equal(nrow(baseline), 52)
    expect_true(all(!is.na(baseline$threshold)))
  })
  
  it("detects outbreaks via CUSUM", {
    # Normal + spike
    cases <- c(rep(50, 20), rep(65, 5), 95, 98, 110, rep(60, 10))
    
    alarms <- cusum_detect(cases, threshold = 5)
    
    expect_true(any(alarms$alarm))  # Should detect spike
    expect_equal(which(alarms$alarm)[1], 26)  # Around position 26
  })
})
```

**Target**: 80+ tests, >70% coverage on utils.R

---

## WEEK 2: Logging Infrastructure & Documentation

### Day 1-2: Structured Logging

**Step 1**: Create logging configuration

```r
# R/config_logging.R (NEW FILE)

#' Setup Application Logging
#'
#' Initializes structured JSON logging with {logger} package
#'
#' @param env Environment: "dev", "staging", "production"
#' @param level Log level: "TRACE", "DEBUG", "INFO", "WARN", "ERROR"
#'
#' @export
setup_logging <- function(env = Sys.getenv("SHINY_ENV", "dev"),
                         level = if (env == "production") "INFO" else "DEBUG") {
  
  # Create logs directory
  if (!dir.exists("logs")) dir.create("logs", recursive = TRUE)
  
  # Configure appender (file-based, rotated daily)
  logger::log_appender(
    logger::appender_timed_file(
      file = "logs/malaria_shiny_{time}.log",
      time_fmt = "%Y%m%d"
    )
  )
  
  # Configure formatter (JSON structured)
  logger::log_formatter(
    logger::formatter_json(
      timestamp = TRUE,
      level = TRUE
    )
  )
  
  # Set threshold
  logger::log_threshold(level)
  
  # Log startup
  logger::log_info("Application started", 
    environment = env,
    version = packageDescription("malaria.shiny")$Version
  )
}

#' Log User Action
#'
#' @param action Action name (e.g., "model_train", "export_report")
#' @param details Named list of details
#' @param session Shiny session object
#'
#' @export
log_user_action <- function(action, details = list(), session = NULL) {
  user_id <- if (!is.null(session)) session$user$id else NA
  
  logger::log_info(
    action,
    user_id = user_id,
    session_id = session$token,
    !!! details  # Splat additional fields
  )
}

#' Log Algorithm Execution
#'
#' @param algorithm Algorithm name (e.g., "ARIMA", "XGBoost")
#' @param duration_sec Elapsed time in seconds
#' @param status "success" or "error"
#' @param metrics Named list of performance metrics
#'
#' @export
log_algorithm <- function(algorithm, duration_sec, status = "success", 
                         metrics = list()) {
  logger::log_info(
    paste0(algorithm, "_executed"),
    algorithm = algorithm,
    duration_sec = round(duration_sec, 2),
    status = status,
    !!! metrics
  )
}
```

**Step 2**: Integrate into app startup

```r
# R/app_server.R (modify existing)

app_server <- function(input, output, session) {
  # ← ADD THIS at beginning
  setup_logging(env = Sys.getenv("SHINY_ENV", "dev"))
  
  # Log session start
  logger::log_info("User session started",
    user_id = session$user$id,
    session_id = session$token
  )
  
  # ← Existing code...
}
```

**Step 3**: Add logging to key modules

```r
# R/mod_forecast.R (add to server)

mod_forecast_server <- function(id, db_conn) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # ← ADD logging around async training
    observeEvent(input$btn_train, {
      start_time <- Sys.time()
      
      tryCatch({
        logger::log_info("Forecast training started",
          algorithm = input$forecast_algo,
          forecast_horizon = input$horizon_days
        )
        
        # Train model (async)
        future_result <- future::future({
          train_forecast(...)
        })
        
        result <- future::value(future_result)
        
        elapsed <- as.numeric(Sys.time() - start_time, units = "secs")
        
        logger::log_info("Forecast training completed",
          algorithm = input$forecast_algo,
          duration_sec = elapsed,
          status = "success",
          mape = round(result$metrics$MAPE, 3)
        )
        
      }, error = function(e) {
        elapsed <- as.numeric(Sys.time() - start_time, units = "secs")
        
        logger::log_error("Forecast training failed",
          algorithm = input$forecast_algo,
          duration_sec = elapsed,
          error_message = e$message
        )
      })
    })
    
    # ← Existing code...
  })
}
```

**Logging Output** (in `logs/malaria_shiny_20260328.log`):
```json
{"timestamp":"2026-03-28T20:00:01Z","level":"INFO","message":"Application started","environment":"production","version":"1.0.0"}
{"timestamp":"2026-03-28T20:01:15Z","level":"INFO","message":"User session started","user_id":"analyst_001","session_id":"a1b2c3d4"}
{"timestamp":"2026-03-28T20:05:30Z","level":"INFO","message":"Forecast training started","algorithm":"ARIMA","forecast_horizon":30}
{"timestamp":"2026-03-28T20:07:45Z","level":"INFO","message":"Forecast training completed","algorithm":"ARIMA","duration_sec":135.2,"status":"success","mape":0.124}
```

---

### Day 2-3: Documentation

**Create architecture documentation**:

```markdown
# docs/architecture/ARCHITECTURE.md

## Module Dependency Graph

```
app_ui()
├── mod_authentification_ui()
│   └── RBAC roles (admin, analyste, viewer)
│
├── mod_dashboard_ui()
│   └── KPI rendering
│       └── mod_carte_interactive_ui()
│
├── mod_epidemio_ui()
│   └── Rt estimation (utils_surveillance.R)
│   └── CUSUM outbreak detection
│
├── mod_predictions_ui()
│   └── XGBoost/Random Forest models
│   └── Backtesting + ROC curves
│
├── mod_forecast_ui()
│   └── ARIMA/ETS/Holt-Winters ensemble
│   └── Cross-validation
│
└── mod_tes_ui()
    └── Kaplan-Meier survival curves
    └── RRR calculation

Database Layer: db_utils.R
├── DuckDB connection pooling
├── Schema initialization
├── Query optimization (PRAGMA)
└── Performance monitoring

Utilities:
├── utils.R (color mapping, aggregation, stats)
├── utils_metrics.R (18 ML metrics)
├── utils_surveillance.R (Farrington, CUSUM, etc.)
├── utils_ts_analysis.R (ACF/PACF, STL, stationarity)
└── utils_performance.R (caching, benchmarking)
```

## Data Flow

```
User Upload
    ↓
Import Module (mod_import.R)
├─ Format detection (CSV, Excel, API)
├─ Validation checks
└─ Conflict resolution
    ↓
DuckDB (Persistent)
├─ Normalized tables
├─ Indexes on key columns
└─ Weekly aggregation
    ↓
Feature Engineering
├─ Lag features (7, 14, 21 days)
├─ Seasonal decomposition
└─ Rolling statistics
    ↓
Algorithms
├─ Forecast: ARIMA/ETS/HW
├─ Predictions: XGBoost/RF
├─ Epidemio: Rt/CUSUM/Farrington
└─ Survival: Kaplan-Meier
    ↓
Dashboard KPIs + Maps + Curves
    ↓
Export: Reports (PDF), API, DHIS2
```

## Algorithm Summary

### Rt Estimation (Cori et al. 2013)
- **Formula**: R(t) = (Σ I[t-k]) / (w[k] * Σ I[t-k])
  - I[t] = incident cases at time t
  - w[k] = generation time PMF
  - Bayesian sliding window
  
- **Output**: Point estimate + 95% credible interval
- **Interpretation**: R > 1 = growing epidemic, R < 1 = declining
- **Reference**: Cori et al. Am. J. Epidemiol. 2013

### CUSUM (Cumulative Sum)
- **Formula**: C[t] = max(0, C[t-1] + (X[t] - μ[0] - k))
- **Decision Rule**: Alarm if C[t] > h
- **Advantages**: 
  - Detects sustained shifts (not point anomalies)
  - Good for week-by-week monitoring
  - No assumption about distribution
  
### Forecasting Ensemble
- **Models**: ARIMA(p,d,q) + ETS(A,A,A) + Holt-Winters
- **Weighting**: Cross-validated RMSE weights
- **Output**: Forecast ± 95% PI
- **Update Frequency**: Weekly retraining

---
```

**Document 5 key algorithms** with formulas, assumptions, references:

```r
# docs/algorithms/ALGORITHMS.md

## 1. Rt Estimation (Epidemiological Reproduction Number)

### Formula
R(t) = Σ I[t-s] × w(s) / Σ I[t-s]

Where:
- I[t-s] = incidence s days ago
- w(s) = generation time (probability someone infected s days ago)
- Sliding window = last 7 days (by default)

### Implementation
```r
calculate_rt <- function(cases,
                        generation_time_pmf = c(0.05, 0.15, 0.35, 0.30, 0.15),
                        window = 7) {
  # ... Bayesian implementation
  # Returns: R(t) + 95% CrI
}
```

### Interpretation
- R = 1.5 → Each case infects 1.5 others on average
- R > 1 → Epidemic growing exponentially
- R < 1 → Epidemic declining
- Uncertainty increases with small case counts

### Assumptions
- Generation time is known/estimated
- Cases are reported with constant delay
- No introduction of new strains

---
```

**Target Documentation**:
- [ ] ARCHITECTURE.md (800 lines)
- [ ] 5 Algorithm pages (200 lines each)
- [ ] README.md update (testing, logging, running locally)

---

### Day 4-5: README Update & Setup Guide

```markdown
# Malaria AI Decision System — Development Guide

## Getting Started

### Prerequisites
- R ≥ 4.1
- RStudio ≥ 2026.04
- Docker (optional)

### Installation

```bash
# Clone repository
git clone https://github.com/your-org/malaria_shiny.git
cd malaria_shiny

# Install dependencies
renv::restore()

# Setup logging
source("R/config_logging.R")
setup_logging(env = "dev")

# Run tests
devtools::test()

# Run application
shiny::runApp()
```

## Project Structure

```
malaria_shiny/
├── R/
│   ├── app_ui.R                    # Main UI
│   ├── app_server.R                # Main Server
│   ├── config_logging.R            # Logging setup
│   ├── db_utils.R                  # Database utilities
│   ├── mod_*.R                     # Shiny modules
│   ├── utils*.R                    # Utility functions
│   └── agent_v4.R                  # IA agent
│
├── tests/
│   ├── testthat.R
│   ├── testthat/
│   │   ├── test_utils.R            # Utilities tests
│   │   ├── test_utils_metrics.R    # Metrics tests
│   │   ├── test_db_utils.R         # DB tests
│   │   └── ...
│   └── fixtures/                   # Test data
│
├── docs/
│   ├── architecture/
│   │   ├── ARCHITECTURE.md         # System overview
│   │   └── DATA_FLOW.md            # Data pipeline
│   ├── algorithms/
│   │   ├── EPIDEMIOLOGY.md
│   │   ├── FORECASTING.md
│   │   └── ...
│   └── guides/
│       ├── DEV_SETUP.md
│       └── TESTING.md
│
├── logs/                           # Application logs (git-ignored)
├── DESCRIPTION                     # Package metadata
├── NAMESPACE
├── renv.lock                       # Dependency lock
└── README.md                       # This file
```

## Testing

```bash
# Run all tests
devtools::test()

# Run with coverage report
library(covr)
report(package_coverage())

# Run specific test file
testthat::test_file("tests/testthat/test_utils.R")

# Run tests matching pattern
testthat::test_file("tests/testthat/", filter = "metrics")

# Watch mode (rerun on file change)
testthat::watch_test_dir("tests/testthat/")
```

## Logging

Logs are written to `logs/malaria_shiny_YYYYMMDD.log` in JSON format.

```r
# View logs
logs <- jsonlite::read_json("logs/malaria_shiny_20260328.log", simplifyDataFrame = TRUE)
View(logs)

# Filter for errors
library(dplyr)
logs %>%
  filter(level == "ERROR") %>%
  select(timestamp, message, error_message)

# Setup in development
setup_logging(env = "dev", level = "DEBUG")  # Verbose
```

## Profiling & Performance

```bash
# Profile application startup
profvis::profvis({
  runApp()
})

# Profile specific function
library(profvis)
profvis(
  mod_forecast_server("forecast_test", db_conn)
)
```

## Deployment

See `docs/guides/DEPLOYMENT.md` for:
- Posit Connect Cloud setup
- Docker containerization
- Environment variables configuration

---
```

---

## Checklist: WEEK 1-2 Deliverables

**Week 1**:
- [ ] testthat infrastructure set up (`tests/testthat.R`)
- [ ] 80+ unit tests for `utils.R` (17 tests minimum)
- [ ] Coverage report >70% on utilities
- [ ] CI/CD GitHub Actions workflow (optional but recommended)

**Week 2**:
- [ ] Structured logging configured (`R/config_logging.R`)
- [ ] Logging integrated into 3 modules (forecast, predictions, epidemio)
- [ ] ARCHITECTURE.md documented
- [ ] 5 algorithm pages with formulas
- [ ] README.md updated with testing & logging sections

**Metrics**:
- ✅ Test coverage: 0% → 70%+ (utilities)
- ✅ Code quality: Basic → Measurable
- ✅ Documentation: 30% → 70%+
- ✅ Onboarding time: 1 day → 2 hours

---

## Commands to Execute Now

Copy-paste in RStudio console:

```r
# 1. Setup testthat
usethis::use_testthat(3)

# 2. Create first test file
file.create("tests/testthat/test_utils.R")

# 3. Create logging config
file.create("R/config_logging.R")

# 4. Create docs folder
dir.create("docs/architecture", recursive = TRUE)
dir.create("docs/algorithms", recursive = TRUE)
dir.create("docs/guides", recursive = TRUE)

# 5. Run tests (after adding test code)
devtools::test()

# 6. Generate coverage report
library(covr)
report(package_coverage())
```

---

**Ready to start? Let me know if you'd like me to create the first test file with full content!**

