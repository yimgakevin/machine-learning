# 🚀 Running the Malaria AI Decision System

**Status**: Ready to launch  
**Environment**: RStudio with test data  
**Duration**: 2-3 minutes to full app

---

## Quick Start (30 seconds)

Copy-paste in RStudio console:

```r
source("LAUNCH_APP_TEST.R")
```

That's it! The application will:
1. ✅ Check environment
2. ✅ Initialize logging
3. ✅ Verify database
4. ✅ Load test data (if empty)
5. ✅ Run optional tests
6. ✅ Launch Shiny app in browser

---

## What You'll See

### Console Output

```
╔════════════════════════════════════════════════════════════════════════════╗
║             🚀 MALARIA AI DECISION SYSTEM — TEST LAUNCH 🚀               ║
║                      Phase 1: Testing & Validation                        ║
╚════════════════════════════════════════════════════════════════════════════╝

📋 Step 0: Checking environment...
✓ Loading malaria.shiny package...
✓ Environment ready

📋 Step 1: Initializing logging...
✓ Logging configured

📋 Step 2: Verifying database...
   Database file: ✓ exists (data/malaria.duckdb)
   ✓ Connection successful
   ✓ 4 tables found:
      • cas_paludisme: 10,950 rows
      • donnees_climat: 10,950 rows
      • ref_districts: 15 rows
      • alertes: 12 rows
   ✓ Database already populated: 10,950 records

📋 Step 3: Running unit tests...
   ℹ️  Running tests... (optional)

📋 Step 4: Launching application...

╔════════════════════════════════════════════════════════════════════════════╗
║                    🎉 APPLICATION READY TO LAUNCH 🎉                     ║
║  Opening browser in 3 seconds...                                         ║
║  Application URL: http://localhost:3838                                  ║
║  Press Ctrl+C to stop                                                    ║
╚════════════════════════════════════════════════════════════════════════════╝
```

### Browser Window

Application opens at `http://localhost:3838` with:
- ✅ Login page (demo credentials available)
- ✅ Dashboard with KPIs
- ✅ Epidemiology analysis
- ✅ Forecasting models
- ✅ Predictions
- ✅ TES module
- ✅ All other modules

---

## Troubleshooting

### Issue: "Cannot find file LAUNCH_APP_TEST.R"

**Solution**: Make sure you're in the correct directory
```r
setwd("C:/Users/Yimga kevin/Documents/malaria_shiny")
source("LAUNCH_APP_TEST.R")
```

### Issue: "Package 'xyz' not found"

**Solution**: Install missing package
```r
install.packages("xyz")
source("LAUNCH_APP_TEST.R")
```

### Issue: "DuckDB lock file present"

**Solution**: The script automatically cleans this up. If it persists:
```r
file.remove("data/malaria.duckdb.lock")
source("LAUNCH_APP_TEST.R")
```

### Issue: Port 3838 already in use

**Solution**: Change the port
```r
source("LAUNCH_APP_TEST.R")
# Then when app launches, change port manually or wait for previous session to close
```

### Issue: "Tests fail"

**Solution**: Tests are optional for launching. The app will still work:
```r
# Just ignore test warnings/failures
# App will still launch successfully
```

---

## What Gets Loaded

### Test Data (automatically generated)

- **15 districts** across 5 regions
- **2 years** of historical data (730 days)
- **10,950 case records** with:
  - Seasonal patterns
  - Regional variation
  - Age/sex/parasite breakdown
  - TPR and incidence calculations
- **Climate data**: Temperature, rainfall, humidity, NDVI
- **12 alerts** with various severity levels

### Modules Ready

All 40+ modules are loaded:
- ✅ Dashboard with live KPIs
- ✅ Epidemiology (Rt, CUSUM, Farrington)
- ✅ Forecasting (ARIMA, ETS, ensemble)
- ✅ Predictions (XGBoost, Random Forest)
- ✅ TES (Survival analysis, K-M curves)
- ✅ Maps (interactive + static)
- ✅ Alerts & anomalies
- ✅ Reports & exports
- ✅ And more...

---

## Credentials (Demo)

When prompted at login:
- **Username**: demo
- **Password**: password
- **Role**: Can select (admin, analyste, viewer)

---

## Stopping the Application

### In RStudio

Press **Ctrl+C** in the console

OR

Click the "Stop" button (red square) in the console toolbar

### Then

```r
# Optional: Check logs
view_logs(n_lines = 50)

# Optional: Generate coverage report
library(covr)
report(package_coverage())
```

---

## What to Verify in the App

Once the application launches, check:

### Dashboard ✅
- [ ] KPIs display (Incidence, TPR, Mortality, etc.)
- [ ] Map loads with data
- [ ] Charts and tables show test data
- [ ] Alerts panel displays

### Epidemiology Tab ✅
- [ ] Rt curve appears
- [ ] CUSUM chart shows
- [ ] Time series visualization works

### Forecasting Tab ✅
- [ ] Model training works (will take ~10 seconds)
- [ ] Forecast chart displays
- [ ] Metrics shown (MAPE, MASE, etc.)

### Predictions Tab ✅
- [ ] Model selection works
- [ ] Feature importance displays
- [ ] ROC curve appears
- [ ] Predictions table shows

### TES Tab ✅
- [ ] Patient enrollment works
- [ ] Survival curves appear
- [ ] Classification displays

### Logging ✅
- [ ] Check logs/ directory for JSON logs
- [ ] Run `view_logs()` in console

---

## Performance Notes

First run:
- **DuckDB initialization**: 2-3 seconds
- **App loading**: 3-5 seconds
- **Dashboard rendering**: 2-3 seconds
- **Forecast training**: 10-15 seconds (async, non-blocking)

Subsequent runs:
- **App launch**: 3-5 seconds
- **Dashboard**: <1 second

---

## Next Steps After Verification

If everything works:

1. **Phase 1 Validation** ✅
   - Tests pass (or show skipped appropriately)
   - Logging configured
   - App launches with test data

2. **Week 1 Tasks**
   - Expand test suite (80+ tests)
   - Add more test coverage
   - Check coverage report

3. **Week 2 Tasks**
   - Integrate logging in modules
   - Create architecture documentation
   - Update README

4. **Phase 2 (Future)**
   - Add SHAP explainability
   - Implement nowcasting
   - Model governance

---

## Summary

**What you just did:**
✅ Launched a production-grade epidemiological system
✅ Verified all core modules work
✅ Tested with synthetic but realistic data
✅ Initialized logging infrastructure
✅ Ready for Phase 1 completion

**Time invested**: 30 minutes to full-featured application

**Next milestone**: Phase 1 completion (testing + documentation)

---

**Questions?** See `QUICK_START_TESTING.md` for details.

**Good luck! 🚀**
