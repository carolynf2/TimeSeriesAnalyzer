# ============================================================================
# TIME SERIES ANALYSIS - DEMONSTRATION SCRIPT
# ============================================================================
#
# This script demonstrates all features of the Time Series Analysis System
#
# Before running, make sure to source the main file:
# source("time_series_analysis.R")
#
# ============================================================================

# Load the main system
source("time_series_analysis.R")

# ============================================================================
# SETUP: INSTALL AND LOAD PACKAGES
# ============================================================================

cat("\n=== STEP 1: Package Setup ===\n")
cat("Installing and loading required packages...\n")

setup_ts_packages()

cat("\nPackages loaded successfully!\n")

# ============================================================================
# EXAMPLE 1: QUICK ANALYSIS WITH BUILT-IN DATASET
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  EXAMPLE 1: Quick Analysis - AirPassengers Dataset          ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("The AirPassengers dataset contains monthly totals of international\n")
cat("airline passengers from 1949 to 1960. It's a classic dataset showing\n")
cat("clear trend and seasonal patterns.\n\n")

# Run quick analysis
results_1 <- quick_analysis(
  dataset_name = "AirPassengers",
  forecast_periods = 24,           # Forecast 2 years ahead
  decomposition_method = "stl",     # Use STL decomposition
  save_plots = FALSE                # Don't save plots (display only)
)

cat("\nKey Insights from AirPassengers Analysis:\n")
cat("- The data shows strong upward trend\n")
cat("- Clear seasonal pattern with 12-month cycle\n")
cat("- Multiplicative seasonality (amplitude increases over time)\n")
cat("- ARIMA model automatically selected based on AIC/BIC\n\n")

# Access individual results
cat("Model used:", results_1$model$method, "\n")
cat("Forecast for next month:", round(results_1$forecast$mean[1], 0), "passengers\n")

Sys.sleep(2)  # Pause for viewing

# ============================================================================
# EXAMPLE 2: SUNSPOTS - LONG-TERM CYCLES
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  EXAMPLE 2: Sunspots Dataset - Long-term Cycles             ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("The sunspots dataset contains monthly mean sunspot numbers from\n")
cat("1749 to 1983. It exhibits famous ~11-year solar cycles.\n\n")

# Analyze sunspots
results_2 <- quick_analysis(
  dataset_name = "sunspots",
  forecast_periods = 12,
  decomposition_method = "stl",
  save_plots = FALSE
)

cat("\nKey Insights from Sunspots Analysis:\n")
cat("- Exhibits irregular but recurring cycles\n")
cat("- No clear annual seasonality (monthly frequency)\n")
cat("- Peaks and troughs follow roughly 11-year solar cycle\n")
cat("- ARIMA captures the cyclical nature of the data\n\n")

Sys.sleep(2)

# ============================================================================
# EXAMPLE 3: STEP-BY-STEP DETAILED ANALYSIS
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  EXAMPLE 3: Step-by-Step Analysis - CO2 Dataset             ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("Now let's walk through each step of the analysis process in detail\n")
cat("using the atmospheric CO2 concentration dataset.\n\n")

# Step 1: Load data
cat("--- Step 1: Loading Data ---\n")
co2_data <- load_time_series("builtin", dataset_name = "co2")

# Step 2: Validate
cat("\n--- Step 2: Data Validation ---\n")
co2_validation <- validate_ts_data(co2_data, min_length = 24)
co2_clean <- co2_validation$data

# Step 3: Visualize
cat("\n--- Step 3: Visualize Time Series ---\n")
p1 <- plot_time_series(co2_clean, title = "Atmospheric CO2 Concentration", show_trend = TRUE)
print(p1)

Sys.sleep(1)

# Step 4: Decompose
cat("\n--- Step 4: Decomposition ---\n")
co2_decomp <- decompose_series(co2_clean, method = "stl")
plot_decomposition(co2_decomp, title = "CO2 Decomposition (STL)")

Sys.sleep(1)

# Step 5: Stationarity tests
cat("\n--- Step 5: Stationarity Testing ---\n")
co2_stationarity <- test_stationarity(co2_clean)

# Step 6: ACF/PACF
cat("\n--- Step 6: Autocorrelation Analysis ---\n")
plot_acf_pacf(co2_clean, lag_max = 50)

Sys.sleep(1)

# Step 7: Fit ARIMA automatically
cat("\n--- Step 7: Automatic ARIMA Model Selection ---\n")
co2_model_auto <- fit_arima_auto(co2_clean, seasonal = TRUE)

# Step 8: Model diagnostics
cat("\n--- Step 8: Model Diagnostics ---\n")
co2_diagnostics <- diagnose_model(co2_model_auto)
plot_residual_diagnostics(co2_model_auto)

Sys.sleep(1)

# Step 9: Generate forecast
cat("\n--- Step 9: Forecasting ---\n")
co2_forecast <- generate_forecast(co2_model_auto, horizon = 24, level = c(80, 95))
p2 <- plot_forecast(co2_forecast, title = "CO2 Forecast - 24 Months Ahead")
print(p2)

Sys.sleep(1)

# Step 10: Accuracy metrics
cat("\n--- Step 10: Accuracy Metrics ---\n")
co2_accuracy <- calculate_accuracy(co2_forecast)

cat("\nInterpretation of Accuracy Metrics:\n")
cat("- RMSE: Root Mean Squared Error (lower is better)\n")
cat("- MAE: Mean Absolute Error (lower is better)\n")
cat("- MAPE: Mean Absolute Percentage Error (lower is better)\n")
cat("- MASE: Mean Absolute Scaled Error (<1 better than naive forecast)\n\n")

Sys.sleep(2)

# ============================================================================
# EXAMPLE 4: MANUAL ARIMA MODEL SPECIFICATION
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  EXAMPLE 4: Manual ARIMA Specification                      ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("Sometimes you want to specify the ARIMA parameters manually\n")
cat("based on ACF/PACF analysis or domain knowledge.\n\n")

# Fit manual ARIMA(1,1,1) model to AirPassengers
cat("Fitting ARIMA(1,1,1) with seasonal component to AirPassengers...\n\n")

airp_data <- AirPassengers

# Manual specification
manual_model <- fit_arima_manual(
  ts_data = airp_data,
  order = c(1, 1, 1),                  # ARIMA(1,1,1)
  seasonal_order = c(1, 1, 1, 12)      # Seasonal ARIMA with period 12
)

# Compare with auto.arima
cat("\nNow let's compare with auto.arima...\n")
auto_model <- fit_arima_auto(airp_data, seasonal = TRUE)

cat("\nModel Comparison:\n")
cat("Manual ARIMA(1,1,1)(1,1,1)[12]:\n")
cat("  AIC:", round(AIC(manual_model), 2), "\n")
cat("  BIC:", round(BIC(manual_model), 2), "\n\n")

cat("Auto-selected", auto_model$method, ":\n")
cat("  AIC:", round(AIC(auto_model), 2), "\n")
cat("  BIC:", round(BIC(auto_model), 2), "\n\n")

cat("Interpretation: Lower AIC/BIC indicates better model fit.\n")
cat("The auto.arima() function typically finds the optimal parameters.\n\n")

Sys.sleep(2)

# ============================================================================
# EXAMPLE 5: TRAIN/TEST SPLIT VALIDATION
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  EXAMPLE 5: Train/Test Split Validation                     ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("To properly evaluate forecast accuracy, we can hold out recent data\n")
cat("as a test set and compare predictions against actual values.\n\n")

# Use AirPassengers with 12-month holdout
airp_full <- AirPassengers
n_test <- 12

# Split into train and test
train_end <- length(airp_full) - n_test
airp_train <- window(airp_full, end = time(airp_full)[train_end])
airp_test <- window(airp_full, start = time(airp_full)[train_end + 1])

cat("Training set:", length(airp_train), "months\n")
cat("Test set:", length(airp_test), "months\n\n")

# Fit model on training data
cat("Fitting model on training data only...\n")
train_model <- fit_arima_auto(airp_train, seasonal = TRUE)

# Forecast test period
cat("\nForecasting", n_test, "months ahead...\n")
test_forecast <- generate_forecast(train_model, horizon = n_test)

# Calculate accuracy against actual test data
cat("\nComparing forecast against actual test data:\n")
test_accuracy <- calculate_accuracy(test_forecast, airp_test)

cat("\nActual vs Forecasted (first 6 test periods):\n")
comparison_df <- data.frame(
  Period = 1:6,
  Actual = round(as.numeric(airp_test)[1:6], 0),
  Forecast = round(as.numeric(test_forecast$mean)[1:6], 0),
  Error = round(as.numeric(airp_test)[1:6] - as.numeric(test_forecast$mean)[1:6], 0)
)
print(comparison_df)

cat("\nThis validation approach gives you confidence in out-of-sample\n")
cat("forecast performance before making future predictions.\n\n")

Sys.sleep(2)

# ============================================================================
# EXAMPLE 6: COMPREHENSIVE PIPELINE WITH OUTPUTS
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  EXAMPLE 6: Full Pipeline with File Exports                 ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("The time_series_pipeline() function provides complete control\n")
cat("and can save all outputs to a specified directory.\n\n")

# Create output directory
output_folder <- "ts_output_demo"
if (!dir.exists(output_folder)) {
  dir.create(output_folder)
}

cat("Running comprehensive pipeline...\n")
cat("Outputs will be saved to:", output_folder, "\n\n")

pipeline_results <- time_series_pipeline(
  data_source = "builtin",
  dataset_name = "AirPassengers",
  decomposition_method = "stl",
  model_type = "auto",
  forecast_horizon = 24,
  test_size = 12,               # Hold out 12 months for testing
  save_outputs = TRUE,
  output_dir = output_folder
)

cat("\nPipeline completed! Check the output folder for:\n")
cat("  - decomposition.png: Decomposition plot\n")
cat("  - acf_pacf.png: Autocorrelation plots\n")
cat("  - residual_diagnostics.png: Diagnostic plots\n")
cat("  - forecast.png: Forecast visualization\n")
cat("  - forecast.csv: Forecast values with confidence intervals\n")
cat("  - summary_report.txt: Text summary of analysis\n\n")

Sys.sleep(2)

# ============================================================================
# EXAMPLE 7: ANALYZING DIFFERENT TYPES OF TIME SERIES
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  EXAMPLE 7: Comparing Different Time Series Patterns        ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("Let's compare three datasets with different characteristics:\n\n")

# Lynx: No clear seasonality, irregular cycles
cat("1. LYNX DATA (Annual Canadian lynx trappings)\n")
cat("   - Annual data (no within-year seasonality)\n")
cat("   - Irregular cycles (~10 years)\n")
cat("   - Non-seasonal ARIMA expected\n\n")

lynx_results <- quick_analysis("lynx", forecast_periods = 10, save_plots = FALSE)

Sys.sleep(1)

# NH Temp: Annual data, possible trend
cat("\n2. NEW HAVEN TEMPERATURE (Annual average)\n")
cat("   - Annual data\n")
cat("   - Possible long-term trend\n")
cat("   - Low frequency, challenging to forecast\n\n")

nhtemp_results <- quick_analysis("nhtemp", forecast_periods = 10, save_plots = FALSE)

Sys.sleep(2)

# ============================================================================
# EXAMPLE 8: INTERPRETING RESULTS
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  EXAMPLE 8: How to Interpret Your Results                   ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("UNDERSTANDING YOUR OUTPUT:\n")
cat("==========================\n\n")

cat("1. STATIONARITY TESTS:\n")
cat("   - ADF Test (Augmented Dickey-Fuller):\n")
cat("     * p < 0.05: Series is stationary (good for ARIMA)\n")
cat("     * p >= 0.05: Series is non-stationary (needs differencing)\n\n")

cat("   - KPSS Test:\n")
cat("     * p >= 0.05: Series is stationary\n")
cat("     * p < 0.05: Series is non-stationary\n\n")

cat("2. ARIMA PARAMETERS:\n")
cat("   - ARIMA(p, d, q)(P, D, Q)[m]\n")
cat("     * p: AR (autoregressive) order\n")
cat("     * d: Differencing order\n")
cat("     * q: MA (moving average) order\n")
cat("     * P, D, Q, m: Seasonal components\n\n")

cat("3. MODEL FIT STATISTICS:\n")
cat("   - AIC/BIC: Lower is better (use for model comparison)\n")
cat("   - Log Likelihood: Higher is better\n\n")

cat("4. RESIDUAL DIAGNOSTICS:\n")
cat("   - Ljung-Box Test:\n")
cat("     * p > 0.05: Good (no significant autocorrelation in residuals)\n")
cat("     * p <= 0.05: Model may need improvement\n\n")

cat("   - Shapiro-Wilk Test:\n")
cat("     * p > 0.05: Residuals are approximately normal (good)\n")
cat("     * p <= 0.05: Residuals may not be normal (check Q-Q plot)\n\n")

cat("5. FORECAST ACCURACY:\n")
cat("   - MAE: Mean Absolute Error (same units as data)\n")
cat("   - RMSE: Root Mean Squared Error (penalizes large errors)\n")
cat("   - MAPE: Mean Absolute Percentage Error (% scale)\n")
cat("   - MASE: Mean Absolute Scaled Error:\n")
cat("     * < 1: Better than naive forecast\n")
cat("     * > 1: Worse than naive forecast\n\n")

cat("6. CONFIDENCE INTERVALS:\n")
cat("   - 80% CI: Narrower interval (higher confidence of being wrong)\n")
cat("   - 95% CI: Wider interval (more conservative)\n")
cat("   Forecasts further in the future have wider intervals\n\n")

# ============================================================================
# EXAMPLE 9: COMMON ISSUES AND SOLUTIONS
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  EXAMPLE 9: Troubleshooting Common Issues                   ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("COMMON PROBLEMS AND SOLUTIONS:\n")
cat("==============================\n\n")

cat("PROBLEM 1: 'Series is too short for decomposition'\n")
cat("SOLUTION: Need at least 2 complete seasonal cycles\n")
cat("          For monthly data (freq=12), need 24+ observations\n\n")

cat("PROBLEM 2: 'Model fails to converge'\n")
cat("SOLUTION: - Try different ARIMA parameters\n")
cat("          - Check for outliers or data quality issues\n")
cat("          - Consider transforming data (log, Box-Cox)\n\n")

cat("PROBLEM 3: 'Wide forecast confidence intervals'\n")
cat("SOLUTION: This is normal for:\n")
cat("          - Longer forecast horizons\n")
cat("          - Volatile time series\n")
cat("          - Limited historical data\n\n")

cat("PROBLEM 4: 'Residuals show autocorrelation'\n")
cat("SOLUTION: - Try different ARIMA orders\n")
cat("          - Check for missed seasonal patterns\n")
cat("          - Consider adding external regressors\n\n")

cat("PROBLEM 5: 'Forecast looks unrealistic'\n")
cat("SOLUTION: - Validate model on test set\n")
cat("          - Check for structural breaks in data\n")
cat("          - Consider if recent trends will continue\n")
cat("          - ARIMA assumes patterns continue\n\n")

# ============================================================================
# EXAMPLE 10: CSV IMPORT WORKFLOW
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  EXAMPLE 10: Working with Your Own CSV Data                 ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("To analyze your own data from a CSV file:\n\n")

cat("1. PREPARE YOUR CSV FILE:\n")
cat("   Your CSV should have two columns:\n")
cat("   - date: Date column (YYYY-MM-DD, YYYY-MM, or YYYY)\n")
cat("   - value: Numeric values\n\n")

cat("   Example CSV structure:\n")
cat("   date,value\n")
cat("   2020-01-01,125.3\n")
cat("   2020-02-01,132.7\n")
cat("   2020-03-01,128.1\n")
cat("   ...\n\n")

cat("2. LOAD AND ANALYZE:\n")
cat("   results <- quick_analysis(\n")
cat("     'your_data.csv',\n")
cat("     forecast_periods = 12,\n")
cat("     save_plots = TRUE,\n")
cat("     output_dir = 'my_analysis'\n")
cat("   )\n\n")

cat("3. OR USE THE FULL PIPELINE:\n")
cat("   results <- time_series_pipeline(\n")
cat("     data_source = 'csv',\n")
cat("     file_path = 'your_data.csv',\n")
cat("     forecast_horizon = 12,\n")
cat("     save_outputs = TRUE,\n")
cat("     output_dir = 'my_analysis'\n")
cat("   )\n\n")

# ============================================================================
# SUMMARY AND NEXT STEPS
# ============================================================================

cat("\n\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║                    DEMONSTRATION COMPLETE                    ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n\n")

cat("You've seen:\n")
cat("✓ Quick analysis with built-in datasets\n")
cat("✓ Step-by-step detailed analysis\n")
cat("✓ Manual vs automatic ARIMA specification\n")
cat("✓ Train/test split validation\n")
cat("✓ Full pipeline with file exports\n")
cat("✓ Different types of time series\n")
cat("✓ How to interpret results\n")
cat("✓ Troubleshooting tips\n")
cat("✓ CSV import workflow\n\n")

cat("NEXT STEPS:\n")
cat("-----------\n")
cat("1. Try analyzing your own data\n")
cat("2. Experiment with different ARIMA parameters\n")
cat("3. Compare decomposition methods (STL vs classical)\n")
cat("4. Use train/test split to validate forecast accuracy\n")
cat("5. Save and share your analysis outputs\n\n")

cat("USEFUL FUNCTIONS:\n")
cat("-----------------\n")
cat("quick_analysis()        - One-line complete analysis\n")
cat("time_series_pipeline()  - Full pipeline with control\n")
cat("load_time_series()      - Load data\n")
cat("decompose_series()      - Decompose into components\n")
cat("test_stationarity()     - Test for stationarity\n")
cat("fit_arima_auto()        - Automatic ARIMA fitting\n")
cat("fit_arima_manual()      - Manual ARIMA specification\n")
cat("generate_forecast()     - Create forecasts\n")
cat("calculate_accuracy()    - Compute accuracy metrics\n\n")

cat("For detailed help on any function, use: ?function_name\n")
cat("Example: ?quick_analysis\n\n")

cat("Happy forecasting!\n\n")

cat("═══════════════════════════════════════════════════════════════\n\n")
