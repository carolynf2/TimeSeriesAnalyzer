# ============================================================================
# TIME SERIES ANALYSIS PROGRAM
# Version 1.0
# ============================================================================
#
# Comprehensive time series analysis tool for decomposition, forecasting,
# and visualization using classical methods and ARIMA modeling.
#
# Required R version: 4.0+
#
# Author: Time Series Analysis System
# License: MIT
#
# ============================================================================

# ============================================================================
# PACKAGE SETUP
# ============================================================================

#' Setup Required Packages
#'
#' Installs and loads all required packages for time series analysis
#'
#' @export
setup_ts_packages <- function() {
  required_packages <- c(
    "forecast",      # ARIMA modeling and forecasting
    "ggplot2",       # Advanced visualization
    "gridExtra",     # Multi-panel plots
    "tseries",       # Stationarity tests
    "dplyr",         # Data manipulation
    "lubridate",     # Date handling
    "knitr",         # Report generation
    "rmarkdown"      # Markdown reports
  )

  new_packages <- required_packages[!(required_packages %in% installed.packages()[,"Package"])]

  if(length(new_packages) > 0) {
    message("Installing missing packages: ", paste(new_packages, collapse = ", "))
    install.packages(new_packages, dependencies = TRUE)
  }

  # Load all packages
  suppressPackageStartupMessages({
    lapply(required_packages, library, character.only = TRUE)
  })

  message("All required packages loaded successfully!")
  invisible(TRUE)
}

# ============================================================================
# MODULE 1: DATA LOADING AND VALIDATION
# ============================================================================

#' Load Time Series Data
#'
#' Load time series from built-in datasets or CSV files
#'
#' @param source Either "builtin" or "csv"
#' @param dataset_name Name of built-in dataset (if source = "builtin")
#' @param file_path Path to CSV file (if source = "csv")
#' @param date_col Name of date column in CSV (default: "date")
#' @param value_col Name of value column in CSV (default: "value")
#' @param frequency Frequency of time series (e.g., 12 for monthly, 4 for quarterly)
#' @return ts object
#' @export
load_time_series <- function(source = "builtin", dataset_name = NULL,
                             file_path = NULL, date_col = "date",
                             value_col = "value", frequency = NULL) {

  if (source == "builtin") {
    if (is.null(dataset_name)) {
      stop("Please specify dataset_name for built-in datasets")
    }

    # Load built-in dataset
    available_datasets <- c("AirPassengers", "sunspots", "lynx", "co2", "nhtemp")

    if (!(dataset_name %in% available_datasets)) {
      stop("Dataset not found. Available datasets: ",
           paste(available_datasets, collapse = ", "))
    }

    ts_data <- get(dataset_name)

    if (!is.ts(ts_data)) {
      stop("Selected dataset is not a time series object")
    }

    message("Loaded built-in dataset: ", dataset_name)
    message("  Length: ", length(ts_data), " observations")
    message("  Frequency: ", frequency(ts_data))
    message("  Start: ", paste(start(ts_data), collapse = "-"))
    message("  End: ", paste(end(ts_data), collapse = "-"))

    return(ts_data)

  } else if (source == "csv") {
    if (is.null(file_path)) {
      stop("Please specify file_path for CSV import")
    }

    if (!file.exists(file_path)) {
      stop("File not found: ", file_path)
    }

    # Read CSV
    data <- read.csv(file_path, stringsAsFactors = FALSE)

    # Validate columns
    if (!(date_col %in% names(data))) {
      stop("Date column '", date_col, "' not found in CSV")
    }
    if (!(value_col %in% names(data))) {
      stop("Value column '", value_col, "' not found in CSV")
    }

    # Parse dates
    dates <- as.Date(data[[date_col]])
    values <- as.numeric(data[[value_col]])

    # Check for NA values
    if (any(is.na(values))) {
      warning("Missing values detected. Will be handled by interpolation.")
    }

    # Determine frequency if not specified
    if (is.null(frequency)) {
      date_diff <- median(diff(dates), na.rm = TRUE)
      frequency <- ifelse(date_diff <= 1, 365,
                         ifelse(date_diff <= 7, 52,
                               ifelse(date_diff <= 31, 12, 4)))
      message("Auto-detected frequency: ", frequency)
    }

    # Create ts object
    ts_data <- ts(values, frequency = frequency)

    message("Loaded CSV file: ", file_path)
    message("  Length: ", length(ts_data), " observations")
    message("  Frequency: ", frequency)

    return(ts_data)

  } else {
    stop("Source must be 'builtin' or 'csv'")
  }
}

#' Validate Time Series Data
#'
#' Check data quality and handle missing values
#'
#' @param ts_data Time series object
#' @param min_length Minimum required length
#' @return List with validation results and cleaned data
#' @export
validate_ts_data <- function(ts_data, min_length = NULL) {

  validation <- list()
  issues <- character()

  # Check if ts object
  if (!is.ts(ts_data)) {
    stop("Data must be a time series (ts) object")
  }

  # Check minimum length
  if (!is.null(min_length) && length(ts_data) < min_length) {
    issues <- c(issues, paste("Series length", length(ts_data),
                             "is less than minimum", min_length))
  }

  # Check for missing values
  n_missing <- sum(is.na(ts_data))
  if (n_missing > 0) {
    pct_missing <- round(n_missing / length(ts_data) * 100, 1)
    issues <- c(issues, paste(n_missing, "missing values (", pct_missing, "%)"))

    # Interpolate missing values
    ts_data <- na.interp(ts_data)
    validation$interpolated <- TRUE
  } else {
    validation$interpolated <- FALSE
  }

  # Check for constant values
  if (sd(ts_data, na.rm = TRUE) == 0) {
    issues <- c(issues, "All values are constant (no variation)")
  }

  # Check for outliers
  z_scores <- scale(ts_data)
  n_outliers <- sum(abs(z_scores) > 3, na.rm = TRUE)
  if (n_outliers > 0) {
    validation$n_outliers <- n_outliers
  }

  validation$length <- length(ts_data)
  validation$frequency <- frequency(ts_data)
  validation$issues <- issues
  validation$data <- ts_data

  # Print validation report
  cat("\n=== TIME SERIES VALIDATION ===\n")
  cat("Length:", validation$length, "observations\n")
  cat("Frequency:", validation$frequency, "\n")

  if (length(issues) > 0) {
    cat("\nISSUES DETECTED:\n")
    for (issue in issues) {
      cat("  -", issue, "\n")
    }
  } else {
    cat("\nNo issues detected!\n")
  }
  cat("==============================\n\n")

  return(validation)
}

#' Handle Missing Values
#'
#' Interpolate missing values in time series
#'
#' @param ts_data Time series object
#' @param method Interpolation method ("linear" or "spline")
#' @return Time series with interpolated values
#' @export
handle_missing_values <- function(ts_data, method = "linear") {

  n_missing <- sum(is.na(ts_data))

  if (n_missing == 0) {
    message("No missing values to handle")
    return(ts_data)
  }

  message("Interpolating ", n_missing, " missing values using ", method, " method")

  if (method == "linear") {
    ts_clean <- na.interp(ts_data, linear = TRUE)
  } else if (method == "spline") {
    ts_clean <- na.interp(ts_data, linear = FALSE)
  } else {
    stop("Method must be 'linear' or 'spline'")
  }

  return(ts_clean)
}

# ============================================================================
# MODULE 2: TIME SERIES DECOMPOSITION
# ============================================================================

#' Decompose Time Series
#'
#' Separate time series into trend, seasonal, and random components
#'
#' @param ts_data Time series object
#' @param method "stl" or "classical"
#' @param type "additive" or "multiplicative" (for classical)
#' @return Decomposition object
#' @export
decompose_series <- function(ts_data, method = "stl", type = "additive") {

  freq <- frequency(ts_data)

  if (freq < 2) {
    warning("No seasonality detected (frequency < 2). Decomposition may not be meaningful.")
  }

  cat("\n=== TIME SERIES DECOMPOSITION ===\n")
  cat("Method:", method, "\n")

  if (method == "stl") {
    if (freq < 2) {
      stop("STL decomposition requires seasonal data (frequency >= 2)")
    }

    decomp <- stl(ts_data, s.window = "periodic", robust = TRUE)

    cat("STL Decomposition completed\n")
    cat("  Seasonal window: periodic\n")
    cat("  Robust: TRUE\n")

  } else if (method == "classical") {
    if (freq < 2) {
      stop("Classical decomposition requires seasonal data (frequency >= 2)")
    }

    cat("Type:", type, "\n")
    decomp <- decompose(ts_data, type = type)

  } else {
    stop("Method must be 'stl' or 'classical'")
  }

  cat("=================================\n\n")

  return(decomp)
}

# ============================================================================
# MODULE 3: STATIONARITY TESTING
# ============================================================================

#' Test for Stationarity
#'
#' Perform ADF and KPSS tests for stationarity
#'
#' @param ts_data Time series object
#' @return List with test results
#' @export
test_stationarity <- function(ts_data) {

  cat("\n=== STATIONARITY TESTS ===\n")

  # Augmented Dickey-Fuller test
  adf_test <- adf.test(ts_data)

  cat("\nAugmented Dickey-Fuller Test:\n")
  cat("  Test statistic:", round(adf_test$statistic, 4), "\n")
  cat("  p-value:", round(adf_test$p.value, 4), "\n")
  cat("  Interpretation:",
      ifelse(adf_test$p.value < 0.05,
             "STATIONARY (reject unit root)",
             "NON-STATIONARY (fail to reject unit root)"), "\n")

  # KPSS test
  kpss_test <- kpss.test(ts_data)

  cat("\nKPSS Test:\n")
  cat("  Test statistic:", round(kpss_test$statistic, 4), "\n")
  cat("  p-value:", round(kpss_test$p.value, 4), "\n")
  cat("  Interpretation:",
      ifelse(kpss_test$p.value < 0.05,
             "NON-STATIONARY (reject stationarity)",
             "STATIONARY (fail to reject stationarity)"), "\n")

  # Overall assessment
  cat("\nOverall Assessment:\n")
  if (adf_test$p.value < 0.05 && kpss_test$p.value >= 0.05) {
    cat("  Series appears STATIONARY\n")
    stationary <- TRUE
  } else if (adf_test$p.value >= 0.05 && kpss_test$p.value < 0.05) {
    cat("  Series appears NON-STATIONARY\n")
    cat("  Recommendation: Apply differencing\n")
    stationary <- FALSE
  } else {
    cat("  Tests give conflicting results\n")
    cat("  Recommendation: Examine ACF/PACF plots\n")
    stationary <- NA
  }

  cat("==========================\n\n")

  results <- list(
    adf = adf_test,
    kpss = kpss_test,
    stationary = stationary
  )

  return(results)
}

# ============================================================================
# MODULE 4: ARIMA MODELING
# ============================================================================

#' Fit ARIMA Model (Automatic)
#'
#' Use auto.arima() to find optimal ARIMA parameters
#'
#' @param ts_data Time series object
#' @param seasonal Include seasonal component (default: TRUE)
#' @param max_p Maximum AR order (default: 5)
#' @param max_q Maximum MA order (default: 5)
#' @param max_P Maximum seasonal AR order (default: 2)
#' @param max_Q Maximum seasonal MA order (default: 2)
#' @return ARIMA model object
#' @export
fit_arima_auto <- function(ts_data, seasonal = TRUE,
                           max_p = 5, max_q = 5,
                           max_P = 2, max_Q = 2) {

  cat("\n=== AUTOMATIC ARIMA MODEL SELECTION ===\n")
  cat("Searching for optimal parameters...\n")

  model <- auto.arima(ts_data,
                      seasonal = seasonal,
                      max.p = max_p,
                      max.q = max_q,
                      max.P = max_P,
                      max.Q = max_Q,
                      stepwise = TRUE,
                      approximation = length(ts_data) > 150,
                      trace = FALSE)

  cat("\nOptimal Model Selected:\n")
  print(model)

  cat("\nModel Information:\n")
  cat("  AIC:", round(AIC(model), 2), "\n")
  cat("  BIC:", round(BIC(model), 2), "\n")
  cat("  Log Likelihood:", round(logLik(model), 2), "\n")

  cat("=======================================\n\n")

  return(model)
}

#' Fit ARIMA Model (Manual)
#'
#' Fit ARIMA model with user-specified parameters
#'
#' @param ts_data Time series object
#' @param order Vector c(p, d, q) for ARIMA order
#' @param seasonal_order Vector c(P, D, Q, m) for seasonal ARIMA
#' @return ARIMA model object
#' @export
fit_arima_manual <- function(ts_data, order = c(1, 1, 1),
                             seasonal_order = c(0, 0, 0, 0)) {

  cat("\n=== MANUAL ARIMA MODEL SPECIFICATION ===\n")
  cat("ARIMA order: (", paste(order, collapse = ", "), ")\n")

  if (sum(seasonal_order[1:3]) > 0) {
    cat("Seasonal order: (", paste(seasonal_order, collapse = ", "), ")\n")
    model <- Arima(ts_data, order = order, seasonal = seasonal_order)
  } else {
    model <- Arima(ts_data, order = order)
  }

  cat("\nModel fitted successfully\n")
  cat("  AIC:", round(AIC(model), 2), "\n")
  cat("  BIC:", round(BIC(model), 2), "\n")

  cat("========================================\n\n")

  return(model)
}

#' Diagnose ARIMA Model
#'
#' Perform diagnostic checks on fitted model
#'
#' @param model Fitted ARIMA model
#' @return List with diagnostic results
#' @export
diagnose_model <- function(model) {

  cat("\n=== MODEL DIAGNOSTICS ===\n")

  residuals <- residuals(model)

  # Check residual mean
  resid_mean <- mean(residuals, na.rm = TRUE)
  cat("Residual mean:", round(resid_mean, 6),
      ifelse(abs(resid_mean) < 0.01, "(Good)", "(Check model)"), "\n")

  # Ljung-Box test for residual autocorrelation
  lb_test <- Box.test(residuals, lag = 20, type = "Ljung-Box")

  cat("\nLjung-Box Test (residual autocorrelation):\n")
  cat("  Test statistic:", round(lb_test$statistic, 4), "\n")
  cat("  p-value:", round(lb_test$p.value, 4), "\n")
  cat("  Interpretation:",
      ifelse(lb_test$p.value > 0.05,
             "No significant autocorrelation (Good)",
             "Autocorrelation detected (Model may need improvement)"), "\n")

  # Shapiro-Wilk test for normality
  if (length(residuals) <= 5000) {
    sw_test <- shapiro.test(residuals)
    cat("\nShapiro-Wilk Test (normality of residuals):\n")
    cat("  Test statistic:", round(sw_test$statistic, 4), "\n")
    cat("  p-value:", round(sw_test$p.value, 4), "\n")
    cat("  Interpretation:",
        ifelse(sw_test$p.value > 0.05,
               "Residuals appear normal (Good)",
               "Residuals may not be normal (Check Q-Q plot)"), "\n")
  }

  cat("=========================\n\n")

  diagnostics <- list(
    residuals = residuals,
    residual_mean = resid_mean,
    ljung_box = lb_test,
    shapiro = if(length(residuals) <= 5000) sw_test else NULL
  )

  return(diagnostics)
}

# ============================================================================
# MODULE 5: FORECASTING
# ============================================================================

#' Generate Forecast
#'
#' Produce forecasts with confidence intervals
#'
#' @param model Fitted ARIMA model
#' @param horizon Number of periods to forecast
#' @param level Confidence levels (default: c(80, 95))
#' @return Forecast object
#' @export
generate_forecast <- function(model, horizon = 12, level = c(80, 95)) {

  cat("\n=== GENERATING FORECAST ===\n")
  cat("Forecast horizon:", horizon, "periods\n")
  cat("Confidence levels:", paste(level, "%", sep = "", collapse = ", "), "\n")

  forecast_obj <- forecast(model, h = horizon, level = level)

  cat("\nForecast Summary:\n")
  cat("  Mean forecast (next period):", round(forecast_obj$mean[1], 2), "\n")
  cat("  Mean forecast (final period):", round(forecast_obj$mean[horizon], 2), "\n")

  cat("===========================\n\n")

  return(forecast_obj)
}

#' Calculate Forecast Accuracy
#'
#' Compute accuracy metrics for forecast
#'
#' @param forecast_obj Forecast object
#' @param actual_values Actual observed values for comparison
#' @return Data frame with accuracy metrics
#' @export
calculate_accuracy <- function(forecast_obj, actual_values = NULL) {

  cat("\n=== FORECAST ACCURACY ===\n")

  if (is.null(actual_values)) {
    # Training set accuracy
    accuracy_metrics <- accuracy(forecast_obj)
    cat("Training Set Accuracy:\n")
  } else {
    # Test set accuracy
    accuracy_metrics <- accuracy(forecast_obj, actual_values)
    cat("Test Set Accuracy:\n")
  }

  print(round(accuracy_metrics, 3))

  cat("=========================\n\n")

  return(as.data.frame(accuracy_metrics))
}

# ============================================================================
# MODULE 6: VISUALIZATION
# ============================================================================

#' Plot Time Series
#'
#' Create time series plot with trend line
#'
#' @param ts_data Time series object
#' @param title Plot title
#' @param show_trend Add trend line (default: TRUE)
#' @return ggplot object
#' @export
plot_time_series <- function(ts_data, title = "Time Series Plot", show_trend = TRUE) {

  df <- data.frame(
    time = as.numeric(time(ts_data)),
    value = as.numeric(ts_data)
  )

  p <- ggplot(df, aes(x = time, y = value)) +
    geom_line(color = "steelblue", size = 0.8) +
    labs(title = title, x = "Time", y = "Value") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 14))

  if (show_trend) {
    p <- p + geom_smooth(method = "loess", se = FALSE, color = "red", linetype = "dashed")
  }

  return(p)
}

#' Plot Decomposition
#'
#' Create multi-panel decomposition plot
#'
#' @param decomp_obj Decomposition object from decompose_series()
#' @param title Plot title
#' @return Plot (printed to device)
#' @export
plot_decomposition <- function(decomp_obj, title = "Time Series Decomposition") {

  # Use base R plotting for decomposition (cleaner output)
  plot(decomp_obj, main = title)
  invisible(decomp_obj)
}

#' Plot ACF and PACF
#'
#' Create side-by-side ACF and PACF plots
#'
#' @param ts_data Time series object
#' @param lag_max Maximum lag to display
#' @return Combined plot
#' @export
plot_acf_pacf <- function(ts_data, lag_max = NULL) {

  par(mfrow = c(1, 2))

  acf(ts_data, lag.max = lag_max, main = "Autocorrelation Function (ACF)")
  pacf(ts_data, lag.max = lag_max, main = "Partial Autocorrelation Function (PACF)")

  par(mfrow = c(1, 1))

  invisible(NULL)
}

#' Plot Forecast
#'
#' Visualize forecast with confidence intervals
#'
#' @param forecast_obj Forecast object
#' @param title Plot title
#' @return ggplot object
#' @export
plot_forecast <- function(forecast_obj, title = "Forecast with Confidence Intervals") {

  autoplot(forecast_obj) +
    labs(title = title, x = "Time", y = "Value") +
    theme_minimal() +
    theme(plot.title = element_text(face = "bold", size = 14))
}

#' Plot Residual Diagnostics
#'
#' Create diagnostic plots for model residuals
#'
#' @param model Fitted ARIMA model
#' @return Combined plot
#' @export
plot_residual_diagnostics <- function(model) {

  residuals <- residuals(model)

  par(mfrow = c(2, 2))

  # Residuals vs time
  plot(residuals, main = "Residuals vs Time", ylab = "Residuals", type = "l")
  abline(h = 0, col = "red", lty = 2)

  # Histogram
  hist(residuals, main = "Histogram of Residuals", xlab = "Residuals", col = "lightblue")

  # Q-Q plot
  qqnorm(residuals, main = "Normal Q-Q Plot")
  qqline(residuals, col = "red")

  # ACF of residuals
  acf(residuals, main = "ACF of Residuals")

  par(mfrow = c(1, 1))

  invisible(NULL)
}

# ============================================================================
# MODULE 7: REPORTING AND EXPORT
# ============================================================================

#' Export Forecast to CSV
#'
#' Save forecast results to CSV file
#'
#' @param forecast_obj Forecast object
#' @param file_path Output file path
#' @param include_actuals Include historical actual values (default: FALSE)
#' @export
export_forecast <- function(forecast_obj, file_path, include_actuals = FALSE) {

  # Extract forecast values
  forecast_df <- data.frame(
    period = 1:length(forecast_obj$mean),
    point_forecast = as.numeric(forecast_obj$mean),
    lower_80 = as.numeric(forecast_obj$lower[, 1]),
    upper_80 = as.numeric(forecast_obj$upper[, 1]),
    lower_95 = as.numeric(forecast_obj$lower[, 2]),
    upper_95 = as.numeric(forecast_obj$upper[, 2])
  )

  write.csv(forecast_df, file_path, row.names = FALSE)
  message("Forecast exported to: ", file_path)

  invisible(forecast_df)
}

#' Generate Summary Report
#'
#' Create text-based summary of analysis
#'
#' @param ts_data Original time series
#' @param model Fitted ARIMA model
#' @param forecast_obj Forecast object
#' @param diagnostics Diagnostic results
#' @return Character string with report
#' @export
generate_summary_report <- function(ts_data, model, forecast_obj, diagnostics) {

  report <- paste0(
    "\n",
    "╔════════════════════════════════════════════════════════════╗\n",
    "║         TIME SERIES ANALYSIS SUMMARY REPORT                ║\n",
    "╚════════════════════════════════════════════════════════════╝\n\n",

    "DATA SUMMARY\n",
    "------------------------------------------------------------\n",
    "Length:              ", length(ts_data), " observations\n",
    "Frequency:           ", frequency(ts_data), "\n",
    "Mean:                ", round(mean(ts_data, na.rm = TRUE), 2), "\n",
    "Standard Deviation:  ", round(sd(ts_data, na.rm = TRUE), 2), "\n",
    "Minimum:             ", round(min(ts_data, na.rm = TRUE), 2), "\n",
    "Maximum:             ", round(max(ts_data, na.rm = TRUE), 2), "\n\n",

    "MODEL SPECIFICATION\n",
    "------------------------------------------------------------\n",
    "Model:               ", model$method, "\n",
    "AIC:                 ", round(AIC(model), 2), "\n",
    "BIC:                 ", round(BIC(model), 2), "\n",
    "Log Likelihood:      ", round(logLik(model), 2), "\n\n",

    "MODEL DIAGNOSTICS\n",
    "------------------------------------------------------------\n",
    "Residual Mean:       ", round(diagnostics$residual_mean, 6), "\n",
    "Ljung-Box p-value:   ", round(diagnostics$ljung_box$p.value, 4),
    " ", ifelse(diagnostics$ljung_box$p.value > 0.05, "(Good)", "(Check)"), "\n"
  )

  if (!is.null(diagnostics$shapiro)) {
    report <- paste0(report,
      "Shapiro-Wilk p-value:", round(diagnostics$shapiro$p.value, 4),
      " ", ifelse(diagnostics$shapiro$p.value > 0.05, "(Normal)", "(Non-normal)"), "\n"
    )
  }

  report <- paste0(report, "\n",
    "FORECAST SUMMARY\n",
    "------------------------------------------------------------\n",
    "Horizon:             ", length(forecast_obj$mean), " periods\n",
    "First forecast:      ", round(forecast_obj$mean[1], 2), "\n",
    "Last forecast:       ", round(forecast_obj$mean[length(forecast_obj$mean)], 2), "\n",
    "Average forecast:    ", round(mean(forecast_obj$mean), 2), "\n\n",

    "╔════════════════════════════════════════════════════════════╗\n",
    "║                    END OF REPORT                           ║\n",
    "╚════════════════════════════════════════════════════════════╝\n"
  )

  return(report)
}

# ============================================================================
# MAIN WORKFLOW FUNCTIONS
# ============================================================================

#' Quick Analysis
#'
#' Perform complete time series analysis with one function call
#'
#' @param dataset_name Name of built-in dataset or path to CSV
#' @param forecast_periods Number of periods to forecast (default: 12)
#' @param decomposition_method "stl" or "classical"
#' @param save_plots Save plots to files (default: FALSE)
#' @param output_dir Directory for outputs (default: ".")
#' @return List with all analysis results
#' @export
quick_analysis <- function(dataset_name, forecast_periods = 12,
                           decomposition_method = "stl",
                           save_plots = FALSE, output_dir = ".") {

  cat("\n")
  cat("╔══════════════════════════════════════════════════════════════╗\n")
  cat("║          TIME SERIES ANALYSIS - QUICK MODE                   ║\n")
  cat("╚══════════════════════════════════════════════════════════════╝\n\n")

  # Step 1: Load data
  cat("Step 1: Loading data...\n")

  # Check if it's a built-in dataset or CSV file
  if (file.exists(dataset_name)) {
    ts_data <- load_time_series("csv", file_path = dataset_name)
  } else {
    ts_data <- load_time_series("builtin", dataset_name = dataset_name)
  }

  # Step 2: Validate data
  cat("\nStep 2: Validating data...\n")
  validation <- validate_ts_data(ts_data)
  ts_data <- validation$data

  # Step 3: Plot original series
  cat("\nStep 3: Visualizing time series...\n")
  p1 <- plot_time_series(ts_data, title = paste("Time Series:", dataset_name))
  print(p1)

  if (save_plots) {
    ggsave(file.path(output_dir, "01_time_series.png"), p1,
           width = 10, height = 6, dpi = 300)
  }

  # Step 4: Decomposition (if frequency >= 2)
  decomp <- NULL
  if (frequency(ts_data) >= 2) {
    cat("\nStep 4: Decomposing time series...\n")
    decomp <- decompose_series(ts_data, method = decomposition_method)

    if (save_plots) {
      png(file.path(output_dir, "02_decomposition.png"),
          width = 3000, height = 2000, res = 300)
      plot_decomposition(decomp)
      dev.off()
    } else {
      plot_decomposition(decomp)
    }
  }

  # Step 5: Stationarity tests
  cat("\nStep 5: Testing for stationarity...\n")
  stationarity <- test_stationarity(ts_data)

  # Step 6: ACF/PACF plots
  cat("\nStep 6: Examining autocorrelation...\n")

  if (save_plots) {
    png(file.path(output_dir, "03_acf_pacf.png"),
        width = 3000, height = 1500, res = 300)
    plot_acf_pacf(ts_data)
    dev.off()
  } else {
    plot_acf_pacf(ts_data)
  }

  # Step 7: Fit ARIMA model
  cat("\nStep 7: Fitting ARIMA model...\n")
  model <- fit_arima_auto(ts_data, seasonal = frequency(ts_data) > 1)

  # Step 8: Model diagnostics
  cat("\nStep 8: Performing model diagnostics...\n")
  diagnostics <- diagnose_model(model)

  if (save_plots) {
    png(file.path(output_dir, "04_residual_diagnostics.png"),
        width = 3000, height = 3000, res = 300)
    plot_residual_diagnostics(model)
    dev.off()
  } else {
    plot_residual_diagnostics(model)
  }

  # Step 9: Generate forecast
  cat("\nStep 9: Generating forecast...\n")
  forecast_obj <- generate_forecast(model, horizon = forecast_periods)

  p2 <- plot_forecast(forecast_obj,
                      title = paste("Forecast:", forecast_periods, "periods ahead"))
  print(p2)

  if (save_plots) {
    ggsave(file.path(output_dir, "05_forecast.png"), p2,
           width = 10, height = 6, dpi = 300)
  }

  # Step 10: Calculate accuracy
  cat("\nStep 10: Calculating accuracy metrics...\n")
  accuracy_metrics <- calculate_accuracy(forecast_obj)

  # Step 11: Generate summary report
  cat("\nStep 11: Generating summary report...\n")
  summary_report <- generate_summary_report(ts_data, model, forecast_obj, diagnostics)
  cat(summary_report)

  # Export forecast
  if (save_plots) {
    export_forecast(forecast_obj, file.path(output_dir, "forecast_results.csv"))
  }

  # Compile results
  results <- list(
    data = ts_data,
    validation = validation,
    decomposition = decomp,
    stationarity = stationarity,
    model = model,
    diagnostics = diagnostics,
    forecast = forecast_obj,
    accuracy = accuracy_metrics,
    summary_report = summary_report
  )

  cat("\n")
  cat("╔══════════════════════════════════════════════════════════════╗\n")
  cat("║            ANALYSIS COMPLETED SUCCESSFULLY!                  ║\n")
  cat("╚══════════════════════════════════════════════════════════════╝\n\n")

  return(invisible(results))
}

#' Time Series Pipeline
#'
#' Complete analysis pipeline with full control
#'
#' @param data_source "builtin" or "csv"
#' @param dataset_name Name of built-in dataset
#' @param file_path Path to CSV file
#' @param decomposition_method "stl" or "classical"
#' @param model_type "auto" or "manual"
#' @param arima_order Manual ARIMA order (if model_type = "manual")
#' @param forecast_horizon Number of periods to forecast
#' @param test_size Number of periods to hold out for testing
#' @param save_outputs Save all outputs to files
#' @param output_dir Output directory
#' @return List with all results
#' @export
time_series_pipeline <- function(data_source = "builtin",
                                dataset_name = NULL,
                                file_path = NULL,
                                decomposition_method = "stl",
                                model_type = "auto",
                                arima_order = c(1, 1, 1),
                                forecast_horizon = 12,
                                test_size = 0,
                                save_outputs = TRUE,
                                output_dir = ".") {

  cat("\n")
  cat("╔══════════════════════════════════════════════════════════════╗\n")
  cat("║       TIME SERIES ANALYSIS - ADVANCED PIPELINE               ║\n")
  cat("╚══════════════════════════════════════════════════════════════╝\n\n")

  # Create output directory if needed
  if (save_outputs && !dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
    message("Created output directory: ", output_dir)
  }

  # Load data
  ts_data <- load_time_series(data_source, dataset_name, file_path)

  # Train/test split if requested
  if (test_size > 0) {
    train_end <- length(ts_data) - test_size
    ts_train <- window(ts_data, end = time(ts_data)[train_end])
    ts_test <- window(ts_data, start = time(ts_data)[train_end + 1])

    cat("\nTrain/Test Split:\n")
    cat("  Training set:", length(ts_train), "observations\n")
    cat("  Test set:", length(ts_test), "observations\n\n")
  } else {
    ts_train <- ts_data
    ts_test <- NULL
  }

  # Validate
  validation <- validate_ts_data(ts_train)
  ts_train <- validation$data

  # Decomposition
  if (frequency(ts_train) >= 2) {
    decomp <- decompose_series(ts_train, method = decomposition_method)
    if (save_outputs) {
      png(file.path(output_dir, "decomposition.png"),
          width = 3000, height = 2000, res = 300)
      plot_decomposition(decomp)
      dev.off()
    }
  } else {
    decomp <- NULL
  }

  # Stationarity tests
  stationarity <- test_stationarity(ts_train)

  # ACF/PACF
  if (save_outputs) {
    png(file.path(output_dir, "acf_pacf.png"),
        width = 3000, height = 1500, res = 300)
    plot_acf_pacf(ts_train)
    dev.off()
  }

  # Model fitting
  if (model_type == "auto") {
    model <- fit_arima_auto(ts_train)
  } else {
    model <- fit_arima_manual(ts_train, order = arima_order)
  }

  # Diagnostics
  diagnostics <- diagnose_model(model)

  if (save_outputs) {
    png(file.path(output_dir, "residual_diagnostics.png"),
        width = 3000, height = 3000, res = 300)
    plot_residual_diagnostics(model)
    dev.off()
  }

  # Forecast
  forecast_obj <- generate_forecast(model, horizon = forecast_horizon)

  # Accuracy
  if (!is.null(ts_test)) {
    accuracy_metrics <- calculate_accuracy(forecast_obj, ts_test)
  } else {
    accuracy_metrics <- calculate_accuracy(forecast_obj)
  }

  # Save outputs
  if (save_outputs) {
    p_forecast <- plot_forecast(forecast_obj)
    ggsave(file.path(output_dir, "forecast.png"), p_forecast,
           width = 10, height = 6, dpi = 300)

    export_forecast(forecast_obj, file.path(output_dir, "forecast.csv"))

    # Save summary report
    summary_report <- generate_summary_report(ts_train, model,
                                              forecast_obj, diagnostics)
    writeLines(summary_report, file.path(output_dir, "summary_report.txt"))

    cat("\nAll outputs saved to:", output_dir, "\n")
  }

  # Results
  results <- list(
    data = ts_data,
    train = ts_train,
    test = ts_test,
    validation = validation,
    decomposition = decomp,
    stationarity = stationarity,
    model = model,
    diagnostics = diagnostics,
    forecast = forecast_obj,
    accuracy = accuracy_metrics
  )

  cat("\n")
  cat("╔══════════════════════════════════════════════════════════════╗\n")
  cat("║            PIPELINE COMPLETED SUCCESSFULLY!                  ║\n")
  cat("╚══════════════════════════════════════════════════════════════╝\n\n")

  return(invisible(results))
}

# ============================================================================
# INITIALIZATION
# ============================================================================

cat("\n")
cat("╔════════════════════════════════════════════════════════════════╗\n")
cat("║         TIME SERIES ANALYSIS SYSTEM v1.0                       ║\n")
cat("║         Classical Decomposition & ARIMA Forecasting            ║\n")
cat("╚════════════════════════════════════════════════════════════════╝\n\n")

cat("System loaded successfully!\n\n")

cat("Quick Start:\n")
cat("------------\n")
cat("1. Install packages:  setup_ts_packages()\n")
cat("2. Quick analysis:    results <- quick_analysis('AirPassengers')\n")
cat("3. Save outputs:      results <- quick_analysis('AirPassengers', save_plots=TRUE)\n\n")

cat("Available built-in datasets:\n")
cat("  - AirPassengers  (monthly airline passengers 1949-1960)\n")
cat("  - sunspots       (monthly sunspot numbers 1749-1983)\n")
cat("  - lynx           (annual Canadian lynx 1821-1934)\n")
cat("  - co2            (atmospheric CO2 1959-1997)\n")
cat("  - nhtemp         (New Haven temperatures 1912-1971)\n\n")

cat("For help: ?function_name (e.g., ?quick_analysis)\n")
cat("═════════════════════════════════════════════════════════════════\n\n")