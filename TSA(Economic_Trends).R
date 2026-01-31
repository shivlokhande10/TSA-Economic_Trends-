# Load required libraries
library(fpp2)
library(tseries)
library(forecast)
library(FinTS)
library(MTS)
library(vars)
library(ggcorrplot)
library(ggplot2)
library(plotly)


# Data Loading
fred_data <- fred
fred_data$DATE <- as.Date(fred_data$DATE, format = "%Y-%m-%d")

# Define time series objects
gdp <- ts(fred_data$GDP, frequency = 4, start = c(2000, 1))
pmi <- ts(fred_data$PMI, frequency = 4, start = c(2000, 1))
cpi <- ts(fred_data$CPI, frequency = 4, start = c(2000, 1))
int_rate <- ts(fred_data$IntRate, frequency = 4, start = c(2000, 1))

# Function to compute descriptive statistics
compute_statistics <- function(series) {
  stats <- list(
    Mean = mean(series, na.rm = TRUE),
    Median = median(series, na.rm = TRUE),
    Variance = var(series, na.rm = TRUE),
    Standard_Deviation = sd(series, na.rm = TRUE),
    Min = min(series, na.rm = TRUE),
    Max = max(series, na.rm = TRUE),
    Missing_Values = sum(is.na(series))
  )
  return(stats)
}

# Compute descriptive statistics for each time series
gdp_stats <- compute_statistics(fred_data$GDP)
pmi_stats <- compute_statistics(fred_data$PMI)
cpi_stats <- compute_statistics(fred_data$CPI)
int_rate_stats <- compute_statistics(fred_data$IntRate)

# Display results in a readable format
print_statistics <- function(name, stats) {
  cat("\n", name, ":\n")
  cat(sprintf("  Mean: %.2f\n", stats$Mean))
  cat(sprintf("  Median: %.2f\n", stats$Median))
  cat(sprintf("  Variance: %.2f\n", stats$Variance))
  cat(sprintf("  Standard Deviation: %.2f\n", stats$Standard_Deviation))
  cat(sprintf("  Minimum: %.2f\n", stats$Min))
  cat(sprintf("  Maximum: %.2f\n", stats$Max))
  cat(sprintf("  Missing Values: %d\n", stats$Missing_Values))
}

# Call print_statistics for each series
cat("Descriptive Statistics for Each Time Series:\n")
print_statistics("GDP", gdp_stats)
print_statistics("PMI", pmi_stats)
print_statistics("CPI", cpi_stats)
print_statistics("Interest Rate", int_rate_stats)



# Plot each time series
autoplot(gdp, main = "GDP Time Series")
autoplot(pmi, main = "PMI Time Series")
autoplot(cpi, main = "CPI Time Series")
autoplot(int_rate, main = "Interest Rate Time Series")

# Decompose each series to examine trend and seasonality
gdp_decomp <- decompose(gdp, type = "multiplicative")
pmi_decomp <- decompose(pmi, type = "multiplicative")
cpi_decomp <- decompose(cpi, type = "multiplicative")
int_rate_decomp <- decompose(int_rate, type = "multiplicative")

autoplot(gdp_decomp, main = "Decomposition of GDP")
autoplot(pmi_decomp, main = "Decomposition of PMI")
autoplot(cpi_decomp, main = "Decomposition of CPI")
autoplot(int_rate_decomp, main = "Decomposition of Interest Rate")

# Decompose using mstl
gdp_strength <- mstl(gdp)
pmi_strength <- mstl(pmi)
cpi_strength <- mstl(cpi)
int_rate_strength <- mstl(int_rate)

# Function to calculate strength of trend
calculate_trend_strength <- function(decomp) {
  remainder <- decomp[, "Remainder"]
  trend <- decomp[, "Trend"]
  max(0, 1 - var(remainder) / var(trend + remainder))
}

# Display trend strengths
cat("Strength of Trend:\n")
cat("GDP - Trend Strength:", calculate_trend_strength(gdp_strength), "\n")
cat("PMI - Trend Strength:", calculate_trend_strength(pmi_strength), "\n")
cat("CPI - Trend Strength:", calculate_trend_strength(cpi_strength), "\n")
cat("Interest Rate - Trend Strength:", calculate_trend_strength(int_rate_strength), "\n")

# Split GDP into training and testing sets
gdp_train <- window(gdp, start = c(2000, 1), end = c(2022, 1))
gdp_test <- window(gdp, start = c(2022, 2))

# Time Series Forecasting
# Holt's Linear Method
gdp_holt <- holt(gdp_train)
gdp_holt_fc <- forecast(gdp_holt, h = 8)
cat("\nHolt's Linear Method Accuracy:\n")
print(accuracy(gdp_holt_fc, gdp_test))

# Holt-Winters Method
gdp_hw <- hw(gdp_train)
gdp_hw_fc <- forecast(gdp_hw, h = 8)
cat("\nHolt-Winters Method Accuracy:\n")
print(accuracy(gdp_hw_fc, gdp_test))

# ARIMA
gdp_arima <- auto.arima(gdp_train, stepwise = FALSE)
gdp_arima_fc <- forecast(gdp_arima, h = 8)
cat("\nARIMA Method Accuracy:\n")
print(accuracy(gdp_arima_fc, gdp_test))

# ETS (Exponential Smoothing State Space Model)
gdp_ets <- ets(gdp_train)
gdp_ets_fc <- forecast(gdp_ets, h = 8)
cat("\nETS Method Accuracy:\n")
print(accuracy(gdp_ets_fc, gdp_test))

# Linear Model
gdp_lm <- tslm(gdp_train ~ poly(trend, 4))
gdp_lm_fc <- forecast(gdp_lm, h = 8)
cat("\nLinear Model Accuracy:\n")
print(accuracy(gdp_lm_fc, gdp_test))

# Correlation Analysis
cat("\nCross-Correlation Analysis:\n")
ccf_gdp_pmi <- ccf(gdp, pmi, main = "Cross-Correlation: GDP vs PMI")
ccf_gdp_cpi <- ccf(gdp, cpi, main = "Cross-Correlation: GDP vs CPI")
ccf_gdp_int <- ccf(gdp, int_rate, main = "Cross-Correlation: GDP vs Interest Rate")

# Granger Causality Test
cat("\nGranger Causality Tests:\n")
granger_gdp_pmi <- grangertest(gdp ~ pmi, order = 2)
granger_gdp_cpi <- grangertest(gdp ~ cpi, order = 2)
granger_gdp_int <- grangertest(gdp ~ int_rate, order = 2)
print(granger_gdp_pmi)
print(granger_gdp_cpi)
print(granger_gdp_int)

# Vector Autoregression (VAR)
var_data <- fred_data[, c("GDP", "PMI", "CPI", "IntRate")]
var_data <- ts(var_data, frequency = 4, start = c(2000, 1))
var_model <- VAR(var_data, p = 2)  # Use lag 2 as an example
cat("\nVAR Model Summary:\n")
print(summary(var_model))

# Convert each column to a time series
gdp_residuals <- ts(var_residuals[, "GDP"], start = start(var_data), frequency = frequency(var_data))
pmi_residuals <- ts(var_residuals[, "PMI"], start = start(var_data), frequency = frequency(var_data))
cpi_residuals <- ts(var_residuals[, "CPI"], start = start(var_data), frequency = frequency(var_data))
int_rate_residuals <- ts(var_residuals[, "IntRate"], start = start(var_data), frequency = frequency(var_data))

# Plot residuals using forecast's autoplot
forecast::autoplot(gdp_residuals, main = "GDP Residuals")
forecast::autoplot(pmi_residuals, main = "PMI Residuals")
forecast::autoplot(cpi_residuals, main = "CPI Residuals")
forecast::autoplot(int_rate_residuals, main = "Interest Rate Residuals")

# Lag Plots
cat("\nLag Plots:\n")
lag.plot(gdp, lags = 9, do.lines = FALSE)
lag.plot(cpi, lags = 9, do.lines = FALSE)
lag.plot(int_rate, lags = 9, do.lines = FALSE)

# Correlation Heatmap
cor_matrix <- cor(fred_data[, c("GDP", "PMI", "CPI", "IntRate")])
cat("\nCorrelation Heatmap:\n")
ggcorrplot(cor_matrix, lab = TRUE)

# Visualize Forecasts
autoplot(gdp_test, series = "Actual") +
  autolayer(gdp_holt_fc$mean, series = "Holt's Linear", PI = FALSE, linetype = "dashed") +
  autolayer(gdp_hw_fc$mean, series = "Holt-Winters", PI = FALSE, linetype = "dotdash") +
  autolayer(gdp_arima_fc$mean, series = "ARIMA", PI = FALSE, linetype = "twodash") +
  autolayer(gdp_ets_fc$mean, series = "ETS", PI = FALSE, linetype = "dotted") +
  autolayer(gdp_lm_fc$mean, series = "Linear Model", PI = FALSE, linetype = "longdash") +
  ggtitle("GDP Forecasts vs Actual") +
  xlab("Year") +
  ylab("GDP") +
  theme_minimal()

# Interactive Plot with Plotly
gdp_forecast_plot <- autoplot(gdp, series = "Actual") +
  autolayer(gdp_holt_fc$mean, series = "Holt's Linear", PI = FALSE, linetype = "dashed") +
  autolayer(gdp_hw_fc$mean, series = "Holt-Winters", PI = FALSE, linetype = "dotdash") +
  autolayer(gdp_arima_fc$mean, series = "ARIMA", PI = FALSE, linetype = "twodash") +
  autolayer(gdp_ets_fc$mean, series = "ETS", PI = FALSE, linetype = "dotted") +
  autolayer(gdp_lm_fc$mean, series = "Linear Model", PI = FALSE, linetype = "longdash") +
  ggtitle("GDP Forecasts vs Actual (Interactive)") +
  xlab("Year") +
  ylab("GDP") +
  theme_minimal()

interactive_plot <- ggplotly(gdp_forecast_plot)
interactive_plot



