# Navigating Economic Trends using Time Series Analysis

**Authors:** Shivam Lokhande  
**Date:** January 2000 – January 2024 (Data Analysis Window)

## 📌 Project Overview
This project explores the interrelations between key economic indicators—**GDP, Business Confidence Index (PMI), Consumer Price Index (CPI), and Interest Rates**—to forecast economic trends and provide insights for effective policymaking. 

Using **R** for statistical computing, the project applies various time series forecasting models to predict GDP and utilizes Granger Causality and Vector Autoregression (VAR) to understand the temporal dynamics between indicators.

## 📂 Dataset
The analysis utilizes quarterly data sourced from the **Federal Reserve Economic Data (FRED)** spanning from **Q1 2000 to Q1 2024** (97 observations).

**Indicators Analyzed:**
* **GDP:** Total economic output.
* **PMI:** Business confidence/trends in manufacturing and service sectors.
* **CPI:** Inflation indicator measuring average change in prices.
* **Interest Rate:** Cost of borrowing/return for lending.

*Data Source: [FRED - St. Louis Fed](https://fred.stlouisfed.org/series/BSCICP03USM665S)*

## 🛠️ Methodology & Models
The project follows a structured data science pipeline:

1.  **Exploratory Data Analysis (EDA):**
    * Descriptive statistics (Mean, Variance, Entropy).
    * Time series decomposition (Trend, Seasonality, Remainder).
    * Correlation heatmaps and cluster dendrograms.

2.  **Forecasting Models (Target: GDP):**
    * **ARIMA:** AutoRegressive Integrated Moving Average.
    * **ETS:** Error, Trend, Seasonality (Exponential Smoothing).
    * **Holt-Winters & Holt’s Linear:** For trend and seasonality capture.
    * **Linear Regression:** Baseline comparison.

3.  **Relationship Analysis:**
    * **Granger Causality Tests:** To determine if PMI, CPI, or Interest Rates predict GDP.
    * **Vector Autoregression (VAR):** To analyze bi-directional multivariate relationships.

## 📊 Key Findings
* **Best Model:** The **ARIMA(0,1,1) with drift** proved to be the most accurate model for forecasting GDP, achieving the lowest MAPE (0.5994) and effectively capturing post-COVID-19 recovery trends.
* **Correlations:** A strong positive correlation (**0.98**) was identified between GDP and CPI, highlighting the impact of inflation on economic output.
* **Predictive Power:** The Granger Causality test revealed that **PMI** is a significant leading indicator for GDP (at lag 2), while Interest Rates and CPI showed less direct predictive power for GDP in this specific timeframe.
* **Complexity:** Entropy analysis showed that GDP has low complexity (0.13), making it highly trend-driven and suitable for linear forecasting models.

## 💻 Installation & Usage

### Prerequisites
Ensure you have **R** and **RStudio** installed. You will need the following R packages:

```r
install.packages(c("fpp2", "tseries", "forecast", "FinTS", "MTS", "vars", "ggcorrplot", "ggplot2", "plotly"))
