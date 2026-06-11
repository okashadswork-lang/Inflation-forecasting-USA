# Inflation Forecasting — USA & Pakistan

A macroeconomic forecasting study comparing classical time-series and machine learning models using 60+ years of annual data (1960–2024) sourced from FRED, WDI, and IFS.

---

## 📁 Repository Structure

```
├── advstats.R                        # Full R code (data cleaning, EDA, modeling)
├── Consumer Price(Inflation).csv     # Inflation data
├── UNRATE.csv                        # Unemployment rate
├── GDP.csv                           # Real GDP
├── Money Supply(M2).csv              # M2 money supply
├── Crude Oil(WTI).csv                # WTI crude oil prices
├── Interest Rate.csv                 # Real interest rate
├── Import.csv                        # Import data
└── USA_Economic_Data_Raw_Merged.csv  # Final merged dataset
```

---

## 📊 Variables

| Variable | Source | Frequency |
|----------|--------|-----------|
| Inflation (CPI) | FRED / WDI | Annual |
| Unemployment Rate | FRED | Monthly → Annual |
| Real GDP | FRED | Quarterly → Annual |
| M2 Money Supply | FRED | Weekly → Annual |
| WTI Crude Oil Price | FRED | Monthly → Annual |
| Real Interest Rate | FRED | Monthly → Annual |
| Imports | IFS | Monthly → Annual |

---

## 🤖 Models

### 🇺🇸 USA
- **ARIMA / ARIMAX** — auto-selected via `auto.arima()`
- **Support Vector Machine (SVM)** — radial kernel, scaled features
- **Random Forest** — 1000 trees, advanced feature engineering

### 🇵🇰 Pakistan
- **ARIMA**
- **Ridge Regression**
- **LASSO**
- **Elastic Net**

---

## ⚙️ Feature Engineering (Random Forest)

- Lag features (1 and 2 year lags)
- Year-over-year change rates
- 3-year rolling averages
- Interaction terms (GDP × Unemployment, M2 × Interest Rate)
- Nonlinear terms (squared, log transforms)

---

## 📈 Workflow

1. Load and clean raw data across mixed frequencies
2. Merge all variables into a single annual dataset
3. Summary statistics + outlier detection (IQR method)
4. Box plots and scatter plot matrix (EDA)
5. Train models and generate forecasts
6. Compare models using **MSE**, **MAE**, and **RMSE**

---

## 🛠 Requirements

```r
install.packages(c(
  "forecast", "tseries", "e1071", "randomForest",
  "glmnet", "ggplot2", "GGally", "dplyr", "tidyr",
  "lubridate", "zoo", "reshape2"
))
```

---

## 🚀 How to Run

1. Clone the repo
2. Place all CSV files in your working directory
3. Update file paths in `advstats.R` to match your machine
4. Run `advstats.R` in RStudio top to bottom

---

## 📚 Data Sources

- [FRED — Federal Reserve Bank of St. Louis](https://fred.stlouisfed.org/)
- [World Development Indicators (WDI)](https://databank.worldbank.org/source/world-development-indicators)
- [International Financial Statistics (IFS)](https://data.imf.org/)
