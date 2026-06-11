# Install packages if missing
if (!require("lubridate")) install.packages("lubridate")
if (!require("dplyr")) install.packages("dplyr")

# Load libraries
library(lubridate)
library(dplyr)

# 1. Load Inflation Data (Annual)
inflation_data <- read.csv("C:/Users/USR/Downloads/Consumer Price(Inflation).csv") %>%
  mutate(
    observation_date = as.Date(observation_date),
    year = year(observation_date)
  ) %>%
  rename(INFLATION = FPCPITOTLZGUSA) %>%
  select(year, INFLATION)

# 2. Load Unemployment Data (Monthly → Annual Average)
unemployment_data <- read.csv("C:/Users/USR/Downloads/UNRATE.csv") %>%
  mutate(
    observation_date = as.Date(observation_date),
    year = year(observation_date)
  ) %>%
  group_by(year) %>%
  summarize(UNRATE = mean(UNRATE, na.rm = TRUE))

# 3. Load GDP Data (Quarterly → Annual Average & Growth Rate)
gdp_data <- read.csv("C:/Users/USR/Downloads/GDP.csv") %>%
  filter(!is.na(GDPC1)) %>%  # Remove empty rows
  mutate(
    observation_date = as.Date(observation_date),
    year = year(observation_date)
  ) %>%
  group_by(year) %>%
  summarize(
    GDP = mean(GDPC1, na.rm = TRUE),  # Annual average GDP
    GDP_growth = (last(GDPC1) - first(GDPC1)) / first(GDPC1) * 100  # YoY growth (%)
  )

# 4. Load Money Supply (M2) Data (Weekly → Annual Average)
m2_data <- read.csv("C:/Users/USR/Downloads/Money Supply(M2).csv") %>%
  mutate(
    observation_date = as.Date(observation_date),
    year = year(observation_date)
  ) %>%
  group_by(year) %>%
  summarize(M2 = mean(WM2NS, na.rm = TRUE))  # Annual average M2 money supply

# 5. Load Crude Oil (WTI) Data (Monthly → Annual Average)
oil_data <- read.csv("C:/Users/USR/Downloads/Crude Oil(WTI).csv") %>%
  mutate(
    observation_date = as.Date(observation_date),
    year = year(observation_date)
  ) %>%
  filter(!is.na(WTISPLC)) %>%  # Remove empty rows
  group_by(year) %>%
  summarize(
    WTI_OIL_PRICE = mean(WTISPLC, na.rm = TRUE),  # Annual average oil price
    WTI_OIL_PRICE_CHANGE = (last(WTISPLC) - first(WTISPLC)) / first(WTISPLC) * 100  # YoY change (%)
  )

# 6. Load Interest Rate Data (Monthly → Annual Average)
interest_data <- read.csv("C:/Users/USR/Downloads/Interest Rate.csv") %>%
  mutate(
    observation_date = as.Date(observation_date),
    year = year(observation_date)
  ) %>%
  filter(!is.na(REAINTRATREARAT10Y)) %>%  # Remove empty rows
  group_by(year) %>%
  summarize(
    REAL_INTEREST_RATE = mean(REAINTRATREARAT10Y, na.rm = TRUE)  # Annual average real interest rate
  )

# 7. Load Import Data (Monthly → Annual Average)
import_data <- read.csv("C:/Users/USR/Downloads/Import.csv") %>%
  mutate(
    observation_date = as.Date(observation_date),
    year = year(observation_date)
  ) %>%
  filter(!is.na(IR14270)) %>%  # Remove rows with missing values
  group_by(year) %>%
  summarize(
    IMPORT = mean(IR14270, na.rm = TRUE),  # Annual average imports
    IMPORT_CHANGE = (last(IR14270) - first(IR14270)) / first(IR14270) * 100  # YoY change (%)
  )

# Now merge with the rest of your data
merged_data <- inflation_data %>%
  inner_join(unemployment_data, by = "year") %>%
  inner_join(gdp_data, by = "year") %>%
  inner_join(m2_data, by = "year") %>%
  inner_join(oil_data, by = "year") %>%
  inner_join(interest_data, by = "year") %>%
  inner_join(import_data, by = "year") %>%
  filter(year >= 1960 & year <= 2024)  # Match inflation data range
# 9. Save the Final Merged Dataset (Raw Variables Only)
write.csv(merged_data, "C:/Users/USR/Downloads/USA_Economic_Data_Raw_Merged.csv", row.names = FALSE)

# 10. View the Merged Data
head(merged_data)
summary(merged_data)


# Custom mode function (works for both numeric and character/factor variables)
get_mode <- function(v) {
  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

# Calculate modes for all columns (excluding year if needed)
modes_list <- lapply(merged_data, get_mode)

# Convert to a readable data frame
modes_df <- data.frame(
  Variable = names(modes_list),
  Mode = sapply(modes_list, function(x) ifelse(length(x) == 0, NA, toString(x)))
)

# Print the modes
print(modes_df)




# Load required libraries
if (!require("ggplot2")) install.packages("ggplot2")
library(ggplot2)

# Reshape data for boxplot
library(tidyr)
long_data <- merged_data %>%
  select(-year) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "Value")

# Construct Box and Whisker Plot
ggplot(long_data, aes(x = Variable, y = Value, fill = Variable)) +
  geom_boxplot(outlier.colour = "red", outlier.shape = 8, outlier.size = 2) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Box and Whisker Plots for Economic Indicators", y = "Value", x = "Variable") +
  scale_fill_brewer(palette = "Set2")
# Function to remove outliers based on IQR
remove_outliers <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.numeric(x)) {
      Q1 <- quantile(x, 0.25, na.rm = TRUE)
      Q3 <- quantile(x, 0.75, na.rm = TRUE)
      IQR_val <- Q3 - Q1
      x[x < (Q1 - 1.5 * IQR_val) | x > (Q3 + 1.5 * IQR_val)] <- NA
    }
    return(x)
  })
  df <- na.omit(df)
  return(df)
}

# Remove outliers directly from merged_data
merged_data <- remove_outliers(merged_data)


# Load GGally if not installed
if (!require("GGally")) install.packages("GGally")
library(GGally)

# Scatter plot matrix
ggpairs(merged_data %>% select(-year),
        title = "Scatter Plot Matrix of Economic Indicators",
        lower = list(continuous = "smooth"), 
        upper = list(continuous = "cor"),
        diag = list(continuous = "densityDiag"))




# === Step 1: Install and load necessary packages ===
library(forecast)
library(tseries)
library(ggplot2)
library(dplyr)



# === Step 2: Load the merged dataset ===
data <- read.csv("C:/Users/USR/Downloads/USA_Economic_Data_Raw_Merged.csv")

# === Step 3: Create time series object for INFLATION ===
inflation_ts <- ts(data$INFLATION, 
                   start = min(data$year), 
                   end = max(data$year), 
                   frequency = 1)  # Annual data

# === Step 4: Prepare exogenous variables (now including import variables) ===
exog_vars <- data %>%
  select(UNRATE, GDP, GDP_growth, M2, 
         WTI_OIL_PRICE, WTI_OIL_PRICE_CHANGE, 
         REAL_INTEREST_RATE,
         IMPORT, IMPORT_CHANGE)  # Added import variables

xreg_matrix <- as.matrix(exog_vars)

# === Step 5: Fit ARIMAX model with additional variables ===
arimax_model <- auto.arima(
  inflation_ts,
  xreg = xreg_matrix,
  seasonal = FALSE,
  stepwise = FALSE,
  approximation = FALSE,
  trace = TRUE  # Added to see model selection process
)

# === Step 6: Print summary of model ===
summary(arimax_model)

# === Step 7: Residual diagnostics ===
checkresiduals(arimax_model)

# === Step 8: Compare with plain ARIMA ===
arima_model <- auto.arima(inflation_ts)
summary(arima_model)

# === Step 9: Compare models ===
cat("\nComparison with plain ARIMA model:\n")
print(accuracy(arimax_model))
print(accuracy(arima_model))

arima_ar1 <- Arima(inflation_ts, order=c(1,0,0))
summary(arima_ar1)

# Load required libraries
library(forecast)

# Assuming you already have your ARIMA model stored as 'arima_model'
# If not, first fit the model:
# arima_model <- Arima(inflation_ts, order = c(0,0,1))

# Generate forecasts for next 5 periods (adjust h as needed)
forecast_values <- forecast(arima_model, h = 5)

# Print the forecast values
print(forecast_values)

# Plot the forecast with historical data
plot(forecast_values, 
     main = "Inflation Forecast (ARIMA(0,0,1))",
     xlab = "Year", 
     ylab = "Inflation Rate",
     col = "blue",
     fcol = "red",
     flty = 2)

# Add grid lines for better readability
grid()

# Add legend
legend("topleft", 
       legend = c("Historical", "Forecast", "80% CI", "95% CI"),
       col = c("blue", "red", "gray", "gray"),
       lty = c(1, 2, 1, 2),
       cex = 0.7)












# Install e1071 if not already installed
if (!require("e1071")) install.packages("e1071")

# Load the e1071 package
library(e1071)

if (!require("caret")) install.packages("caret")

# Load the caret package
library(caret)

merged_data <- na.omit(merged_data)

# 9. Scale the Data
scaled_data <- scale(merged_data[, -1])  # Exclude the year column
scaled_data <- as.data.frame(scaled_data)

# Add the target variable back to the scaled data
scaled_data$INFLATION <- merged_data$INFLATION

# 10. Split the Data into Training and Testing Sets (80% Training, 20% Testing)
set.seed(123)

# Split the data (80% for training, 20% for testing)
trainIndex <- createDataPartition(scaled_data$INFLATION, p = 0.8, list = FALSE)
train_data <- scaled_data[trainIndex, ]
test_data <- scaled_data[-trainIndex, ]

# 11. Train an SVM Model
svm_model <- svm(INFLATION ~ ., data = train_data, type = "eps-regression", kernel = "radial")

# 12. View Model Summary
summary(svm_model)

# 13. Make Predictions on the Test Set
svm_predictions <- predict(svm_model, newdata = test_data)

# 14. Evaluate Model Performance
mse <- mean((svm_predictions - test_data$INFLATION)^2)
mae <- mean(abs(svm_predictions - test_data$INFLATION))
rsq <- cor(svm_predictions, test_data$INFLATION)^2

# Print the evaluation metrics
cat("MSE:", mse, "\n")
cat("MAE:", mae, "\n")
cat("R-squared:", rsq, "\n")




# Load required libraries
if (!require("randomForest")) install.packages("randomForest")
if (!require("zoo")) install.packages("zoo")
if (!require("dplyr")) install.packages("dplyr")
if (!require("ggplot2")) install.packages("ggplot2")

library(randomForest)
library(zoo)
library(dplyr)
library(ggplot2)

# Load final dataset
merged_data <- read.csv("C:/Users/USR/Downloads/USA_Economic_Data_Raw_Merged.csv")

# Advanced Feature Engineering
merged_data <- merged_data %>%
  arrange(year) %>%
  mutate(
    # Lags
    lag1_INFLATION = lag(INFLATION, 1),
    lag2_INFLATION = lag(INFLATION, 2),
    
    lag_GDP_growth = lag(GDP_growth, 1),
    lag_UNRATE = lag(UNRATE, 1),
    lag_M2 = lag(M2, 1),
    lag_WTI = lag(WTI_OIL_PRICE, 1),
    lag_IMPORT = lag(IMPORT, 1),
    lag_INTEREST = lag(REAL_INTEREST_RATE, 1),
    
    # Change rates
    M2_growth = (M2 - lag(M2)) / lag(M2) * 100,
    IMPORT_growth = (IMPORT - lag(IMPORT)) / lag(IMPORT) * 100,
    INTEREST_change = REAL_INTEREST_RATE - lag(REAL_INTEREST_RATE),
    OIL_change = WTI_OIL_PRICE - lag(WTI_OIL_PRICE),
    
    # Interactions
    GDPxUNEMP = GDP_growth * UNRATE,
    M2xINTEREST = M2 * REAL_INTEREST_RATE,
    IMPORTxOIL = IMPORT * WTI_OIL_PRICE,
    
    # Nonlinear
    GDP_growth_sq = GDP_growth^2,
    log_IMPORT = log(IMPORT + 1),
    M2_squared = M2^2,
    
    # Rolling averages (3-year)
    M2_roll3 = rollmean(M2, 3, fill = NA, align = "right"),
    OIL_roll3 = rollmean(WTI_OIL_PRICE, 3, fill = NA, align = "right"),
    UNRATE_roll3 = rollmean(UNRATE, 3, fill = NA, align = "right"),
    GDP_roll3 = rollmean(GDP, 3, fill = NA, align = "right")
  ) %>%
  filter(!is.na(lag2_INFLATION))  # Remove NA caused by lags/rolls

# Remove year for modeling
data_model <- merged_data %>% select(-year)

# Train/test split
set.seed(123)
train_index <- sample(nrow(data_model), 0.8 * nrow(data_model))
train_data <- data_model[train_index, ]
test_data <- data_model[-train_index, ]

# Random Forest with hyperparameters
rf_model <- randomForest(
  INFLATION ~ .,
  data = train_data,
  ntree = 1000,
  mtry = 5,   # Try tuning this (sqrt or log2 rule of thumb)
  importance = TRUE
)

# Predictions
rf_predictions <- predict(rf_model, newdata = test_data)

# Evaluation
mse <- mean((rf_predictions - test_data$INFLATION)^2)
mae <- mean(abs(rf_predictions - test_data$INFLATION))
rsq <- cor(rf_predictions, test_data$INFLATION)^2

cat("MSE:", mse, "\n")
cat("MAE:", mae, "\n")
cat("R-squared:", rsq, "\n")

# Feature Importance Plot
importance_df <- as.data.frame(importance(rf_model))
importance_df$Variable <- rownames(importance_df)


comparison_df <- data.frame(
  Actual = test_data$INFLATION,
  Predicted = rf_predictions
)

# Plot Actual vs Predicted using ggplot2
library(ggplot2)




# First, retain year for plotting (assuming it was dropped previously)
test_years <- merged_data[-train_index, "year"]

# Create data frame with year, actual, and predicted
time_comparison_df <- data.frame(
  Year = test_years,
  Actual = test_data$INFLATION,
  Predicted = rf_predictions
)

# Melt the data for plotting both lines
library(reshape2)
melted_df <- melt(time_comparison_df, id.vars = "Year")

# Plot
ggplot(melted_df, aes(x = Year, y = value, color = variable)) +
  geom_line(size = 1.2) +
  geom_point(size = 2) +
  labs(
    title = "Inflation Over Time: Actual vs Predicted (Random Forest)",
    x = "Year",
    y = "Inflation Rate",
    color = "Legend"
  ) +
  theme_minimal()




# ======================
# Load necessary libraries
# ======================
library(forecast)
library(e1071)
library(ggplot2)
library(dplyr)

# ======================
# Load and Prepare Data
# ======================
data <- read.csv("C:/Users/USR/Downloads/USA_Economic_Data_Raw_Merged.csv")
data <- data %>% arrange(year)

# ======================
# ARIMA Modeling
# ======================
inflation_ts <- ts(data$INFLATION, start = min(data$year), frequency = 1)
arima_model <- auto.arima(inflation_ts, seasonal = FALSE, stepwise = FALSE, approximation = FALSE)
arima_fitted <- fitted(arima_model)

# Align ARIMA fitted values
arima_fitted_full <- rep(NA, nrow(data))
fitted_length <- length(arima_fitted)
arima_fitted_full[(nrow(data) - fitted_length + 1):nrow(data)] <- as.numeric(arima_fitted)

# Forecast next 5 years
arima_forecast <- forecast(arima_model, h = 5)

# ======================
# SVM Modeling
# ======================
svm_data <- data %>% select(-year)

# Remove any rows with NA (safety check)
svm_data <- na.omit(svm_data)

# Scale features and save scaling parameters
scaled_data <- as.data.frame(scale(svm_data))
scaled_center <- attr(scale(svm_data), "scaled:center")
scaled_scale <- attr(scale(svm_data), "scaled:scale")

# Split into train/test (80/20)
set.seed(123)
train_index <- sample(1:nrow(scaled_data), 0.8 * nrow(scaled_data))
train_data <- scaled_data[train_index, ]
test_data <- scaled_data[-train_index, ]

# Train SVM
svm_model <- svm(INFLATION ~ ., data = train_data, type = "eps-regression", kernel = "radial")

# Predict SVM on full data (scaled)
svm_pred_scaled <- predict(svm_model, newdata = scaled_data)

# Inverse transform predictions
svm_pred <- svm_pred_scaled * scaled_scale["INFLATION"] + scaled_center["INFLATION"]

# ======================
# Results Data Frame
# ======================
results <- data.frame(
  Year = data$year,
  Actual = data$INFLATION,
  ARIMA = arima_fitted_full,
  SVM = svm_pred
)

# Forecast for next 5 years (ARIMA only)
forecast_years <- (max(data$year)+1):(max(data$year)+5)
forecast_df <- data.frame(
  Year = forecast_years,
  Actual = NA,
  ARIMA = as.numeric(arima_forecast$mean),
  SVM = NA
)

# Combine all
all_results <- rbind(results, forecast_df)

# ======================
# Visualization
# ======================
ggplot(all_results, aes(x = Year)) +
  geom_line(aes(y = Actual, color = "Actual"), size = 1.2) +
  geom_point(aes(y = Actual, color = "Actual"), size = 2) +
  
  geom_line(aes(y = ARIMA, color = "ARIMA Fit"), size = 1.2, linetype = "dashed") +
  geom_point(aes(y = ARIMA, color = "ARIMA Fit"), size = 2, shape = 17) +
  
  geom_line(aes(y = SVM, color = "SVM Fit"), size = 1.2, linetype = "dotted") +
  geom_point(aes(y = SVM, color = "SVM Fit"), size = 2, shape = 15) +
  
  geom_line(data = subset(all_results, Year > max(data$year)), 
            aes(y = ARIMA, color = "ARIMA Forecast"), size = 1.2) +
  geom_point(data = subset(all_results, Year > max(data$year)), 
             aes(y = ARIMA, color = "ARIMA Forecast"), size = 3, shape = 18) +
  
  scale_color_manual(values = c(
    "Actual" = "black",
    "ARIMA Fit" = "blue",
    "SVM Fit" = "red",
    "ARIMA Forecast" = "darkgreen"
  )) +
  
  labs(title = "Inflation Over Time: Actual vs Predicted",
       y = "Inflation Rate",
       color = "Legend") +
  theme_minimal() +
  theme(legend.position = "bottom") +
  geom_vline(xintercept = max(data$year), linetype = "dashed", color = "gray") +
  annotate("text", x = max(data$year)+1, y = max(all_results$Actual, na.rm = TRUE), 
           label = "Forecast", hjust = 0, color = "darkgray")

# ======================
# Model Evaluation
# ======================
test_years <- data$year[-train_index]
test_results <- results[results$Year %in% test_years, ]

# ARIMA Metrics
arima_rmse <- sqrt(mean((test_results$Actual - test_results$ARIMA)^2, na.rm = TRUE))
arima_mae <- mean(abs(test_results$Actual - test_results$ARIMA), na.rm = TRUE)

# SVM Metrics
svm_rmse <- sqrt(mean((test_results$Actual - test_results$SVM)^2, na.rm = TRUE))
svm_mae <- mean(abs(test_results$Actual - test_results$SVM), na.rm = TRUE)

# Output results
cat("ARIMA Performance (Test Set):\n")
cat("RMSE:", round(arima_rmse, 4), "\n")
cat("MAE:", round(arima_mae, 4), "\n\n")

cat("SVM Performance (Test Set):\n")
cat("RMSE:", round(svm_rmse, 4), "\n")
cat("MAE:", round(svm_mae, 4), "\n")
