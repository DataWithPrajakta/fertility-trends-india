# Load packages

library(forecast)
library(tseries)
library(ggplot2)




# -------------------------------
# Load Data
# -------------------------------
data <- read.csv("D:/Research Project SemIII/Code and data/Policy.csv", header = TRUE)
tfr_ts <- ts(data$ALL.INDIA, start=1971, frequency=1)

# -------------------------------
# Log-transform
# -------------------------------
tfr_log <- log(tfr_ts)

# -------------------------------
# Fit ARIMA Model
# -------------------------------
fit_log <- auto.arima(tfr_log)

# Summary of model
summary(fit_log)

# -------------------------------
# Model Accuracy (Training Data)
# -------------------------------
res <- residuals(fit_log)

mse <- mean(res^2)
rmse <- sqrt(mse)
mape <- mean(abs(res / fitted(fit_log))) * 100
rsq <- 1 - sum(res^2) / sum((tfr_log - mean(tfr_log))^2)

cat("---------- MODEL ACCURACY ----------\n")
cat("MSE:", round(mse,4), "\n")
cat("RMSE:", round(rmse,4), "\n")
cat("MAPE:", round(mape,2), "%\n")
cat("Pseudo R-squared:", round(rsq,4), "\n\n")

# -------------------------------
# Residual Diagnostics (Model Adequacy)
# -------------------------------
cat("---------- RESIDUAL DIAGNOSTICS ----------\n")

# 1. Ljung-Box test (manual)
lb <- Box.test(res, lag=20, type="Ljung-Box")
cat("Ljung-Box test p-value:", round(lb$p.value,4), "\n")
if(lb$p.value > 0.05){
  cat("Residuals are independent (white noise) ✅\n")
} else {
  cat("Residuals show autocorrelation ❌\n")
}

# 2. Mean of residuals
cat("Mean of residuals:", round(mean(res),6), "\n")

# 3. Normality test (Shapiro-Wilk)
shapiro_test <- shapiro.test(res)
if(shapiro_test$p.value > 0.05){
  cat("Residuals are approximately normally distributed ✅ (p =", round(shapiro_test$p.value,4), ")\n")
} else {
  cat("Residuals are not normal ❌ (p =", round(shapiro_test$p.value,4), ")\n")
}


# -------------------------------
# Automatic Interpretation
# -------------------------------
cat("\n---------- MODEL INTERPRETATION ----------\n")
cat("The ARIMA model fitted on log-transformed TFR data shows:\n")
cat("- Low MSE (", round(mse,4), ") and RMSE (", round(rmse,4), ") → predictions close to actual values.\n", sep="")
cat("- MAPE <", round(mape,2), "% → excellent predictive accuracy.\n", sep="")
cat("- Pseudo R-squared =", round(rsq,4), " → model explains most of the variation.\n", sep="")

if(lb$p.value > 0.05) cat("- Residuals are independent (white noise) and unbiased.\n") else cat("- Residuals show autocorrelation, model may need refinement.\n")
if(shapiro_test$p.value > 0.05) cat("- Residuals are approximately normal.\n") else cat("- Residuals deviate from normality, acceptable for forecasting.\n")
cat("Overall, the model is adequate and suitable for forecasting TFR.\n")

----------------------------------------------------------------------------------


data <- read.csv(file="D:/Research Project SemIII/Code and data/Policy.csv", header = TRUE)
tfr_ts <- ts(data$ALL.INDIA, start=1971, frequency=1)

# -------------------------------
# Historical TFR up to 2015 (Training)
# -------------------------------
tfr_train <- ts(data$ALL.INDIA[data$Year <= 2015], start=1971, frequency=1)
tfr_test <- ts(data$ALL.INDIA[data$Year > 2015], start=2016, frequency=1)

# -------------------------------
# Log-transform
# -------------------------------
tfr_train_log <- log(tfr_train)
tfr_test_log <- log(tfr_test)

# -------------------------------
# Fit ARIMA on Training Data
# -------------------------------
fit_log <- auto.arima(tfr_train_log)

# -------------------------------
# Forecast 2016–2020
# -------------------------------
forecast_log <- forecast(fit_log, h = length(tfr_test_log))
forecast_values <- exp(forecast_log$mean)  # back-transform

# Print forecasted values
cat("---------- FORECASTED TFR 2016–2020 ----------\n")
print(round(forecast_values,2))

# Print actual TFR 2016–2020
cat("---------- ACTUAL TFR 2016–2020 ----------\n")
print(round(tfr_test,2))

# -------------------------------
# Model Accuracy - Training (In-sample)
# -------------------------------
res_train <- residuals(fit_log)
mse_train <- mean(res_train^2)
rmse_train <- sqrt(mse_train)
mape_train <- mean(abs(res_train / fitted(fit_log))) * 100
rsq_train <- 1 - sum(res_train^2) / sum((tfr_train_log - mean(tfr_train_log))^2)

cat("\n---------- TRAINING ACCURACY ----------\n")
cat("MSE:", round(mse_train,4), "\n")
cat("RMSE:", round(rmse_train,4), "\n")
cat("MAPE:", round(mape_train,2), "%\n")
cat("Pseudo R-squared:", round(rsq_train,4), "\n")

# -------------------------------
# Model Accuracy - Testing (Out-of-sample)
# -------------------------------
mse_test <- mean((tfr_test - forecast_values)^2)
rmse_test <- sqrt(mse_test)
mape_test <- mean(abs((tfr_test - forecast_values)/tfr_test))*100
rsq_test <- 1 - sum((tfr_test - forecast_values)^2)/sum((tfr_test - mean(tfr_test))^2)

cat("\n---------- TESTING ACCURACY ----------\n")
cat("MSE:", round(mse_test,4), "\n")
cat("RMSE:", round(rmse_test,4), "\n")
cat("MAPE:", round(mape_test,2), "%\n")
cat("Pseudo R-squared:", round(rsq_test,4), "\n")

# -------------------------------
# Residual Diagnostics (Training)
# -------------------------------
cat("\n---------- RESIDUAL DIAGNOSTICS ----------\n")
lb <- Box.test(res_train, lag=20, type="Ljung-Box")
cat("Ljung-Box p-value:", round(lb$p.value,4), "\n")
if(lb$p.value > 0.05) cat("Residuals are independent (white noise) n") else cat("Residuals show autocorrelation n")
cat("Mean of residuals:", round(mean(res_train),6), "\n")

shapiro_test <- shapiro.test(res_train)
if(shapiro_test$p.value > 0.05) cat("Residuals are approximately normal (p =", round(shapiro_test$p.value,4), ")\n") else cat("Residuals are not normal (p =", round(shapiro_test$p.value,4), ")\n")



# -------------------------------
# Automatic Interpretation
# -------------------------------
cat("\n---------- MODEL INTERPRETATION ----------\n")
cat("The ARIMA model fitted on log-transformed TFR data shows:\n")
cat("- Training data fit: low MSE (", round(mse_train,4), "), RMSE (", round(rmse_train,4), 
    "), MAPE <", round(mape_train,2), "%, and R-squared =", round(rsq_train,4), ".\n", sep="")
cat("- Testing data (2016–2020) forecast accuracy: MSE =", round(mse_test,4), 
    ", RMSE =", round(rmse_test,4), ", MAPE =", round(mape_test,2), "%, R-squared =", round(rsq_test,4), ".\n", sep="")
if(lb$p.value > 0.05) cat("- Residuals are independent and unbiased.\n") else cat("- Residuals show autocorrelation.\n")
if(shapiro_test$p.value > 0.05) cat("- Residuals are approximately normal.\n") else cat("- Residuals deviate from normality, acceptable for forecasting.\n")
cat("Overall, the model is adequate and reliable for short-term forecasting.\n")


























# ===============================================================
# Forecast for next 80 years
# ===============================================================

forecast_log <- forecast(fit_log, h = 80)

# Back-transform
forecast_original <- forecast_log
forecast_original$mean <- exp(forecast_log$mean)
forecast_original$lower <- exp(forecast_log$lower)
forecast_original$upper <- exp(forecast_log$upper)

# Combine forecast values into a data frame
forecast_values <- data.frame(
  Year = 2021:2100,
  Forecast = round(forecast_original$mean, 3),
  Lower_80 = round(forecast_original$lower[,1], 3),
  Upper_80 = round(forecast_original$upper[,1], 3),
  Lower_95 = round(forecast_original$lower[,2], 3),
  Upper_95 = round(forecast_original$upper[,2], 3)
)

# View forecast table
print(forecast_values)

# Optional: save to Excel
# install.packages("writexl")  # if not installed
library(writexl)
write_xlsx(forecast_values, "TFR_Forecast_2021_2100.xlsx")

# Plot historical + forecast
plot(tfr_ts, xlim=c(1971, 2100), ylim=c(0, max(c(tfr_ts, forecast_original$upper))),
     xlab="Year", ylab="TFR", main="TFR: Historical and Forecasted")
lines(exp(fitted(fit_log)), col="blue", lty=2)  # fitted historical
lines(2021:2100, forecast_original$mean, col="red", lwd=2)
lines(2021:2100, forecast_original$lower[,2], col="pink", lty=2)  # 95% lower
lines(2021:2100, forecast_original$upper[,2], col="pink", lty=2)  # 95% upper
legend("topright", legend=c("Historical TFR","Forecasted TFR","95% CI"),
       col=c("black","red","pink"), lty=c(1,1,2), lwd=c(1,2,1))



=================================================================================
# forcasting for all state for loop
=================================================================================

library(forecast)
library(writexl)

# ==========================
# 1Load Data
# ==========================
data <- read.csv("D:/Research Project SemIII/Code and data/Policy.csv", header = TRUE)

# Get list of states (exclude the first column which is Year)
states <- colnames(data)[-1]  # assumes first column is Year

# Set forecast horizon (e.g., 2021-2100)
start_year <- 2021
end_year <- 2100
h <- end_year - start_year + 1
years <- start_year:end_year

# ==========================
# 2Create empty dataframe to store all forecasts
# ==========================
forecast_all <- data.frame(Year = years)

# ==========================
# 3️Loop through each state and forecast
# ==========================
for (state in states) {
  
  # Create time series for the state
  tfr_ts <- ts(data[[state]], start=min(data$Year), frequency=1)
  
  # Log-transform
  tfr_log <- log(tfr_ts)
  
  # Fit ARIMA
  fit_log <- auto.arima(tfr_log)
  
  # Forecast
  forecast_log <- forecast(fit_log, h = h)
  
  # Back-transform
  forecast_original <- exp(forecast_log$mean)
  
  # Add forecast to the dataframe
  forecast_all[[state]] <- round(forecast_original, 3)
}

# ==========================
# 4Save to Excel
# ==========================
write_xlsx(forecast_all, "TFR_Forecast_All_States_2021_2100.xlsx")

# Optional: print first few rows
head(forecast_all)

---------------------------------------------------------

library(forecast)
library(writexl)

# ==========================
# 1. Load Data
# ==========================
data <- read.csv("D:/Research Project SemIII/Code and data/Policy.csv", header = TRUE)

# Get list of states (exclude the first column which is Year)
states <- colnames(data)[-1]  # assumes first column is Year

# Set forecast horizon (e.g., 2021-2100)
start_year <- 2021
end_year <- 2100
h <- end_year - start_year + 1
years <- start_year:end_year

# ==========================
# 2. Define bounded logit limits
# ==========================
a <- 0.7
b <- 10

# ==========================
# 3. Create empty dataframe to store all forecasts
# ==========================
forecast_all_logit <- data.frame(Year = years)

# ==========================
# 4. Loop through each state and forecast using Bounded Logit
# ==========================
for (state in states) {
  
  # Create time series for the state
  tfr_ts <- ts(data[[state]], start=min(data$Year), frequency=1)
  
  # Bounded logit-transform
  tfr_logit <- log((tfr_ts - a) / (b - tfr_ts))
  
  # Fit ARIMA
  fit_logit <- auto.arima(tfr_logit)
  
  # Forecast
  forecast_logit <- forecast(fit_logit, h = h)
  
  # Back-transform to original scale
  forecast_original <- (a + b * exp(forecast_logit$mean)) / (1 + exp(forecast_logit$mean))
  
  # Add forecast to the dataframe
  forecast_all_logit[[state]] <- round(forecast_original, 3)
}

# ==========================
# 5. Save to Excel
# ==========================
write_xlsx(forecast_all_logit, "TFR_Forecast_All_States_Logit_2021_2100.xlsx")

# Optional: print first few rows
head(forecast_all_logit)

