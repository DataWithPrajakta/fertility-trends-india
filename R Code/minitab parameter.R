# Load required library
library(forecast)

# ---- STEP 1: Load your data ----
# Suppose your CSV file has columns: Year, TFR
data <- read.csv("D:/Research Project SemIII/Code and data/Policy.csv", header = TRUE)

# Extract the TFR column (adjust column name if needed)
tfr <- data[,3];tfr

# ---- STEP 2: Convert to time series ----
# Since data is annual, frequency = 1
tfr_ts <- ts(tfr, start = 1971, frequency = 1)

# ---- STEP 3: Fit ARIMA model automatically ----
model <- auto.arima(tfr_ts)

# ---- STEP 4: Display full summary ----
summary(model)

# ---- STEP 6: Forecast next 5 years ----
forecast_values <- forecast(model, h = 10)

# Print forecast results
print(forecast_values)

# ---- STEP 7: Plot forecast ----
plot(forecast_values, main = "TFR Forecast using Auto ARIMA", ylab = "TFR", xlab = "Year")
