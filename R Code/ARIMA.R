rm(list=ls())

library(forecast)
library(tseries)
library(lmtest)


# Read your CSV (adjust path/column as needed)
data <- read.csv("D:/Research Project SemIII/Code and data/Policy.csv", header = TRUE)
attach(data)
names(data)


===================================================

a=2
names(data[a])
tfr <- data[,a];tfr
tfr_ts <- ts(tfr, start = 1971, frequency = 1)
tfr_diff=diff(tfr_ts, differences = 1)

adf.test(tfr_diff)

kpss.test(tfr_diff)


====================================================


a=4
names(data[a])
tfr <- data[,a];tfr
tfr_ts <- ts(tfr, start = 1971, frequency = 1)

par(mfrow=c(1,1)) 
plot(tfr_ts, main = colnames(data)[a], ylab = "TFR", xlab = "Year", col = "blue", lwd = 1.5)

auto.arima(tfr_ts, seasonal = FALSE, max.p = 3, max.q = 3)
tfr_diff=diff(tfr_ts, differences = 1)

par(mfrow = c(1,1))
par(oma = c(0, 0, 0, 0)) 
par(fig = c(0, 1, 0.65, 1), mar = c(0, 4, 2, 2))
plot(tfr_diff,main = "Differenced TFR Series (1st difference)",ylab = "Differenced TFR",xlab = "",col = "darkgreen", lwd = 2)
par(fig = c(0, 0.5, 0, 0.55), new = TRUE, mar = c(4, 4, 2, 1))
acf(tfr_diff, main = "ACF of Differenced TFR")
par(fig = c(0.5, 1, 0, 0.55), new = TRUE, mar = c(4, 4, 2, 2))  # increase left margin
pacf(tfr_diff, main = "PACF of Differenced TFR", ylab = "PACF")

model=auto.arima(tfr_ts, seasonal = FALSE, max.p = 3, max.q = 3)
summary(model)

checkresiduals(model)
res <- residuals(model)
par(mfrow = c(1,2))
acf(res, main = "ACF of Residuals")
pacf(res, main = "PACF of Residuals")

forecast_10 <- forecast(model, h = 10)
print(forecast_10)

plot(forecast_10, main = "Forecast from ARIMA Model",xlab="Year",ylab="TFR", col = "blue", flty = 2)
legend("topright",legend = c("Forecasted TFR", "95% Confidence Interval"),col = c("blue", "gray"),lty = c(2, NA),lwd = c(2, NA),pch = c(NA, 15),pt.cex = 2,bty = "n")   # no border








a=2
tfr <- data[,a];tfr
tfr_ts <- ts(tfr, start = 1971, frequency = 1)
auto.arima(tfr_ts, seasonal = FALSE, max.p = 3, max.q = 3, trace = TRUE)
========================================================================
Trainin and Testing
=========================================================================

a=3
  tfr <- data[, a]
  tfr_ts <- ts(tfr, start = 1971, frequency = 1)
  train <- window(tfr_ts, end = 1971 + 44)
  test  <- window(tfr_ts, start = 1971 + 45)
  model <- auto.arima(train, seasonal = FALSE, max.p = 3, max.q = 3)
summary(model)
fcast <- forecast(model, h = length(test))
accuracy(fcast, test)


a=17
 tfr <- data[11:50, a]
  tfr_ts <- ts(tfr, start = 1981, frequency = 1)
  train <- window(tfr_ts, end = 1981 + 34)
  test  <- window(tfr_ts, start = 1981 + 35)
  model <- auto.arima(train, seasonal = FALSE, max.p = 3, max.q = 3)
  fcast <- forecast(model, h = length(test))
accuracy(fcast, test)



library(forecast)

# ---- Create empty list to store results ----
acc_list <- list()

# ---- Loop through 14 states (columns 2 to 15) ----
for (a in 2:15) {

  tfr <- data[, a]
  tfr_ts <- ts(tfr, start = 1971, frequency = 1)
  
  # Split data: 45 train, 5 test
  train <- window(tfr_ts, end = 1971 + 44)
  test  <- window(tfr_ts, start = 1971 + 45)
  
  # Fit ARIMA model
  model <- auto.arima(train, seasonal = FALSE, max.p = 3, max.q = 3)
  fcast <- forecast(model, h = length(test))
  

  # Accuracy
  acc <- accuracy(fcast, test)
  acc_df <- acc[, c("ME", "RMSE", "MAE", "MPE", "MAPE")]
  rownames(acc_df) <- c("Training", "Testing")
  
  acc_list[[names(data)[a]]] <- acc_df
}

# ---- Combine into one summary table ----
metrics <- colnames(acc_list[[1]])
summary_df <- data.frame(Metric = metrics)

for (state in names(acc_list)) {
  acc_df <- t(acc_list[[state]])  # transpose
  summary_df[[paste0(state, "_Train")]] <- acc_df[, "Training"]
  summary_df[[paste0(state, "_Test")]]  <- acc_df[, "Testing"]
}
summary_df

# ---- Save as CSV ----
write.csv(summary_df, "TFR_Accuracy_Summary_14States.csv", row.names = FALSE)


