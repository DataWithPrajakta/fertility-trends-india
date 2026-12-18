
# Load required packages
if(!require(forecast)) install.packages("forecast", repos="https://cran.rstudio.com")
if(!require(tseries)) install.packages("tseries", repos="https://cran.rstudio.com")
library(forecast)
library(tseries)

# -------------------------------
# Load your data
# -------------------------------
data <- read.csv("D:/Research Project SemIII/Code and data/Policy.csv", header = TRUE)
tfr_ts <- ts(data$ALL.INDIA, start=1971, frequency=1)  # yearly data






library(forecast)

# Load data
data <- read.csv("D:/Research Project SemIII/Code and data/Policy.csv", header = TRUE)

# Bounded logit limits
a <- 0.7; b <- 10

# Accuracy function
metrics <- function(actual, predicted){
  err <- actual - predicted
  mse <- mean(err^2)
  rmse <- sqrt(mse)
  rsq  <- 1 - sum(err^2) / sum((actual - mean(actual))^2)
  list(rmse=rmse, rsq=rsq)
}

# Residual check
check_one <- function(fit){
  res <- residuals(fit)
  lb_p <- Box.test(res, lag=20, type="Ljung-Box")$p.value
  list(lb_p=lb_p)
}

# Output dataframe
results <- data.frame(
  State = character(),
  RMSE_Log = numeric(),
  RMSE_Logit = numeric(),
  R2_Log = numeric(),
  R2_Logit = numeric(),
  Best_Model = character(),
  p_Log = numeric(),
  d_Log = numeric(),
  q_Log = numeric(),
  p_Logit = numeric(),
  d_Logit = numeric(),
  q_Logit = numeric(),
  stringsAsFactors = FALSE
)

# Loop for each state column
for(col in names(data)[-1]){   # assuming first column is Year
  ts_data <- ts(data[[col]], start=1971, frequency=1)
  train_ts <- window(ts_data, end=c(2015))
  test_ts  <- window(ts_data, start=c(2016))
  h <- length(test_ts)
  
  # Model A: Log-ARIMA
  fitA <- auto.arima(log(train_ts))
  fA <- forecast(fitA, h=h)
  predA <- exp(fA$mean)
  
  # Model B: Bounded Logit-ARIMA
  fitB <- auto.arima(log((train_ts - a)/(b - train_ts)))
  fB <- forecast(fitB, h=h)
  predB <- (a + b * exp(fB$mean)) / (1 + exp(fB$mean))
  
  # Accuracy
  metA <- metrics(test_ts, predA)
  metB <- metrics(test_ts, predB)
  
  # Residual diagnostic
  diagA <- check_one(fitA)
  diagB <- check_one(fitB)
  
  # Choose best model
  if(metA$rmse < metB$rmse && diagA$lb_p > 0.05){
    best <- "Log-ARIMA"
  } else if(metB$rmse < metA$rmse && diagB$lb_p > 0.05){
    best <- "Bounded Logit-ARIMA"
  } else {
    best <- "Similar"
  }
  
  # Extract only (p,d,q)
  parmsA <- fitA$arma
  parmsB <- fitB$arma
  
  results <- rbind(results, data.frame(
    State = col,
    RMSE_Log = round(metA$rmse,4),
    RMSE_Logit = round(metB$rmse,4),
    R2_Log = round(metA$rsq,4),
    R2_Logit = round(metB$rsq,4),
    Best_Model = best,
    p_Log = parmsA[1],
    d_Log = parmsA[6],
    q_Log = parmsA[2],
    p_Logit = parmsB[1],
    d_Logit = parmsB[6],
    q_Logit = parmsB[2]
  ))
}

# View results
results




library(forecast)

# Load data
data <- read.csv("D:/Research Project SemIII/Code and data/Policy.csv", header = TRUE)

# Bounded logit limits
a <- 0.7; b <- 10

# Choose the year up to which you want to fit the model
forecast_year <- 2015  # change this as needed

# Accuracy function
metrics <- function(actual, predicted){
  err <- actual - predicted
  mse <- mean(err^2)
  rsq <- 1 - sum(err^2) / sum((actual - mean(actual))^2)
  list(mse = mse, rsq = rsq)
}

# Output dataframe
results_full <- data.frame(
  State = character(),
  MSE_Log = numeric(),
  R2_Log = numeric(),
  MSE_Logit = numeric(),
  R2_Logit = numeric(),
  p_Log = numeric(),
  d_Log = numeric(),
  q_Log = numeric(),
  p_Logit = numeric(),
  d_Logit = numeric(),
  q_Logit = numeric(),
  stringsAsFactors = FALSE
)

# Loop for each state column
for(col in names(data)[-1]){   # assuming first column is Year
  # Subset data up to forecast_year
  ts_data <- ts(data[[col]][data$Year <= forecast_year], start=min(data$Year), frequency=1)
  
  # Model A: Log-ARIMA
  fitA <- auto.arima(log(ts_data))
  fittedA <- exp(fitted(fitA))  # fitted values on original scale
  metA <- metrics(ts_data, fittedA)
  
  # Model B: Bounded Logit-ARIMA
  fitB <- auto.arima(log((ts_data - a)/(b - ts_data)))
  fittedB <- (a + b * exp(fitted(fitB))) / (1 + exp(fitted(fitB)))  # back-transform
  metB <- metrics(ts_data, fittedB)
  
  # Extract (p,d,q)
  parmsA <- fitA$arma
  parmsB <- fitB$arma
  
  # Store results
  results_full <- rbind(results_full, data.frame(
    State = col,
    MSE_Log = round(metA$mse,4),
    R2_Log = round(metA$rsq,4),
    MSE_Logit = round(metB$mse,4),
    R2_Logit = round(metB$rsq,4),
    p_Log = parmsA[1],
    d_Log = parmsA[6],
    q_Log = parmsA[2],
    p_Logit = parmsB[1],
    d_Logit = parmsB[6],
    q_Logit = parmsB[2]
  ))
}

# View results
results_full



