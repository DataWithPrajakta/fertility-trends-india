# chow test
# =================================================================================


# Install packages if not already installed
install.packages("strucchange")
library(strucchange)

# Load TFR data CSV

tfr_data <- read.csv("D:/Research Project SemIII/Code and data/Analysis Data/policy.csv")
tfr_data

l=which(tfr_data$Year == 1991);l
u=which(tfr_data$Year == 2009);u

data=tfr_data[l:u,];data
attach(data)
break_point <- which(data$Year == 2000);break_point

X=matrix(0,nrow=length(state),ncol=2);X
colnames(X) <- c("f_statistics", "P_value")
rownames(X) <- colnames(data)[-1]
X

for(i in 1: length(state)){
	# Perform Chow test
	chow_test <- sctest(data[,i+1] ~ Year, type="Chow", point=break_point)
	X[i,]=c(chow_test$statistic,chow_test$p.value)
}
X


===============================================================================
=====================================================================================

# which chose


tfr_data <- read.csv("D:/Research Project SemIII/Code and data/Analysis Data/policy.csv")
tfr_data
# -------------------------------
# Step 1: Subset data (1991–2009)
# -------------------------------
data <- tfr_data[tfr_data$Year >= 1991 & tfr_data$Year <= 2009, ]

# -------------------------------
# Step 2: Create policy variables
# -------------------------------
data$Policy <- ifelse(data$Year >= 2000, 1, 0)
data$YearsAfterPolicy <- ifelse(data$Year >= 2000, data$Year - 2000, 0)

# -------------------------------
# Step 3: Load package for Durbin-Watson test
# -------------------------------
if(!require(lmtest)) install.packages("lmtest", repos="https://cran.rstudio.com")
library(lmtest)

# -------------------------------
# Step 4: Prepare output table
# -------------------------------
state_names <- colnames(data)[!colnames(data) %in% c("Year", "Policy", "YearsAfterPolicy")]
assumption_df <- data.frame(State = state_names,
                            Panel_Regression = NA,
                            ARIMA = NA,
                            stringsAsFactors = FALSE)

# -------------------------------
# Step 5: Loop over states
# -------------------------------
for(i in 1:length(state_names)){
  
  state_col <- state_names[i]
  
  # Panel regression assumptions
  formula <- as.formula(paste(state_col, "~ Year + Policy + YearsAfterPolicy"))
  model <- lm(formula, data = data)
  
  # 1. Linearity check: correlation between Year and TFR
  corr <- cor(data$Year, data[[state_col]])
  linearity_ok <- ifelse(!is.na(corr) & abs(corr) < 0.99, TRUE, FALSE)
  
  # 2. Residual autocorrelation: Durbin-Watson
  dw_test <- try(durbinWatsonTest(model), silent = TRUE)
  if(class(dw_test) == "try-error"){
    autocorr_ok <- FALSE
  } else {
    autocorr_ok <- (dw_test$dw > 1.5 & dw_test$dw < 2.5)
  }
  
  # Decision for Panel regression
  panel_use <- ifelse(linearity_ok & autocorr_ok, "Yes", "No")
  
  # ARIMA assumptions
  n_years <- nrow(data)
  ts_state <- ts(data[[state_col]])
  min_points_ok <- n_years >= 10
  diff_ts <- diff(ts_state)
  stationary_ok <- length(diff_ts) >= 2
  arima_use <- ifelse(min_points_ok & stationary_ok, "Yes", "No")
  
  # Save to dataframe
  assumption_df$Panel_Regression[i] <- panel_use
  assumption_df$ARIMA[i] <- arima_use
}

# -------------------------------
# Step 6: View result
# -------------------------------
assumption_df


==================================================================================

# ARIMA

# -------------------------------
# Step 1: Install and load forecast package
# -------------------------------
if(!require(forecast)) install.packages("forecast", repos="https://cran.rstudio.com")
library(forecast)

# -------------------------------
# Step 2: Subset data (1991–2009)
# -------------------------------
data <- tfr_data[tfr_data$Year >= 1991 & tfr_data$Year <= 2009, ]

# -------------------------------
# Step 3: Create policy variables
# -------------------------------
data$Policy <- ifelse(data$Year >= 2000, 1, 0)                # immediate effect
data$YearsAfterPolicy <- ifelse(data$Year >= 2000, data$Year - 2000, 0) # gradual effect

# -------------------------------
# Step 4: Prepare output table
# -------------------------------
state_names <- colnames(data)[!colnames(data) %in% c("Year", "Policy", "YearsAfterPolicy")]
arima_results <- data.frame(State = state_names,
                            Policy_Effect = NA,
                            Policy_pvalue = NA,
                            SlopeChange = NA,
                            Slope_pvalue = NA,
                            stringsAsFactors = FALSE)

# -------------------------------
# Step 5: Loop over states
# -------------------------------
for(i in 1:length(state_names)){
  
  state_col <- state_names[i]
  ts_state <- ts(data[[state_col]])
  
  # ARIMA with external regressors
  xreg <- as.matrix(data[,c("Policy","YearsAfterPolicy")])
  
  # Fit ARIMA model (auto.arima chooses best p,d,q)
  fit <- auto.arima(ts_state, xreg = xreg)
  
  # Extract coefficients
  coefs <- coef(fit)
  se <- sqrt(diag(fit$var.coef))
  
  # Compute approximate t-values and p-values
  t_values <- coefs / se
  p_values <- 2 * (1 - pnorm(abs(t_values)))  # two-sided
  
  # Save results
  arima_results$Policy_Effect[i] <- coefs["Policy"]
  arima_results$Policy_pvalue[i] <- p_values["Policy"]
  arima_results$SlopeChange[i] <- coefs["YearsAfterPolicy"]
  arima_results$Slope_pvalue[i] <- p_values["YearsAfterPolicy"]
}

# -------------------------------
# Step 6: View results
# -------------------------------
arima_results

# Install and load packages if needed
if(!require(writexl)) install.packages("writexl", repos="https://cran.rstudio.com")
library(writexl)

# Add Interpretation column (plain-language)
arima_results$Interpretation <- NA
for(i in 1:nrow(arima_results)){
  im_effect <- ifelse(arima_results$Policy_pvalue[i] < 0.05, "Significant immediate effect", "No immediate effect")
  slope_eff <- ifelse(arima_results$Slope_pvalue[i] < 0.05, "Significant gradual decline", "No significant gradual change")
  arima_results$Interpretation[i] <- paste(im_effect, "+", slope_eff)
}

# Save to Excel in your specified folder
write_xlsx(arima_results, "D:/Research Project SemIII/Code and data/Analysis Data/arima_results.xlsx")

