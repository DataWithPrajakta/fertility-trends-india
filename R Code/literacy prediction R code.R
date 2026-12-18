
## -------- 1) Install & load packages --------
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
if (!requireNamespace("minpack.lm", quietly = TRUE)) install.packages("minpack.lm")

library(ggplot2)
library(minpack.lm)

## -------- 2) Your data (enter years and literacy values) --------
Year <- c(1961,1971,1981,1991,2001,2011) # years


_________________________________________________

library(minpack.lm)

logistic_growth_predict_one <- function(year, values, predict_year) {
  
  # Clean data
  df <- data.frame(year = year, values = values)
  df <- df[!is.na(df$values), ]
  df <- df[order(df$year), ]
  df$values <- pmin(pmax(df$values, 0), 100)
  df$y <- df$values / 100
  
  # Rescale years to start from 0 for numerical stability
  df$year_scaled <- df$year - min(df$year)
  predict_year_scaled <- predict_year - min(df$year)
  
  # Better starting values
  K_start <- max(df$y) * 1.05
  y0 <- df$y[1]
  a_start <- log((K_start - y0)/y0)
  b_start <- 0.1
  
  # Fit logistic model
  fit <- nlsLM(
    y ~ K / (1 + exp(-(a + b * year_scaled))),
    data = df,
    start = list(K = K_start, a = a_start, b = b_start),
    control = nls.lm.control(maxiter = 1000)
  )
  
  # Predict
  pred_df <- data.frame(year = predict_year)
  pred_df$predicted <- 100 * predict(fit, newdata = data.frame(year_scaled = predict_year_scaled))
  pred_df$predicted <- pmin(pmax(pred_df$predicted, 0), 100)
  
  return(pred_df)
}
-----------------------------------------------------

data=read.csv("D:/Research Project SemIII/Code and data/r literacy 1961-2011.csv");data
attach(data)


XX=matrix(0,ncol=1,nrow=16)
colnames(XX) <- 2021
rownames(XX) <- Region
XX


for ( i in 1:length(Region)){
	LIT=as.numeric(data[i,-1]);LIT
	
	X=logistic_growth_predict_one(Year,LIT,2021)[1,2];X
print(logistic_growth_predict_one(Year,LIT,2021))

	XX[i,1]=X
}

XX

write.csv(XX, "LIT_prediction_2021.csv")


