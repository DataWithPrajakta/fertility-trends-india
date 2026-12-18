# Load libraries
library(dplyr)


data1 <- read.csv("D:/Research Project SemIII/Code and data/Policy.csv", header = TRUE)
data2 <- read.csv("D:/Research Project SemIII/Code and data/Literacy.csv", header = TRUE)

# Make sure both have the same years
TFR <- data1$ALL.INDIA
Literacy <- data2$ALL.INDIA

# Confirm both are same length
length(TFR)
length(Literacy)

# Now combine just those two columns
data_allindia <- data.frame(TFR, Literacy)

# Run regression
model_same <- lm(TFR ~ Literacy, data = data_allindia)
summary(model_same)






# Select All-India columns
TFR <- data1$ALL.INDIA
Literacy <- data2$ALL.INDIA

# Create a data frame
df <- data.frame(Year = data1$Year, TFR, Literacy)

# Create TFR after 5 years
df$TFR_after5 <- lead(df$TFR, 5)   # shifts TFR 5 years ahead

# Remove rows with NA (because last 5 years will have no future TFR)
df_lag <- na.omit(df)

# Run regression: TFR after 5 years ~ Literacy
model_lag <- lm(TFR_after5 ~ Literacy, data = df_lag)
summary(model_lag)

# Optional: scatter plot with regression line
plot(df_lag$Literacy, df_lag$TFR_after5,
     xlab = "Literacy Rate (%)",
     ylab = "TFR After 5 Years",
     main = "Literacy vs TFR (Lagged 5 Years)")
abline(model_lag, col = "blue", lwd = 2)









