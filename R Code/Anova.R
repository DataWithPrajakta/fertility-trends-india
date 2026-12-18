df=read.csv("D:/Research Project SemIII/Code and data/anova.csv")
attach(df)
head(df)

# Fit One-Way ANOVA Model
model1 <- aov(TFR ~ State, data = df)
summary(model1)

# Residual
res <- residuals(model1)

# Shapiro–Wilk test  (p-value > 0.05 residuals are normally distributed)
shapiro.test(res)

# Histogram of residuals
hist(res,main = "Histogram of ANOVA Residuals",xlab = "Residuals",col = "lightblue",border = "black")

# Q-Q plot
qqnorm(res)
qqline(res, col = "red", lwd = 2)

# Homogeneity of variance test (p value> 0.05  variances are homogeneous)
library(car)
leveneTest(TFR ~ State, data = df)

# Kruskal–Wallis Test (nonparametric alternative to one-way ANOVA)
# p ≤ 0.05 At least one State’s median TFR is significantly different from the others.
kruskal.test(TFR ~ State, data = df)


# --- Step 7: Optional – Visualize distributions ---
library(ggplot2)
ggplot(df, aes(x = State, y = TFR)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  labs(title = "Distribution of TFR by State",
       x = "State",
       y = "Total Fertility Rate (TFR)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
