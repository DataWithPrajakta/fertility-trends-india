install.packages("tseries")   # for adf.test() and kpss.test()
library(tseries)


x=c(0.3,
-0.4,
-0.1,
0.6,
-0.2,
-0.3,
-0.2,
0.1,
-0.2,
0.0,
0.1,
-0.1,
-0.1,
-0.5,
0.3,
-0.2,
0.0,
0.0,
0.1,
-0.2,
-0.2,
-0.2,
0.0,
0.0,
-0.1,
-0.1,
-0.1,
0.0,
0.1,
-0.1,
-0.1,
0.0,
-0.1,
-0.1,
-0.1,
-0.1,
-0.1,
0.0,
-0.1,
-0.1,
0.0,
-0.2,
-0.1,
0.0,
0.0,
-0.1,
0.0,
0.0,
-0.1
)
x
adf.test(x)   # Augmented Dickey-Fuller Test
# p.value < 0.05 : The series IS STATIONARY


kpss.test(x)  # KPSS Test
# p.value < 0.05 : The series is NON-STATIONARY


