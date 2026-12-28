data <- readRDS("data_stocks")
alpha <- 0.05

library(robustbase)
library(MASS)

# MM-Estimator

?lmrob
?rlm

# Cross-validation (between robust model and regular model)
# Maybe univariate so for one stock and just do that for every stock?