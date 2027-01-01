load("Project_data/Project_data.Rdata")

# definition of sector abbreviation

sector_abbr <- c(
  "AI & Data Infrastructure"              = "AI/Data",
  "Consumer Staples"                      = "Staples",
  "Healthcare & Biotech"                  = "Health",
  "Financials & Banking"                  = "Fin",
  "Technology Hardware & Software"        = "Tech",
  "Industrials & Aerospace"               = "Ind",
  "Consumer Discretionary"                = "Disc",
  "Energy & Oil"                          = "Energy",
  "Communication Services & Entertainment"  = "Comm",
  "Utilities & Real Estate"               = "Util/RE"
)

# Significance for testing

alpha <- 0.05

# Definition of excess return matrix for multiple linear regression

excess_returns <- as.matrix(train_data[, 2:101])

library(robustbase)
library(MASS)

# MM-Estimator

?lmrob
?rlm

# Cross-validation (between robust model and regular model)
# Maybe univariate so for one stock and just do that for every stock?