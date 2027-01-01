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

# CAPM -----

## fit and summary 

fit <- lm(excess_returns ~ `Mkt-RF`, data = train_data)
s <- summary(fit)

## Box plot of Factor Betas

beta_hats <- coef(fit)["`Mkt-RF`", ]

sectors <- sector_abbr[ticker_sectors$Sector[match(names(beta_hats), ticker_sectors$Ticker)]]
boxplot(beta_hats ~ sectors, las = 2, xlab = "", ylab = "Beta CAPM")

## MANOVA test <- to see if the beta is jointly zero across all regressions

res_capm <- manova(excess_returns ~ `Mkt-RF`, data = train_data)
summary(res_capm, test = "Wilks") # <- Highly significant so not all jointly zero

## Boxplot of Adjusted R squared

adj_r2 <- sapply(s, function(x) x$adj.r.squared)
boxplot(adj_r2 ~ sectors, las = 2, xlab = "", ylab = "Adjusted R-squared (CAPM)")

min_r2 <- min(adj_r2)
abline(h = min_r2, col = "red", lty = 2)
text(x = 1, y = min_r2,
     labels = paste("Min =", round(min_r2, 3)),
     pos = 3, col = "red", cex = 0.8)


# FF 3 Factor Models --------

## Fitting and Summary

fit_full <- lm(excess_returns ~ `Mkt-RF` + SMB + HML, data = train_data)
s_full <- summary(fit_full)

## Box Plot of MKT-RF, SMB, HML Factor across sectors

beta_hats_market <- coef(fit_full)["`Mkt-RF`", ]
beta_hats_smb <- coef(fit_full)["SMB", ]
beta_hats_hml <- coef(fit_full)["HML", ]

### MKT-RF

sectors <- sector_abbr[ticker_sectors$Sector[match(names(beta_hats_market), ticker_sectors$Ticker)]]
boxplot(beta_hats_market ~ sectors, las = 2, xlab = "", ylab = "Beta_market")

### SMB

sectors <- sector_abbr[ticker_sectors$Sector[match(names(beta_hats_smb), ticker_sectors$Ticker)]]
boxplot(beta_hats_smb ~ sectors, las = 2, xlab = "", ylab = "Beta_smb")

### HML

sectors <- sector_abbr[ticker_sectors$Sector[match(names(beta_hats_hml), ticker_sectors$Ticker)]]
boxplot(beta_hats_hml ~ sectors, las = 2, xlab = "", ylab = "Beta_hml")


## MANOVA test <- to see if each factor beta (Mkt-RF, SMB, HML) is jointly zero across all regressions

res_ff <- manova(excess_returns ~ `Mkt-RF` + SMB + HML, data = train_data)
summary(res_ff, test = "Wilks") # All three coefficients are significant acording to choosen significane


### How many P-vals are significant across all regressions

p_vals <- sapply(s_full, function(x) x$coefficients[, "Pr(>|t|)"])
p_vals
rowSums(p_vals < alpha)

# Every Mkt-Rf coefficient is significant, almost every HML one is significant
# and only 67 SMB coefficients are significant


# Now we look at the distribution of the R squared values of each regression

r_squared_vals <- sapply(s_full, function(x) x$r.squared)
quantile(r_squared_vals)
IQR(r_squared_vals)

min(r_squared_vals)

adj_r2_ff <- sapply(s_full, function(x) x$adj.r.squared)
boxplot(adj_r2_ff ~ sectors, las = 2, xlab = "", ylab = "Adjusted R-squared (FF-3)")

min_r2 <- min(adj_r2_ff)
abline(h = min_r2, col = "red", lty = 2)
text(x = 1, y = min_r2,
     labels = paste("Min =", round(min_r2, 3)),
     pos = 3, col = "red", cex = 0.8)

# Test for difference in the models ----

## MANOVA model comparison (Wilks' Lambda): FF3 vs. CAPM
# Tests H0: SMB and HML coefficients are jointly zero across all 100 regressions
anova(fit, fit_full, test = "Wilks")

# p-value of basically 0, we reject the null hypothesis that the coefficients of
# SMB and HML in the full model are zero.

# Out of sample performance of the models based on Error ------


# Actual excess returns on the test set
y_test <- as.matrix(test_data[, 2:101])

# Predictions (returns a matrix with the same dimensions as y_test)
pred_capm <- predict(fit, newdata = test_data)
pred_ff3  <- predict(fit_full, newdata = test_data)

# Individual MSE per stock (column-wise mean squared error)
mse_capm_ind <- colMeans((y_test - pred_capm)^2)
mse_ff3_ind  <- colMeans((y_test - pred_ff3)^2)

# How many stocks have a lower out-of-sample MSE with FF3?
sum(mse_ff3_ind < mse_capm_ind)

# Compare distribution / quick side-by-side boxplot
summary(mse_capm_ind)
summary(mse_ff3_ind)
boxplot(mse_capm_ind, mse_ff3_ind,
        names = c("CAPM", "FF3"),
        ylab = "Test MSE")

# Difference per stock (positive = FF3 is better)
mse_diff <- (mse_capm_ind - mse_ff3_ind) * 10^5

boxplot(mse_diff ~ sectors,
        las = 2,
        xlab = "",
        ylab = expression("MSE Reduction (CAPM - FF3) [" %*% 10^-5 * "]"))
abline(h = 0, col = "red", lty = 2)

# Overall MSE across all 100 stocks and all test dates
mse_capm_overall <- mean((y_test - pred_capm)^2)
mse_ff3_overall  <- mean((y_test - pred_ff3)^2)

c(CAPM = mse_capm_overall, FF3 = mse_ff3_overall)

# Summary ----
## What does all of this tell us:
## In the CAPM WE ARE able to explan at least 10% of the variantion on the train data
## THis is stron as our train data contains stable and instable market times.

## The LARGER MODEL has statistical significant evedicnce of adding explanatory power
## It explains more But as we have seen in the adj R ^2 plots some secors are better explained then others
## Sugessting that different factors could be secror individual

## We have no diagnostic yet how individual points drive the regressions <- We need to inverstigate that



# Diagnostics: Leverage, Vertical & Multivariate Outliers (FF3) ----

## 1. Horizontal Outliers / Leverage (same for all 100 stocks)
# Hat values h_ii measure how extreme a date's factor combination (Mkt-RF, SMB, HML) is
h <- hatvalues(fit_full)
p <- ncol(model.matrix(fit_full))   # 4 (Intercept + 3 factors)
n <- nrow(train_data)
h_thresh <- 2 * p / n               # Standard rule of thumb: 2p / n

plot(h, type = "h", ylab = "Leverage (Hat value)", xlab = "Observation Index",
     main = "Leverage of Trading Days (FF3)")
abline(h = h_thresh, col = "red", lty = 2)

# Dates with highest leverage
which(h > h_thresh)
train_data[order(h, decreasing = TRUE)[1:5], c("Date", "Mkt-RF", "SMB", "HML")] # adjust "Date" if named differently


## 2. Vertical Outliers (per stock, via standardized residuals)
# Residual matrix (rows = dates, cols = 100 stocks)
res_mat <- residuals(fit_full)
# Standardized residuals accounting for leverage: e_ij / (s_j * sqrt(1 - h_i))
sigma_hat <- apply(res_mat, 2, sd)
std_res <- sweep(res_mat, 2, sigma_hat, "/") / sqrt(1 - h)

# Count how many days each stock has |std_res| > 3
outliers_per_stock <- colSums(abs(std_res) > 3)
summary(outliers_per_stock)
boxplot(outliers_per_stock ~ sectors, las = 2, xlab = "",
        ylab = "Days with |Std. Residual| > 3")

# Which dates trigger extreme vertical outliers across the most stocks at once?
outliers_per_day <- rowSums(abs(std_res) > 3)
plot(outliers_per_day, type = "h", xlab = "Observation Index",
     ylab = "# of Stocks with |Std. Res| > 3",
     main = "Simultaneous Vertical Outliers")


## 3. Multivariate Outliers (Mahalanobis distance of residual matrix)
# Checks if a day's 100-stock residual vector is jointly unusual
# (Only works cleanly if n > 100; otherwise cov(res_mat) is singular)
if (n > ncol(res_mat)) {
  m_dist <- mahalanobis(res_mat,
                        center = colMeans(res_mat),
                        cov = cov(res_mat))
  chi_thresh <- qchisq(1 - alpha, df = ncol(res_mat))
  
  plot(m_dist, type = "h", xlab = "Observation Index",
       ylab = "Mahalanobis Distance (D^2)",
       main = "Multivariate Residual Outliers")
  abline(h = chi_thresh, col = "red", lty = 2)
  
  # Number of multivariate outlier days at alpha = 0.05
  sum(m_dist > chi_thresh)
}
