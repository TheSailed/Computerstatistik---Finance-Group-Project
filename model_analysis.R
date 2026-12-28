data <- readRDS("data_stocks")
alpha <- 0.05

split_idx  <- floor(0.8 * nrow(data))
train_data <- data[1:split_idx, ]
test_data  <- data[(split_idx + 1):nrow(data), ]

excess_returns <- as.matrix(train_data[, 2:101])
fit <- lm(excess_returns ~ `Mkt-RF`, data = train_data)
fit_full <- lm(excess_returns ~ `Mkt-RF` + SMB + HML, data = train_data)
s_full <- summary(fit_full)
s_full

# First: A summary of the results
# Test if the coefficients are significant across all responses
res <- manova(excess_returns ~ `Mkt-RF` + SMB + HML, data = train_data)
summary(res, test = "Wilks")
# All three coefficients are significant


# Now we count how many p-values are significant
p_vals <- sapply(s_full, function(x) x$coefficients[, "Pr(>|t|)"])
p_vals
rowSums(p_vals < alpha)
# Every Mkt-Rf coefficient is significant, almost every HML one is significant
# and only 67 SMB coefficients are significant

# Now we look at the distribution of the R squared values of each regression
r_squared_vals <- sapply(s_full, function(x) x$r.squared)
quantile(r_squared_vals)
IQR(r_squared_vals)


# This is a Wilks test to check if the full model is better than the reduced model
anova(fit_full, fit, test = "Wilks")
# p-value of basically 0, we reject the null hypothesis that the coefficients of
# SMB and HML in the full model are zero.

ncol(test_data)

# Testing the models on the test dataset
pred_vals <- unlist(predict(fit, newdata = test_data[102:105]))
pred_vals_full <- unlist(predict(fit_full, newdata = test_data[102:105]))


# TODO: Calculate MSE properly
true_vals <- unlist(test_data[2:101])

MSE <- mean((pred_vals - true_vals)^2)
MSE_full <- mean((pred_vals_full - true_vals)^2)
MSE
MSE_full
