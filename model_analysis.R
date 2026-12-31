for (pkg in c("quantmod", "frenchdata")) {
  if (!require(pkg, character.only = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

# load stocks
tickers <- c(
  # 1. AI & Data Infrastructure
  "NVDA", "MSFT", "GOOGL", "AMZN", "META", "AVGO", "AMD", "ORCL", "SAP", "SMCI",
  # 2. Consumer Staples
  "PG", "KO", "PEP", "WMT", "COST", "PM", "MO", "MDLZ", "CL", "TGT",
  # 3. Healthcare & Biotech
  "LLY", "JNJ", "ABBV", "PFE", "MRK", "UNH", "TMO", "ABT", "AMGN", "DHR",
  # 4. Financials & Banking
  "JPM", "BAC", "WFC", "C", "GS", "MS", "V", "MA", "AXP", "BLK",
  # 5. Technology Hardware & Software
  "AAPL", "CRM", "ADBE", "INTC", "CSCO", "QCOM", "TXN", "IBM", "NOW", "PANW",
  # 6. Industrials & Aerospace
  "CAT", "GE", "HON", "BA", "LMT", "RTX", "DE", "UNP", "UPS", "MMM",
  # 7. Consumer Discretionary
  "TSLA", "HD", "NKE", "MCD", "SBUX", "LOW", "BKNG", "TJX", "CMG", "MAR",
  # 8. Energy & Oil
  "XOM", "CVX", "COP", "SLB", "EOG", "MPC", "PSX", "VLO", "OXY", "HAL",
  # 9. Communication Services & Entertainment
  "NFLX", "DIS", "CMCSA", "T", "VZ", "TMUS", "LYV", "TTWO", "SPOT", "CHTR",
  # 10. Utilities & Real Estate
  "NEE", "DUK", "SO", "AEP", "SRE", "PLD", "AMT", "CCI", "EQIX", "O"
)

stopifnot(length(unique(tickers)) == 100)
start_date <- "2020-01-01"
end_date <- "2026-10-30"

df_prices <- do.call(merge,
                     lapply(tickers, \(x)
                            Ad(getSymbols(x, from = start_date,
                                          to = end_date,
                                          auto.assign = FALSE))))
colnames(df_prices) <- tickers
df_prices <- data.frame(Date = index(df_prices), coredata(df_prices))
df_prices <- na.omit(df_prices)
df_prices$Date <- as.Date(df_prices$Date)

# compute stock returns
prices <- df_prices[, -1]
returns <- data.frame(
  Date = df_prices$Date[-1],
  prices[-1, ] / prices[-nrow(prices), ] - 1
)

# looad fama french
ff_3_daily_raw <- download_french_data("Fama/French 3 Factors [Daily]")
ff_3_daily <- as.data.frame(ff_3_daily_raw$subsets$data[[1]])
ff_3_daily$date <- as.Date(as.character(ff_3_daily$date), format = "%Y%m%d")
factor_cols_names <- c("Date", "Mkt-RF", "SMB", "HML", "RF")
names(ff_3_daily) <- factor_cols_names
factor_cols <- c("Mkt-RF", "SMB", "HML", "RF")
for (col in factor_cols) {
  ff_3_daily[[col]] <- ff_3_daily[[col]] / 100
}
ff <- ff_3_daily[ff_3_daily$Date >=
                   as.Date(start_date) & ff_3_daily$Date <= as.Date(end_date), ]
rownames(ff) <- NULL

# combine the two sets
data <- merge(returns, ff, by = "Date")
data <- na.omit(data)
data[, 2:101] <- data[, 2:101] - data[[105]]

#start analysis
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

print(data$Date[split_idx])


sector_names <- c(
  "AI & Data",
  "Cons. Staples",
  "Healthcare",
  "Financials",
  "Tech HW & SW",
  "Industrials",
  "Cons. Discr.",
  "Energy & Oil",
  "Comm. & Ent.",
  "Utilities & RE"
)

coef_full <- coef(fit_full)
coef_df <- as.data.frame(t(coef_full))
colnames(coef_df) <- c("Intercept", "Mkt_RF", "SMB", "HML")
coef_df$group <- factor(rep(sector_names, each = 10), levels = sector_names)

# control: 10 stocks per group
table(coef_df$group)


coef_cols <- c("Intercept", "Mkt_RF", "SMB", "HML")
titles    <- c("Intercept", "Mkt-RF", "SMB", "HML")

old_par <- par(mfrow = c(2, 2), mar = c(4, 8, 3, 1), oma = c(0, 0, 2, 0))

for (i in seq_along(coef_cols)) {
  boxplot(
    plot_df[[coef_cols[i]]] ~ plot_df$group,
    horizontal = TRUE,
    las = 1,
    cex.axis = 0.8,
    main = titles[i],
    xlab = "Estimate",
    ylab = ""
  )
  abline(v = 0, lty = 2, col = "grey50")
}

mtext("Estimated Coefficients by Sector", outer = TRUE, cex = 1.2)
par(old_par)
