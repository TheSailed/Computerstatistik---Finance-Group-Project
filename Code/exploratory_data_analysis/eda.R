
# Packages 

packages <- c("zoo", "rrcov")
new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
if(length(new_packages)) {
  install.packages(new_packages)
}
library(zoo)
library(rrcov)  



# Load data

setwd("./Project_data")
load("Project_data.Rdata")

## Facorts ## ----

# Factor summary (annualized mean, annualized SD, min, max)

factor_cols <- c("Mkt-RF", "SMB", "HML")

train_data[factor_cols] |>
  sapply(\(x) c(
    mean_ann = mean(x) * 252,
    sd_ann   = sd(x) * sqrt(252),
    min      = min(x),
    max      = max(x)
  )) |>
  t() |>
  round(4) |>
  print()

# Factor correlations

train_data[factor_cols] |>
  cor() |>
  round(3) |>
  print()

# Average sector portfolio excesss returns and boxplot of returns by sector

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

sector_ret <- ticker_sectors$Sector |>
  unique() |>
  lapply(\(sec) {
    cols <- ticker_sectors$Ticker[ticker_sectors$Sector == sec]
    train_data[cols] |> rowMeans()
  }) |>
  setNames(sector_abbr[unique(ticker_sectors$Sector)])

sector_ret |>
  boxplot(
    las = 2,
    cex.axis = 0.85,
    col = "lightgray",
    main = "Daily Excess Returns by Sector (Train Set)",
    ylab = "Excess Return"
  )



# Deviation from normaility of individual fama french factors using
# mean and sample sd as true underlying parameter estiamtor

old_par <- par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))

factor_cols |>
  lapply(\(col) {
    x <- train_data[[col]]
    d <- density(x)
    grid_x <- seq(min(x), max(x), length.out = 300)
    norm_y <- dnorm(grid_x, mean = mean(x), sd = sd(x))
    
    plot(
      d,
      main = paste(col, "Density vs Normal"),
      xlab = "Daily",
      ylim = c(0, max(d$y, norm_y)),
      lwd = 2,
      col = "blue"
    )
    lines(grid_x, norm_y, col = "red", lwd = 2, lty = 2)
    grid()
    legend(
      "topright",
      legend = c("Empirical", "Normal"),
      col = c("blue", "red"),
      lty = c(1, 2),
      lwd = 2,
      bty = "n",
      cex = 0.85
    )
  }) |> invisible()

par(old_par)

## Relationships & Confounders ## ----

# Linear Relationships: Sector vs. FF-3 factor correlations
sector_mat <- ticker_sectors$Sector |>
  unique() |>
  sapply(\(sec) {
    cols <- ticker_sectors$Ticker[ticker_sectors$Sector == sec]
    train_data[cols] |> rowMeans()
  }) |>
  `colnames<-`(sector_abbr[unique(ticker_sectors$Sector)])

cbind(sector_mat, train_data[factor_cols]) |>
  cor() |>
  (\(m) m[colnames(sector_mat), factor_cols])() |>
  round(3) |>
  print()

# Rolling 63-day annualized market volatility (regimes)
roll_vol <- rollapply(
  train_data[["Mkt-RF"]],
  width = 63,
  FUN = sd,
  fill = NA,
  align = "right"
) * sqrt(252)

plot(
  train_data$Date,
  roll_vol,
  type = "l",
  col = "blue",
  lwd = 2,
  main = "Rolling 63 day Market Volatility",
  xlab = "Date",
  ylab = "Annualized SD"
)

##MCD Robust Mahalanobis QQ-Plot (100 Stocks on train data) ## ----

asset_cols  <- setdiff(names(train_data), c("Date", factor_cols))

R_mat <- train_data[asset_cols] |> as.matrix()

set.seed(67)
mcd_fit <- R_mat |> covMcd()

d2_robust <- mahalanobis(
  R_mat,
  center = mcd_fit$center,
  cov    = mcd_fit$cov
)

p <- ncol(R_mat)
n <- nrow(R_mat)

theo_q <- qchisq(ppoints(n), df = p)
emp_q  <- d2_robust |> sort()

plot(
  theo_q,
  emp_q,
  pch  = 16,
  cex  = 0.6,
  col  = "blue",
  xlab = expression(paste("Theoretical ", chi[100]^2, " Quantiles")),
  ylab = "Robust Squared Mahalanobis Distance (MCD)",
  main = "Multivariate Tail Check: 100 Stocks (Train)"
)
abline(0, 1, col = "red", lwd = 2, lty = 2)


## Uncertainty: Annualized Mean Excess Return (95% CI, Train) ## ----

sector_ci <- ticker_sectors$Sector |>
  unique() |>
  lapply(\(sec) {
    cols <- ticker_sectors$Ticker[ticker_sectors$Sector == sec]
    r    <- train_data[cols] |> rowMeans() * 252
    se   <- sd(r) / sqrt(length(r))
    data.frame(
      abbr  = sector_abbr[[sec]],
      mean  = mean(r),
      lower = mean(r) - 1.96 * se,
      upper = mean(r) + 1.96 * se,
      stringsAsFactors = FALSE
    )
  }) |>
  do.call(what = rbind)

ord <- order(sector_ci$mean)
ci  <- sector_ci[ord, ]
y   <- seq_len(nrow(ci))

old_par <- par(mar = c(5, 7, 3, 2))
plot(
  ci$mean,
  y,
  xlim = range(c(ci$lower, ci$upper, 0)),
  yaxt = "n",
  pch  = 16,
  col  = "steelblue",
  xlab = "Annualized Mean Excess Return",
  ylab = "",
  main = "Sector Excess Returns (95% CI)"
)
axis(2, at = y, labels = ci$abbr, las = 1, cex.axis = 0.9)
abline(v = 0, lty = 2, col = "gray50")
arrows(ci$lower, y, ci$upper, y, angle = 90, code = 3, length = 0.06, col = "steelblue", lwd = 1.5)
par(old_par)


