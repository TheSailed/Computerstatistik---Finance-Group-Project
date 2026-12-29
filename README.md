# Computerstatistik Finance Group Project

Group project comparing the CAPM and Fama-French 3-Factor models on daily stock excess returns using classical OLS and robust regression (M and MM estimators).

## Data Pipeline

- Packages: `quantmod`, `frenchdata`, `dplyr`
- Equities: 100 tickers across 10 sectors (AI & Data Infrastructure, Consumer Staples, Healthcare & Biotech, Financials & Banking, Technology Hardware & Software, Industrials & Aerospace, Consumer Discretionary, Energy & Oil, Communication Services & Entertainment, Utilities & Real Estate)
- Period: `2020-01-01` to `2026-10-30`
- Prices and returns: adjusted closing prices (`Ad(getSymbols(...))`), `na.omit`, simple daily returns
- Factors: `download_french_data("Fama/French 3 Factors [Daily]")`, scaled by `/ 100`, merged with returns by `Date`
- Excess returns: `RF` subtracted from each stock column, then `RF` removed
- Split: chronological 80/20 split into `train_data` and `test_data`
- Output: `Project_data/Project_data.RData` containing `data`, `train_data`, and `test_data`

## Modeling and Evaluation

- OLS baseline: CAPM and Fama-French 3-Factor models on `train_data`, compared with MANOVA
- Out-of-sample OLS: MSE on `test_data`
- Robust regression: M and MM estimators on `train_data`, compared via cross-validation (no MANOVA)
- Outliers: kept in the return series and handled through robust estimation rather than omission

## Repository Structure

```
Computerstatistik---Finance-Group-Project/
  .gitignore
  Computerstatistik---Finance-Group-Project.Rproj
  README.md
  Code/              (target folder for R scripts)
  Presentations/     (target folder for Presentations and support files)
  Project_data/      (target folder for data)
  Report/            (target folder for the Reports)
  datapitch_eda.R    (to be moved into Code/)
  model_analysis.R   (to be moved into Code/)
  robust_model.R     (to be moved into Code/)
```

