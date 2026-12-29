# Predicting Hourly Day-Ahead Electricity Prices in Spain (2023–2026)

A supervised learning pipeline in R modeling hourly day-ahead electricity spot prices (`BZN|ES`, EUR/MWh) from ENTSO-E grid fundamentals to illustrate merit-order pricing and inform day-ahead industrial flexibility analysis.

## Key Results
* **Dataset:** 34,148 hourly observations (January 2023 – November 2026) merged from ENTSO-E Prices, Total Load, and Aggregated Generation datasets.
* **Best Model (Random Forest):** Achieved **Test RMSE = 12.64 EUR/MWh**, **MAE = 8.82 EUR/MWh**, and **$R^2 = 0.946$** — reducing RMSE by **53.2%** compared to OLS (27.00 EUR/MWh), Ridge (27.21 EUR/MWh), and LASSO (26.99 EUR/MWh).
* **Key Drivers:** `fossil_gas`, `residual_load` (`Actual Load - Solar - Wind Onshore`), run-of-river hydro, and `renewable_share` (note: `fossil_gas` is realized auction output determined simultaneously with price, so its importance reflects equilibrium association rather than an ex-ante causal driver).
* **Chronological Check (Train 2023–2025 → Test 2026):** OLS (RMSE = 51.14) outperformed Random Forest (RMSE = 55.50) out-of-period, likely reflecting structural shifts in natural gas/ETS carbon prices and tree extrapolation limits.

## Files
* `electricity_price_project.R` — Standalone end-to-end R script (ingestion, cleaning, feature engineering, 70/15/15 split, leak-free winsorizing, modeling, evaluation, and plotting).
* `report.pdf` — Final 4-page written project report.
* `figures/` — Pre-generated plots embedded in the report.

## How to Run
1. Install required R packages:
2. **Note on Data Files:** The raw ENTSO-E CSV files are not included in this repository due to file size. You can download them from [ENTSO-E Transparency Platform](https://transparency.entsoe.eu/) (or paste your Drive/Dropbox link here) and place them inside a `data/` subfolder.
   ```r
   install.packages(c("tidyverse", "lubridate", "janitor", "glmnet", "ranger"))
