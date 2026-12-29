# ==============================================================================
# FOUNDATIONS OF DATA SCIENCE - FINAL PROJECT (SINGLE-SCRIPT PIPELINE)
# Predicting Spanish Day-Ahead Electricity Prices (BZN|ES, 2023-2026)
# ==============================================================================

# 0. HOUSEKEEPING & LIBRARIES --------------------------------------------------
# Data files (12 raw ENTSO-E CSVs) can be found at: [paste your link here]
# Place them inside a "data/" subfolder before running this script.
rm(list = ls())

# Set your working directory to the unzipped project folder containing "data/":
# setwd("YOUR/LOCAL/PATH/TO/UNZIPPED_FOLDER")

# Uncomment the line below ONLY the first time if packages are not installed:
# install.packages(c("tidyverse", "lubridate", "janitor", "glmnet", "ranger"))

library(tidyverse)
library(lubridate)
library(janitor)
library(glmnet)
library(ranger)

set.seed(42) # Reproducibility for splits and Random Forest

# 1. DATA INGESTION & MERGING (12 ENTSO-E CSVs -> 1 HOURLY TABLE) -------------
parse_mtu <- function(mtu_string) {
  start_str <- str_trim(str_split_fixed(mtu_string, " - ", 2)[, 1])
  dt <- parse_date_time(start_str, orders = c("dmy HM", "dmy HMS"), tz = "Europe/Madrid")
  floor_date(dt, unit = "hour")
}

df_prices <- list.files("data", pattern = "ENERGY_PRICES", full.names = TRUE) %>%
  map_dfr(~ read_csv(.x, col_types = cols(.default = "c"), show_col_types = FALSE)) %>%
  clean_names() %>%
  filter(area == "BZN|ES") %>%
  mutate(
    hour_ts = parse_mtu(mtu_cet_cest),
    price = as.numeric(day_ahead_price_eur_m_wh)
  ) %>%
  group_by(hour_ts) %>%
  summarise(price = mean(price, na.rm = TRUE), .groups = "drop")

df_load <- list.files("data", pattern = "TOTAL_LOAD", full.names = TRUE) %>%
  map_dfr(~ read_csv(.x, col_types = cols(.default = "c"), show_col_types = FALSE)) %>%
  clean_names() %>%
  filter(area == "BZN|ES") %>%
  mutate(
    hour_ts = parse_mtu(mtu_cet_cest),
    actual_load = as.numeric(actual_total_load_mw),
    forecast_load = as.numeric(day_ahead_total_load_forecast_mw)
  ) %>%
  group_by(hour_ts) %>%
  summarise(
    actual_load = mean(actual_load, na.rm = TRUE),
    forecast_load = mean(forecast_load, na.rm = TRUE),
    .groups = "drop"
  )

df_gen <- list.files("data", pattern = "AGGREGATED_GENERATION", full.names = TRUE) %>%
  map_dfr(~ read_csv(.x, col_types = cols(.default = "c"), show_col_types = FALSE)) %>%
  clean_names() %>%
  filter(area == "BZN|ES") %>%
  mutate(
    hour_ts = parse_mtu(mtu_cet_cest),
    gen_mw = as.numeric(generation_mw)
  ) %>%
  group_by(hour_ts, production_type) %>%
  summarise(gen_mw = mean(gen_mw, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = production_type, values_from = gen_mw) %>%
  clean_names()

df_raw <- df_prices %>%
  inner_join(df_load, by = "hour_ts") %>%
  inner_join(df_gen, by = "hour_ts") %>%
  filter(!is.na(price))

cat("Merged Dataset Dimensions (n x p):", dim(df_raw), "\n")
print(colSums(is.na(df_raw)))

# ==============================================================================
# 2. DATA CLEANING & FEATURE ENGINEERING (Rubric Sections 3 & 4)
# ==============================================================================
df_clean <- df_raw %>%
  # Drop sparse columns with >20% missing values (e.g., 'na' and 'energy_storage')
  select(where(~ mean(is.na(.x)) < 0.20)) %>%
  # Fill sporadic missing actual_load (49 rows) from forecast_load; drop if both NA
  mutate(actual_load = coalesce(actual_load, forecast_load)) %>%
  filter(!is.na(actual_load), !is.na(forecast_load)) %>%
  # Zero-impute sporadic missing values ONLY in generation columns (0 MW when offline)
  mutate(across(-c(hour_ts, price, actual_load, forecast_load), ~ replace_na(.x, 0))) %>%
  # Engineer 5 domain-informed features
  mutate(
    hour = factor(hour(hour_ts)),
    month = factor(month(hour_ts)),
    is_weekend = ifelse(wday(hour_ts) %in% c(1, 7), 1, 0),
    solar_tmp = if ("solar" %in% names(.)) solar else 0,
    wind_tmp  = if ("wind_onshore" %in% names(.)) wind_onshore else 0,
    residual_load = actual_load - (solar_tmp + wind_tmp),
    renewable_share = (solar_tmp + wind_tmp) / actual_load
  ) %>%
  select(-solar_tmp, -wind_tmp)

cat("Clean n:", nrow(df_clean), "\n")

# ==============================================================================
# 3. TRAIN / VALIDATION / TEST SPLIT (70% / 15% / 15%) & LEAK-FREE WINSORIZING
# ==============================================================================
n <- nrow(df_clean)
idx <- sample(seq_len(n))
train_idx <- idx[1:floor(0.70 * n)]
val_idx   <- idx[(floor(0.70 * n) + 1):floor(0.85 * n)]
test_idx  <- idx[(floor(0.85 * n) + 1):n]

# Compute winsorization bounds strictly on the TRAINING set to avoid data leakage
q_low  <- as.numeric(quantile(df_clean$price[train_idx], 0.01))
q_high <- as.numeric(quantile(df_clean$price[train_idx], 0.99))
cat(sprintf("Training Winsorization Cutoffs (1st / 99th pct): %.2f / %.2f EUR/MWh\n", q_low, q_high))

df_model <- df_clean %>%
  mutate(price_wins = pmin(pmax(price, q_low), q_high))

# Keep raw price aside for un-winsorized test evaluation
raw_price_test <- df_model$price[test_idx]

train_df <- df_model[train_idx, ] %>% select(-hour_ts, -price)
val_df   <- df_model[val_idx, ]   %>% select(-hour_ts, -price)
test_df  <- df_model[test_idx, ]  %>% select(-hour_ts, -price)

# Evaluation metric helper (RMSE, MAE, and R2)
eval_metrics <- function(actual, pred) {
  rmse <- sqrt(mean((actual - pred)^2))
  mae  <- mean(abs(actual - pred))
  r2   <- 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2)
  c(RMSE = round(rmse, 3), MAE = round(mae, 3), R2 = round(r2, 4))
}

# ==============================================================================
# 4. METHODOLOGY, HYPERPARAMETER TUNING & MODELING (Rubric Section 5)
# ==============================================================================

# --- Model 1: Baseline GLM (OLS Linear Regression) ---
mod_lm <- lm(price_wins ~ ., data = train_df)
pred_lm_train <- predict(mod_lm, newdata = train_df)
pred_lm_val   <- predict(mod_lm, newdata = val_df)
pred_lm_test  <- predict(mod_lm, newdata = test_df)

# --- Model 2: Penalized Regression (Ridge & LASSO via glmnet) ---
x_train <- model.matrix(price_wins ~ ., data = train_df)[, -1]
y_train <- train_df$price_wins
x_val   <- model.matrix(price_wins ~ ., data = val_df)[, -1]
y_val   <- val_df$price_wins
x_test  <- model.matrix(price_wins ~ ., data = test_df)[, -1]
y_test  <- test_df$price_wins

# Tune lambda strictly on the validation set (standardize = TRUE scales using train_df only)
ridge_fit <- glmnet(x_train, y_train, alpha = 0, standardize = TRUE)
val_preds_ridge <- predict(ridge_fit, newx = x_val)
best_lambda_ridge <- ridge_fit$lambda[which.min(colMeans((y_val - val_preds_ridge)^2))]
pred_ridge_train <- as.numeric(predict(ridge_fit, newx = x_train, s = best_lambda_ridge))
pred_ridge_val   <- as.numeric(predict(ridge_fit, newx = x_val,   s = best_lambda_ridge))
pred_ridge_test  <- as.numeric(predict(ridge_fit, newx = x_test,  s = best_lambda_ridge))

lasso_fit <- glmnet(x_train, y_train, alpha = 1, standardize = TRUE)
val_preds_lasso <- predict(lasso_fit, newx = x_val)
best_lambda_lasso <- lasso_fit$lambda[which.min(colMeans((y_val - val_preds_lasso)^2))]
pred_lasso_train <- as.numeric(predict(lasso_fit, newx = x_train, s = best_lambda_lasso))
pred_lasso_val   <- as.numeric(predict(lasso_fit, newx = x_val,   s = best_lambda_lasso))
pred_lasso_test  <- as.numeric(predict(lasso_fit, newx = x_test,  s = best_lambda_lasso))

cat(sprintf("Selected Lambda -> Ridge: %.4f | LASSO: %.4f\n", best_lambda_ridge, best_lambda_lasso))

# Inspect LASSO sparsity & original-scale coefficient signs/magnitudes
lasso_coefs <- as.matrix(coef(lasso_fit, s = best_lambda_lasso))[-1, 1]
n_zeroed <- sum(lasso_coefs == 0)
cat(sprintf("LASSO Zeroed Coefficients: %d of %d predictors\n", n_zeroed, length(lasso_coefs)))
print("=== TOP 10 LASSO COEFFICIENTS BY ABSOLUTE MAGNITUDE (ORIGINAL SCALE) ===")
print(round(lasso_coefs[order(abs(lasso_coefs), decreasing = TRUE)][1:10], 4))

# --- Model 3: Nonlinear Model (Random Forest tuned on Validation Set) ---
rf_grid <- expand.grid(mtry = c(6, 12, 18), min.node.size = c(5, 15))
rf_grid$val_rmse <- NA

for (i in seq_len(nrow(rf_grid))) {
  fit_tmp <- ranger(
    price_wins ~ .,
    data = train_df,
    num.trees = 200,
    mtry = rf_grid$mtry[i],
    min.node.size = rf_grid$min.node.size[i],
    seed = 42
  )
  preds_tmp <- predict(fit_tmp, data = val_df)$predictions
  rf_grid$val_rmse[i] <- sqrt(mean((y_val - preds_tmp)^2))
}

print("=== RANDOM FOREST VALIDATION TUNING GRID ===")
print(rf_grid)
best_rf_params <- rf_grid[which.min(rf_grid$val_rmse), ]

mod_rf <- ranger(
  price_wins ~ .,
  data = train_df,
  num.trees = 200,
  mtry = best_rf_params$mtry,
  min.node.size = best_rf_params$min.node.size,
  importance = "impurity",
  seed = 42
)
pred_rf_train <- predict(mod_rf, data = train_df)$predictions
pred_rf_val   <- predict(mod_rf, data = val_df)$predictions
pred_rf_test  <- predict(mod_rf, data = test_df)$predictions

# ==============================================================================
# 5. TRAIN / VALIDATION / TEST EVALUATION & VARIABLE IMPORTANCE
# ==============================================================================
perf_all <- rbind(
  "OLS - Train"           = eval_metrics(y_train, pred_lm_train),
  "OLS - Validation"      = eval_metrics(y_val,   pred_lm_val),
  "OLS - Test"            = eval_metrics(y_test,  pred_lm_test),
  "Ridge - Train"         = eval_metrics(y_train, pred_ridge_train),
  "Ridge - Validation"    = eval_metrics(y_val,   pred_ridge_val),
  "Ridge - Test"          = eval_metrics(y_test,  pred_ridge_test),
  "LASSO - Train"         = eval_metrics(y_train, pred_lasso_train),
  "LASSO - Validation"    = eval_metrics(y_val,   pred_lasso_val),
  "LASSO - Test"          = eval_metrics(y_test,  pred_lasso_test),
  "Random Forest - Train" = eval_metrics(y_train, pred_rf_train),
  "Random Forest - Val"   = eval_metrics(y_val,   pred_rf_val),
  "Random Forest - Test"  = eval_metrics(y_test,  pred_rf_test)
)

print("=== TRAIN / VALIDATION / TEST PERFORMANCE SUMMARY ===")
print(perf_all)

print("=== RANDOM FOREST TEST PERFORMANCE AGAINST RAW (UNWINSORIZED) PRICE ===")
print(eval_metrics(raw_price_test, pred_rf_test))

print("=== TOP 10 MOST IMPORTANT FEATURES (RANDOM FOREST) ===")
print(sort(mod_rf$variable.importance, decreasing = TRUE)[1:10])

# ==============================================================================
# 6. CHRONOLOGICAL SENSITIVITY CHECK (TRAIN 2023-2025 -> TEST 2026)
# ==============================================================================
train_chrono <- df_model %>% filter(year(hour_ts) < 2026)  %>% select(-hour_ts, -price)
test_chrono  <- df_model %>% filter(year(hour_ts) == 2026) %>% select(-hour_ts, -price)

# OLS on chronological split
lm_chrono <- lm(price_wins ~ ., data = train_chrono)
pred_lm_chrono <- predict(lm_chrono, newdata = test_chrono)

# Ridge & LASSO on chronological split (using selected validation lambdas)
x_train_chr <- model.matrix(price_wins ~ ., data = train_chrono)[, -1]
y_train_chr <- train_chrono$price_wins
x_test_chr  <- model.matrix(price_wins ~ ., data = test_chrono)[, -1]
y_test_chr  <- test_chrono$price_wins

ridge_chr <- glmnet(x_train_chr, y_train_chr, alpha = 0, standardize = TRUE)
pred_ridge_chrono <- as.numeric(predict(ridge_chr, newx = x_test_chr, s = best_lambda_ridge))

lasso_chr <- glmnet(x_train_chr, y_train_chr, alpha = 1, standardize = TRUE)
pred_lasso_chrono <- as.numeric(predict(lasso_chr, newx = x_test_chr, s = best_lambda_lasso))

# Random Forest on chronological split
rf_chrono <- ranger(
  price_wins ~ .,
  data = train_chrono,
  num.trees = 200,
  mtry = best_rf_params$mtry,
  min.node.size = best_rf_params$min.node.size,
  seed = 42
)
pred_rf_chrono <- predict(rf_chrono, data = test_chrono)$predictions

chrono_results <- rbind(
  "OLS - 2026 Holdout"           = eval_metrics(y_test_chr, pred_lm_chrono),
  "Ridge - 2026 Holdout"         = eval_metrics(y_test_chr, pred_ridge_chrono),
  "LASSO - 2026 Holdout"         = eval_metrics(y_test_chr, pred_lasso_chrono),
  "Random Forest - 2026 Holdout" = eval_metrics(y_test_chr, pred_rf_chrono)
)

print("=== CHRONOLOGICAL SENSITIVITY CHECK (TRAIN 2023-2025 -> TEST 2026) ===")
print(chrono_results)

# ==============================================================================
# 7. REPRODUCIBLE TABLE 1 STATS & CLEAN REPORT FIGURES (NO BAKED-IN TITLES)
# ==============================================================================
dir.create("figures", showWarnings = FALSE)

# Full Table 1 Summary Statistics (Mean, SD, Median, IQR for all 5 key variables)
table1_stats <- tibble(
  Variable = c("price_wins", "actual_load", "residual_load", "fossil_gas", "renewable_share_pct"),
  Mean   = c(mean(df_model$price_wins), mean(df_model$actual_load), mean(df_model$residual_load),
             mean(df_model$fossil_gas), mean(df_model$renewable_share * 100)),
  SD     = c(sd(df_model$price_wins), sd(df_model$actual_load), sd(df_model$residual_load),
             sd(df_model$fossil_gas), sd(df_model$renewable_share * 100)),
  Median = c(median(df_model$price_wins), median(df_model$actual_load), median(df_model$residual_load),
             median(df_model$fossil_gas), median(df_model$renewable_share * 100)),
  IQR    = c(IQR(df_model$price_wins), IQR(df_model$actual_load), IQR(df_model$residual_load),
             IQR(df_model$fossil_gas), IQR(df_model$renewable_share * 100))
) %>%
  mutate(across(where(is.numeric), ~ round(.x, 2)))

print("=== TABLE 1: SUMMARY STATISTICS (n = 34,148) ===")
print(as.data.frame(table1_stats))

# Figure 1A: Distribution of Target Variable (No main title; LaTeX provides caption)
p1 <- ggplot(df_model, aes(x = price_wins)) +
  geom_histogram(bins = 50, fill = "#1f4e78", color = "white", alpha = 0.9) +
  geom_vline(aes(xintercept = mean(price_wins)), color = "#d9534f", linetype = "dashed", linewidth = 1) +
  labs(
    subtitle = sprintf("Winsorized at 1st/99th pct | Dashed line = Mean (%.2f EUR/MWh)", mean(df_model$price_wins)),
    x = "Day-Ahead Electricity Price (EUR/MWh)",
    y = "Number of Hours"
  ) +
  theme_minimal(base_size = 12)
ggsave("figures/fig1_price_distribution.png", p1, width = 7.5, height = 4.5, dpi = 300)

# Figure 1B: Merit-Order Nonlinearity (Price vs. Residual Load)
set.seed(42)
p2 <- df_model %>%
  slice_sample(n = 4000) %>%
  ggplot(aes(x = residual_load / 1000, y = price_wins, color = fossil_gas / 1000)) +
  geom_point(alpha = 0.45, size = 1.3) +
  geom_smooth(method = "gam", color = "#d9534f", se = FALSE, linewidth = 1.1) +
  scale_color_viridis_c(name = "Gas Gen (GW)") +
  labs(
    subtitle = "Residual Load = Actual Load − (Solar + Wind Onshore) | 4,000-hour sample",
    x = "Residual Load (GW)",
    y = "Day-Ahead Price (EUR/MWh)"
  ) +
  theme_minimal(base_size = 12)
ggsave("figures/fig2_merit_order_curve.png", p2, width = 7.5, height = 4.5, dpi = 300)

# Figure 2A & 2B: Random Forest Test Set Diagnostics (Dynamic metrics in subtitle)
rf_test_metrics <- eval_metrics(y_test, pred_rf_test)
test_diag <- tibble(
  Actual = y_test,
  Predicted = pred_rf_test,
  Residual = y_test - pred_rf_test
)

p3a <- ggplot(test_diag, aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.25, color = "#1f4e78", size = 1) +
  geom_abline(slope = 1, intercept = 0, color = "#d9534f", linetype = "dashed", linewidth = 1) +
  labs(
    subtitle = sprintf("Out-of-sample R² = %.3f | RMSE = %.2f EUR/MWh", rf_test_metrics["R2"], rf_test_metrics["RMSE"]),
    x = "Actual Price (EUR/MWh)",
    y = "Predicted Price (EUR/MWh)"
  ) +
  theme_minimal(base_size = 12)

p3b <- ggplot(test_diag, aes(x = Predicted, y = Residual)) +
  geom_point(alpha = 0.25, color = "#2e7d32", size = 1) +
  geom_hline(yintercept = 0, color = "#d9534f", linetype = "dashed", linewidth = 1) +
  labs(
    subtitle = "Residuals (Actual − Predicted) across predicted price levels",
    x = "Predicted Price (EUR/MWh)",
    y = "Residual (EUR/MWh)"
  ) +
  theme_minimal(base_size = 12)

ggsave("figures/fig3a_pred_vs_actual.png", p3a, width = 7, height = 4.5, dpi = 300)
ggsave("figures/fig3b_residuals.png", p3b, width = 7, height = 4.5, dpi = 300)

# Figure 3: Top 10 Variable Importance (Clean margins, no clipped title)
imp_df <- tibble(
  Feature = names(mod_rf$variable.importance),
  Importance = as.numeric(mod_rf$variable.importance)
) %>%
  arrange(desc(Importance)) %>%
  slice(1:10)

p4 <- ggplot(imp_df, aes(x = reorder(Feature, Importance), y = Importance)) +
  geom_col(fill = "#1f4e78", width = 0.7) +
  coord_flip() +
  labs(
    subtitle = "Total decrease in node impurity (sum of squared errors)",
    x = NULL,
    y = "Importance Score"
  ) +
  theme_minimal(base_size = 12)
ggsave("figures/fig4_variable_importance.png", p4, width = 7.5, height = 4.2, dpi = 300)

cat("All figures and diagnostic tables generated successfully!\n")
