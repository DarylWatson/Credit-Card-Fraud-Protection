# 06_baselines.R
# Constant baseline and logistic regression baseline, scored on the
# validation set. Takes about 1 minute.

library(tidymodels)

if (!exists("valid_set")) source("04_split.R")

# Fraud is the second level of `fraud`.
baseline_metrics <- metric_set(roc_auc, pr_auc)

# Share of fraud caught when a given share of legitimate rows is flagged.
caught_at <- function(results, fpr) {
  roc <- roc_curve(results, truth = fraud, .pred_Fraud, event_level = "second")
  max(roc$sensitivity[1 - roc$specificity <= fpr])
}

# ---- Constant baseline ----

# Every row gets the training fraud rate, so nothing can be ranked.
fraud_rate <- mean(train_set$is_fraud)
fraud_rate   # about 0.0167

const_results <- valid_set |>
  mutate(.pred_Fraud = fraud_rate)

roc_auc(const_results, truth = fraud, .pred_Fraud, event_level = "second")
# 0.500

# pr_auc() joins tied scores with a straight line and gives about 0.508.
# Average precision gives the no-skill PR AUC, the fraud rate.
average_precision(const_results, truth = fraud, .pred_Fraud,
                  event_level = "second")
# 0.017

# With every score tied, flagging 1% or 5% of rows at random catches 1% or 5%
# of fraud, so those are its fraud-caught values.

# ---- Logistic regression ----

# Same 50 predictors as the other models, so the AI scam flag is dropped.
# Log money columns replace the raw ones. No tuning and no downsampling.
lr_recipe <- recipe(fraud ~ ., data = train_set) |>
  step_rm(id, is_fraud, amount_usd, account_balance_usd,
          is_ai_generated_scam_attempt) |>
  step_dummy(all_nominal_predictors())

lr_workflow <- workflow() |>
  add_recipe(lr_recipe) |>
  add_model(logistic_reg() |> set_engine("glm"))

lr_time <- system.time(
  lr_fit <- fit(lr_workflow, data = train_set)
)
lr_time["elapsed"]   # under a minute

# ---- Validation scores ----

lr_results <- augment(lr_fit, valid_set)

baseline_metrics(lr_results, truth = fraud, .pred_Fraud,
                 event_level = "second")
# ROC AUC 0.944, PR AUC 0.488

c(at_1pct = caught_at(lr_results, 0.01), at_5pct = caught_at(lr_results, 0.05))
# 50.4% of fraud caught at 1% false alarms, 73.2% at 5%

# ---- Top predictors ----

# Largest coefficients. exp(estimate) is the odds ratio for a one-unit change.
lr_fit |>
  extract_fit_parsnip() |>
  tidy() |>
  filter(term != "(Intercept)") |>
  mutate(odds_ratio = exp(estimate)) |>
  arrange(desc(abs(estimate))) |>
  slice_head(n = 10)
# billing_shipping_mismatch, cvv_retry_count and ip_country_mismatch lead
