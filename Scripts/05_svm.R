# 05_svm.R
# RBF SVM: training sample, recipe, tuning, final fit and validation scores.
# Needs kernlab. Takes about 10 minutes.

library(tidymodels)

if (!exists("valid_set")) source("04_split.R")

# ---- Training sample ----

# Training time grows with roughly the square of the rows, so keep all fraud
# rows plus 4 legitimate rows per fraud row (20% fraud).
set.seed(3220)
fraud_part <- train_set |> filter(is_fraud == 1)
legit_part <- train_set |>
  filter(is_fraud == 0) |>
  slice_sample(n = 4 * nrow(fraud_part))
svm_sample <- bind_rows(fraud_part, legit_part)

count(svm_sample, fraud)   # 37,400 legitimate, 9,350 fraud

# ---- Recipe ----

# Same 50 predictors as the other models, so the AI scam flag is dropped.
# Log money columns replace the raw ones; the SVM needs scaled predictors.
svm_recipe <- recipe(fraud ~ ., data = svm_sample) |>
  step_rm(id, is_fraud, amount_usd, account_balance_usd,
          is_ai_generated_scam_attempt) |>
  step_dummy(all_nominal_predictors()) |>
  step_normalize(all_numeric_predictors())

# ---- Model ----

svm_spec <- svm_rbf(cost = tune(), rbf_sigma = tune()) |>
  set_engine("kernlab") |>
  set_mode("classification")

svm_workflow <- workflow() |>
  add_recipe(svm_recipe) |>
  add_model(svm_spec)

# ---- Tuning ----

# 3-fold CV on 10,000 sample rows. valid_set stays out of it.
set.seed(3220)
tune_folds <- svm_sample |>
  slice_sample(n = 10000) |>
  vfold_cv(v = 3, strata = fraud)

svm_grid <- expand_grid(cost = c(0.1, 1, 10),
                        rbf_sigma = c(0.001, 0.005, 0.02, 0.08))

svm_tuning <- tune_grid(svm_workflow, resamples = tune_folds, grid = svm_grid,
                        metrics = metric_set(roc_auc))

show_best(svm_tuning, metric = "roc_auc", n = 12)
# Best: cost 10, rbf_sigma 0.001 (0.937). The top three are within about one
# standard error. Large rbf_sigma values overfit (about 0.88 to 0.89).

# ---- Final fit ----

svm_best <- select_best(svm_tuning, metric = "roc_auc")

svm_time <- system.time(
  svm_fit <- svm_workflow |>
    finalize_workflow(svm_best) |>
    fit(data = svm_sample)
)
svm_time["elapsed"]   # about 2 minutes

# ---- Validation scores ----

# valid_set is scored once. Fraud is the second level of `fraud`.
svm_results <- augment(svm_fit, valid_set)

metric_set(roc_auc, pr_auc)(svm_results, truth = fraud, .pred_Fraud,
                            event_level = "second")
# ROC AUC 0.944, PR AUC 0.488

# Share of fraud caught when 1% and 5% of legitimate rows are flagged.
svm_roc <- roc_curve(svm_results, truth = fraud, .pred_Fraud,
                     event_level = "second")
caught_at <- function(fpr) max(svm_roc$sensitivity[1 - svm_roc$specificity <= fpr])
c(at_1pct = caught_at(0.01), at_5pct = caught_at(0.05))
# 49.9% of fraud caught at 1% false alarms, 72.9% at 5%