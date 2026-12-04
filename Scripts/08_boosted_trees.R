# 08_boosted_trees.R
# Boosted trees (XGBoost): recipe, model, tuning on the validation set, final
# fit and test-set scores. Needs xgboost, and 04_split.R's train_set,
# valid_set and test_set. On 2 processor cores, tuning took about [TBD]
# minutes and the final fit about [TBD] minutes.

library(tidymodels)

if (!exists("test_set")) source("04_split.R")

# ---- Recipe ----

# Same 50 predictors as the other models: no id, label, AI-scam flag (it may
# only be known after the fact) or raw money columns. Trees ignore scale, so
# nothing is normalized.
boost_recipe <- recipe(fraud ~ ., data = train_set) |>
  step_rm(id, is_fraud, is_ai_generated_scam_attempt,
          amount_usd, account_balance_usd) |>
  step_dummy(all_nominal_predictors())

# ---- Model ----

# tidymodels runs xgboost on one core unless told otherwise. "hist" bins each
# predictor before searching for splits, which is faster on large data (newer
# xgboost versions use it by default).
boost_spec <- boost_tree(trees = tune(), tree_depth = tune(),
                         learn_rate = tune()) |>
  set_engine("xgboost", nthread = parallel::detectCores(),
             tree_method = "hist") |>
  set_mode("classification")

boost_workflow <- workflow() |>
  add_recipe(boost_recipe) |>
  add_model(boost_spec)

boost_workflow

# ---- Tuning ----

# Each combination is fit on train_set ([TBD] rows) and scored on valid_set
# ([TBD] rows); test_set is kept out of tuning. make_splits() and
# manual_rset() put that pair in the form tune_grid() expects.
valid_rset <- manual_rset(list(make_splits(train_set, assessment = valid_set)),
                          ids = "validation")

# For each depth and rate, tune_grid() fits only the 1,000-tree model and
# scores 250 and 500 trees from its first trees: 4 fits, not 12.
boost_grid <- expand_grid(trees = c(250, 500, 1000),
                          tree_depth = c(3, 6),
                          learn_rate = c(0.05, 0.1))

tune_time <- system.time(
  boost_tuned <- tune_grid(boost_workflow, resamples = valid_rset,
                           grid = boost_grid, metrics = metric_set(roc_auc))
)[["elapsed"]]

show_best(boost_tuned, metric = "roc_auc", n = 12)
# Best: [TBD after rerun]

# ---- Final fit ----

# The chosen settings are refit on training and validation rows together
# ([TBD] rows) at the true 1.67% fraud rate, so the predicted probabilities
# need no correction.
boost_final <- finalize_workflow(boost_workflow,
                                 select_best(boost_tuned, metric = "roc_auc"))

fit_time <- system.time(
  boost_fit <- fit(boost_final, data = bind_rows(train_set, valid_set))
)[["elapsed"]]

# ---- Test-set scores ----

boost_scores <- bind_cols(select(test_set, fraud),
                          predict(boost_fit, test_set, type = "prob"))

# Share of fraud caught when the cutoff flags a set share of legitimate rows.
fraud_caught_at <- function(scores, truth, false_alarm_rate) {
  cutoff <- quantile(scores[truth == "Legitimate"], 1 - false_alarm_rate,
                     type = 1)
  mean(scores[truth == "Fraud"] > cutoff)
}

# Fraud is the second level of `fraud`, hence event_level = "second".
boost_results <- data.frame(
  metric = c("ROC AUC", "PR AUC", "Fraud caught, 1% false alarms",
             "Fraud caught, 5% false alarms", "Tuning minutes",
             "Final fit minutes"),
  value  = round(c(
    roc_auc(boost_scores, fraud, .pred_Fraud, event_level = "second")$.estimate,
    pr_auc(boost_scores, fraud, .pred_Fraud, event_level = "second")$.estimate,
    fraud_caught_at(boost_scores$.pred_Fraud, boost_scores$fraud, 0.01),
    fraud_caught_at(boost_scores$.pred_Fraud, boost_scores$fraud, 0.05),
    tune_time / 60, fit_time / 60), 3)
)

boost_results
# [TBD after rerun]

# ---- Predictor importance ----

# Gain: each predictor's share of the improvement from all splits.
xgboost::xgb.importance(model = extract_fit_engine(boost_fit)) |>
  as.data.frame() |>
  select(Feature, Gain) |>
  head(10)
# Top: [TBD after rerun]
