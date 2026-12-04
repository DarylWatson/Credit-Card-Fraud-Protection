# ==============================================================================
# 07_random_forest.R
# Short note: Sets up, tunes, fits, and evaluates the Random Forest model
# (ranger engine via tidymodels) for Credit Card Fraud Protection.
# Runs seamlessly inside the team repository OR completely standalone if only
# the raw training CSV file is present in the working directory.
# ==============================================================================

# 1. Install and load required packages automatically -------------------------
required_pkgs <- c("tidyverse", "tidymodels", "ranger")
missing_pkgs <- required_pkgs[!vapply(required_pkgs, requireNamespace, logical(1), quietly = TRUE)]

if (length(missing_pkgs) > 0) {
  message("Installing missing packages: ", paste(missing_pkgs, collapse = ", "))
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org")
}

suppressPackageStartupMessages({
  library(tidyverse)
  library(tidymodels)
  library(ranger)
})

tidymodels_prefer()

# 2. Load data and create/retrieve the seeded 80/20 stratified split -----------
# Helper to detect the binary fraud target column regardless of exact naming
detect_target_col <- function(df) {
  candidates <- c("is_fraud", "fraud", "Class", "class", "target", "fraud_flag")
  found <- intersect(candidates, names(df))
  if (length(found) > 0) return(found[1])
  stop("Could not automatically identify the fraud target column. Found columns: ",
       paste(names(df), collapse = ", "))
}

# Helper to standardize target into factor c("Legitimate", "Fraud") and apply
# all Section 2 & 3 cleaning/feature rules if starting from raw CSV
prepare_fraud_dataframe <- function(raw_df) {
  df <- as_tibble(raw_df)
  target_col <- detect_target_col(df)

  # Standardize target to factor with "Legitimate" (0) first, "Fraud" (1) second
  y_raw <- df[[target_col]]
  if (is.factor(y_raw) || is.character(y_raw)) {
    y_chr <- tolower(trimws(as.character(y_raw)))
    is_fraud_num <- ifelse(y_chr %in% c("1", "true", "t", "yes", "fraud"), 1L, 0L)
  } else {
    is_fraud_num <- ifelse(as.numeric(y_raw) == 1, 1L, 0L)
  }
  df$fraud_target <- factor(
    ifelse(is_fraud_num == 1L, "Fraud", "Legitimate"),
    levels = c("Legitimate", "Fraud")
  )

  # Remove raw target columns (and any plot-only label column) so they are not predictors
  drop_target_aliases <- setdiff(
    c(target_col, "is_fraud", "fraud", "Class", "class", "target", "fraud_label"),
    "fraud_target"
  )
  df <- df %>% select(-any_of(drop_target_aliases))

  # Drop transaction ID column if present
  df <- df %>% select(-any_of(c("id", "ID", "transaction_id", "TransactionID")))

  # Drop post-hoc leakage flag (Section 3: Predictors and features)
  df <- df %>% select(-any_of(c("is_ai_generated_scam_attempt")))

  # Convert any True/False text or logical risk flags to 0/1 numeric
  df <- df %>%
    mutate(across(where(is.logical), as.integer)) %>%
    mutate(across(where(is.character), function(col) {
      vals <- unique(na.omit(tolower(trimws(col))))
      if (length(vals) > 0 && all(vals %in% c("true", "false"))) {
        as.integer(tolower(trimws(col)) == "true")
      } else {
        col
      }
    }))

  # Create anomaly flags (atm_mismatch and over_balance) if not already created
  if (!"atm_mismatch" %in% names(df) && all(c("channel", "device_type") %in% names(df))) {
    ch <- tolower(trimws(as.character(df$channel)))
    dv <- tolower(trimws(as.character(df$device_type)))
    df$atm_mismatch <- as.integer(ch == "atm" & !grepl("atm", dv))
  }

  if (!"over_balance" %in% names(df) && all(c("amount", "balance") %in% names(df))) {
    df$over_balance <- as.integer(as.numeric(df$amount) > as.numeric(df$balance))
  }

  # Create log_amount and log_balance in place of raw money variables
  if (!"log_amount" %in% names(df) && "amount" %in% names(df)) {
    df$log_amount <- log1p(pmax(as.numeric(df$amount), 0))
  }
  if (!"log_balance" %in% names(df) && "balance" %in% names(df)) {
    df$log_balance <- log1p(pmax(as.numeric(df$balance), 0))
  }
  df <- df %>% select(-any_of(c("amount", "balance")))

  # Ensure day of week and hour of day stay as plain numbers
  for (time_col in c("day_of_week", "dayofweek", "hour_of_day", "hour")) {
    if (time_col %in% names(df)) {
      df[[time_col]] <- as.numeric(df[[time_col]])
    }
  }

  # Convert remaining character categorical columns to factors
  df <- df %>% mutate(across(where(is.character), as.factor))

  return(df)
}

# Check if earlier repo scripts exist; source them only if train/val aren't in memory
if (!exists("train_data") || !exists("val_data")) {
  if (file.exists("04_split.R")) {
    message("Sourcing 04_split.R from repository...")
    source("04_split.R")
  } else if (file.exists("01_load_clean.R")) {
    message("Sourcing 01_load_clean.R from repository...")
    source("01_load_clean.R")
  }
}

# Build train_data and val_data either from repo objects or standalone CSV
if (exists("train_data") && exists("val_data")) {
  message("Using existing train_data and val_data from workspace.")
  train_df <- prepare_fraud_dataframe(train_data)
  val_df   <- prepare_fraud_dataframe(val_data)
} else if (exists("train_set") && exists("val_set")) {
  message("Using existing train_set and val_set from workspace.")
  train_df <- prepare_fraud_dataframe(train_set)
  val_df   <- prepare_fraud_dataframe(val_set)
} else {
  # Standalone mode: locate the training CSV file automatically
  search_dirs <- c(".", "data", "raw_data", "../data")
  existing_dirs <- search_dirs[dir.exists(search_dirs)]
  csv_files <- unlist(lapply(existing_dirs, function(d) {
    list.files(d, pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE)
  }))
  # Exclude Kaggle unlabeled test files if both train and test CSVs are in folder
  train_candidates <- csv_files[!grepl("test|submission|sample", basename(csv_files), ignore.case = TRUE)]
  if (length(train_candidates) == 0) train_candidates <- csv_files

  if (length(train_candidates) == 0) {
    stop(
      "No training CSV file found. Place the dataset CSV in the working directory ",
      "or in a 'data/' subfolder and re-run 07_random_forest.R."
    )
  }

  # Pick the largest CSV file (the 98 MB labeled training dataset)
  csv_path <- train_candidates[which.max(file.info(train_candidates)$size)]
  message("Standalone mode: loading ", csv_path, " ...")

  raw_data <- read.csv(csv_path, stringsAsFactors = FALSE)
  clean_df <- prepare_fraud_dataframe(raw_data)
  rm(raw_data)
  gc(verbose = FALSE)

  # Reproducible 80/20 stratified split matching Section 3 (set.seed(3220))
  set.seed(3220)
  data_split <- initial_split(clean_df, prop = 0.80, strata = fraud_target)
  train_df   <- training(data_split)
  val_df     <- testing(data_split)
  rm(clean_df, data_split)
  gc(verbose = FALSE)
}

message(sprintf(
  "Dataset ready: %s training rows (%.2f%% fraud) | %s validation rows (%.2f%% fraud)",
  format(nrow(train_df), big.mark = ","),
  100 * mean(train_df$fraud_target == "Fraud"),
  format(nrow(val_df), big.mark = ","),
  100 * mean(val_df$fraud_target == "Fraud")
))

# 3. Preprocessing recipe (same 50 predictors as baseline, no scaling needed) ---
rf_recipe <- recipe(fraud_target ~ ., data = train_df) %>%
  step_dummy(all_nominal_predictors(), one_hot = FALSE) %>%
  step_zv(all_predictors())

# Verify predictor count on a lightweight prep check
n_predictors <- rf_recipe %>%
  prep(training = head(train_df, 5000)) %>%
  bake(new_data = NULL) %>%
  select(-fraud_target) %>%
  ncol()
message("Prepared predictor matrix columns: ", n_predictors)

# 4. Random Forest specification (ranger engine) and workflow ------------------
# Use available physical CPU cores inside ranger's C++ engine without duplicating RAM
n_threads <- max(1L, parallel::detectCores(logical = FALSE) - 1L)

rf_tune_spec <- rand_forest(
  mtry  = tune(),
  trees = 200L,
  min_n = tune()
) %>%
  set_engine(
    "ranger",
    num.threads = n_threads,
    seed        = 3220L,
    respect.unordered.factors = "order"
  ) %>%
  set_mode("classification")

rf_workflow <- workflow() %>%
  add_recipe(rf_recipe) %>%
  add_model(rf_tune_spec)

# 5. Cross-validation tuning inside training rows (optimizing ROC AUC) --------
set.seed(3220)
cv_folds <- vfold_cv(train_df, v = 3, strata = fraud_target)

# Grid centered around sqrt(p) (~7 for 50 predictors) and node sizes for ~560k rows
max_mtry <- max(2L, min(15L, n_predictors))
rf_grid <- expand_grid(
  mtry  = unique(pmin(max_mtry, c(5L, 7L, 10L))),
  min_n = c(10L, 25L)
)

message("Tuning Random Forest across ", nrow(rf_grid), " combinations with 3-fold CV...")
set.seed(3220)
tune_start <- proc.time()
rf_tune_res <- tune_grid(
  rf_workflow,
  resamples = cv_folds,
  grid      = rf_grid,
  metrics   = metric_set(roc_auc),
  control   = control_grid(
    save_pred     = FALSE,
    allow_par     = FALSE,   # ranger already parallelizes across n_threads in C++
    event_level   = "second",
    verbose       = TRUE
  )
)
tune_elapsed <- (proc.time() - tune_start)[["elapsed"]]

best_params <- select_best(rf_tune_res, metric = "roc_auc")
message(sprintf(
  "Best hyperparameters (tuned in %.1f sec): mtry = %d, min_n = %d",
  tune_elapsed, best_params$mtry, best_params$min_n
))

# 6. Final Random Forest fit on all training rows (timed) ----------------------
final_rf_spec <- rand_forest(
  mtry  = best_params$mtry,
  trees = 500L,
  min_n = best_params$min_n
) %>%
  set_engine(
    "ranger",
    num.threads = n_threads,
    seed        = 3220L,
    importance  = "impurity",
    respect.unordered.factors = "order"
  ) %>%
  set_mode("classification")

final_rf_workflow <- workflow() %>%
  add_recipe(rf_recipe) %>%
  add_model(final_rf_spec)

message("Fitting final Random Forest (500 trees) on all training rows...")
set.seed(3220)
fit_start <- proc.time()
final_rf_fit <- fit(final_rf_workflow, data = train_df)
fit_elapsed <- (proc.time() - fit_start)[["elapsed"]]
message(sprintf("Final Random Forest fit complete in %.2f seconds.", fit_elapsed))

# 7. Score ONCE on the held-out validation set and compute all project metrics -
val_preds <- predict(final_rf_fit, new_data = val_df, type = "prob") %>%
  bind_cols(val_df %>% select(fraud_target))

# Primary ranking metrics: ROC AUC and PR AUC (event_level = "second" -> Fraud)
roc_auc_val <- roc_auc(val_preds, truth = fraud_target, .pred_Fraud, event_level = "second")$.estimate
pr_auc_val  <- pr_auc(val_preds, truth = fraud_target, .pred_Fraud, event_level = "second")$.estimate

# Helper: Fraud caught (sensitivity / recall) at a fixed false-alarm rate (FPR)
fraud_caught_at_fpr <- function(df_preds, target_fpr) {
  legit_scores <- df_preds$.pred_Fraud[df_preds$fraud_target == "Legitimate"]
  fraud_scores <- df_preds$.pred_Fraud[df_preds$fraud_target == "Fraud"]
  # Cutoff where at most target_fpr of legitimate transactions are flagged
  cutoff <- as.numeric(quantile(legit_scores, probs = 1 - target_fpr, type = 1))
  mean(fraud_scores >= cutoff)
}

recall_at_1pct_fpr <- fraud_caught_at_fpr(val_preds, 0.01)
recall_at_5pct_fpr <- fraud_caught_at_fpr(val_preds, 0.05)

# Summary table matching Section 3 (Validation plan and metrics)
results_summary <- tibble(
  model                 = "Random Forest (ranger)",
  mtry                  = best_params$mtry,
  min_n                 = best_params$min_n,
  trees                 = 500L,
  roc_auc               = round(roc_auc_val, 5),
  pr_auc                = round(pr_auc_val, 5),
  fraud_caught_1pct_fpr = round(recall_at_1pct_fpr, 5),
  fraud_caught_5pct_fpr = round(recall_at_5pct_fpr, 5),
  fit_time_sec          = round(fit_elapsed, 2),
  tune_time_sec         = round(tune_elapsed, 2)
)

cat("\n==================== VALIDATION RESULTS ====================\n")
print(results_summary, width = Inf)
cat("============================================================\n\n")

# 8. Save metrics and validation predictions for team Results section ----------
if (!dir.exists("results")) dir.create("results", recursive = TRUE)
write.csv(results_summary, "results/07_random_forest_metrics.csv", row.names = FALSE)
saveRDS(
  list(
    metrics     = results_summary,
    best_params = best_params,
    predictions = val_preds
  ),
  file = "results/07_random_forest_results.rds"
)

message("Saved results to results/07_random_forest_metrics.csv and results/07_random_forest_results.rds")
