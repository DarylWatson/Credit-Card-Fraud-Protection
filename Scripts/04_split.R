# 04_split.R
# Stratified 60/20/20 training, validation and test split. Leaves train_set,
# valid_set and test_set. Use valid_set for decisions such as cutoffs and
# model choice. Score test_set once, at the end.

library(tidymodels)

if (!exists("fraud_rate")) source("01_load_clean.R")

set.seed(3220)

# Two stratified splits, so all three sets keep the 1.67% fraud rate:
# 60% for training, then the other 40% split evenly into validation and test.
# By default rsample skips any group under 10% of the data, which would skip
# fraud. pool = 0 forces the stratification; the warning it prints is expected.
first_split  <- initial_split(train, prop = 0.6, strata = fraud, pool = 0)
train_set    <- training(first_split)
second_split <- initial_split(testing(first_split), prop = 0.5, strata = fraud,
                              pool = 0)
valid_set    <- training(second_split)
test_set     <- testing(second_split)

# ---- Check the split ----

bind_rows(Training = train_set, Validation = valid_set, Test = test_set,
          .id = "set") |>
  group_by(set) |>
  summarize(rows = n(), fraud = sum(is_fraud),
            fraud_rate = round(100 * mean(is_fraud), 3))
# 419,975 training, 139,992 validation and 139,993 test rows, all 1.67% fraud.

# No row is in more than one set.
n_distinct(c(train_set$id, valid_set$id, test_set$id)) == nrow(train)