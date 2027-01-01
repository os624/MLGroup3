library(dplyr)
library(pROC)     # for AUC / ROC (optional if you use another metric)
library(ranger)   # fast baseline RF; swap for your actual model/preds

# -------------------------------------------------------------------------
# 1. Define slices (assuming `learning_set_complete` and `flags` exist)
# -------------------------------------------------------------------------
job_cols <- c(
  "employment_type", "job_department", "salary", "economic_sector",
  "job_description", "contract_type", "job_category", "working_conditions",
  "employer_type", "working_hours", "employee_count"
)

salaried_no_contract_id <- flags %>%
  filter(salaried_no_contract) %>%
  pull(person_id) %>%
  unique()

df_eval <- learning_set_complete %>%
  mutate(
    # Binary target (adjust mapping if target is already 0/1 or factor)
    y = case_when(
      is.numeric(target) ~ as.numeric(target),
      as.character(target) %in% c("V", "1", "TRUE", "yes") ~ 1,
      TRUE ~ 0
    ),
    is_flagged = person_id %in% salaried_no_contract_id,
    n_job_na = rowSums(across(all_of(job_cols), is.na)),
    slice = case_when(
      is_flagged ~ "salaried_no_contract",
      n_job_na == 0 ~ "complete_job_rows",
      TRUE ~ "other_partial_na"
    )
  )

# -------------------------------------------------------------------------
# 2. Target rates & missingness summary by slice
# -------------------------------------------------------------------------
slice_rates <- df_eval %>%
  group_by(slice) %>%
  summarise(
    n = n(),
    n_persons = n_distinct(person_id),
    target_rate = mean(y, na.rm = TRUE),
    mean_job_na = mean(n_job_na),
    pct_contract_na = mean(is.na(contract_type)),
    .groups = "drop"
  )

print(slice_rates)

# -------------------------------------------------------------------------
# 3. Evaluate model predictions on a held-out validation/test set
#    Replace `test_df` and `pred_prob` with your actual split & model output.
# -------------------------------------------------------------------------
# Example placeholder: attach your out-of-fold / test probabilities `pred_prob`
# test_df <- df_eval %>% filter(split == "test") %>% mutate(pred_prob = ...)

eval_by_slice <- function(data, prob_col = "pred_prob", threshold = 0.5) {
  data %>%
    filter(slice %in% c("salaried_no_contract", "complete_job_rows")) %>%
    group_by(slice) %>%
    summarise(
      n = n(),
      target_rate = mean(y),
      mean_pred = mean(.data[[prob_col]]),
      calib_gap = mean(.data[[prob_col]]) - mean(y),
      brier = mean((.data[[prob_col]] - y)^2),
      accuracy = mean((.data[[prob_col]] >= threshold) == y),
      auc = if (n_distinct(y) == 2) {
        as.numeric(pROC::auc(pROC::roc(y, .data[[prob_col]], quiet = TRUE)))
      } else {
        NA_real_
      },
      .groups = "drop"
    )
}

# -------------------------------------------------------------------------
# 4. Leakage smoke test: can a model predict `is_flagged` from features?
#    - Test A: WITH job/contract features (expected high AUC if flag is mechanical)
#    - Test B: WITHOUT job/contract features (AUC >> 0.50 signals cohort/sampling bias)
# -------------------------------------------------------------------------
leak_df <- df_eval %>%
  mutate(flag_y = as.factor(as.integer(is_flagged)))

demo_geo_cols <- c(
  "age", "sex", "household_type", "is_student", "activity_type",
  "occupation_42", "highest_diploma", "city_population",
  "latitude", "longitude", "X", "Y"
)

prep_rf_data <- function(d, cols) {
  d %>%
    select(flag_y, all_of(cols)) %>%
    mutate(across(where(is.character), ~ tidyr::replace_na(., "MISSING"))) %>%
    mutate(across(where(is.logical), as.integer))
}

set.seed(42)
idx <- sample.int(nrow(leak_df), size = floor(0.7 * nrow(leak_df)))

# Test A: all available features (incl. job_cols)
rf_all <- ranger(
  flag_y ~ .,
  data = prep_rf_data(leak_df[idx, ], c(demo_geo_cols, job_cols)),
  probability = TRUE,
  num.trees = 300,
  seed = 42
)
prob_all <- predict(rf_all, data = prep_rf_data(leak_df[-idx, ], c(demo_geo_cols, job_cols)))$predictions[, "1"]
auc_all <- as.numeric(pROC::auc(pROC::roc(leak_df$is_flagged[-idx], prob_all, quiet = TRUE)))

# Test B: demographics + geography only (no job/contract columns)
rf_demo <- ranger(
  flag_y ~ .,
  data = prep_rf_data(leak_df[idx, ], demo_geo_cols),
  probability = TRUE,
  num.trees = 300,
  seed = 42
)
prob_demo <- predict(rf_demo, data = prep_rf_data(leak_df[-idx, ], demo_geo_cols))$predictions[, "1"]
auc_demo <- as.numeric(pROC::auc(pROC::roc(leak_df$is_flagged[-idx], prob_demo, quiet = TRUE)))

cat(sprintf("Flag predictability AUC (with job cols):    %.3f\n", auc_all))
cat(sprintf("Flag predictability AUC (demo/geo only):   %.3f\n", auc_demo))

# -------------------------------------------------------------------------
# 5. Optional: ablation on `target` (with vs. without NA indicators)
#    Run your actual training/CV loop twice:
#      (a) baseline features + `contract_is_na` / `job_na_count`
#      (b) baseline features ONLY (no missingness indicators)
#    Compare `eval_by_slice(test_a)` vs `eval_by_slice(test_b)` and also
#    check macro-slice accuracy so large slices don't hide slice collapse.
# -------------------------------------------------------------------------

library(dplyr)
library(ranger)

rf_demo_imp <- ranger(
  flag_y ~ .,
  data = prep_rf_data(leak_df[idx, ], demo_geo_cols),
  probability = TRUE,
  importance = "permutation",
  num.trees = 500,
  seed = 42
)

sort(rf_demo_imp$variable.importance, decreasing = TRUE)

# Check if geography alone already explains most of the 0.915
leak_df %>%
  group_by(department_adm) %>%
  summarise(
    n = n(),
    flag_rate = mean(is_flagged),
    target_rate = mean(y, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(flag_rate)) %>%
  head(15)

library(dplyr)

leak_df %>%
  group_by(activity_type, occupation_42) %>%
  summarise(
    n = n(),
    flag_rate = mean(is_flagged),
    mean_age = mean(age, na.rm = TRUE),
    target_rate = mean(y, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(n >= 30) %>%
  arrange(desc(flag_rate)) %>%
  head(15)