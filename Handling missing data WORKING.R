###########################################
## Comparing missing-data techniques     ##
## (learning set only)                   ##
###########################################
# install.packages(c("dplyr","stringr","zoo","recipes","ipred","ranger","xgboost"))

library(dplyr)
library(stringr)
library(zoo)
library(recipes)
library(ipred)
library(ranger)
library(xgboost)

## Runtime controls -------------------------------------------------------
FAST_MODE         <- TRUE          # Set FALSE for full benchmark
RUN_BAGGED_IN_A   <- FALSE         # TRUE = include bagged_trees in TEST A (slow)
RUN_BAGGED_IN_CV  <- FALSE         # TRUE = include bagged_trees in TEST B (very slow)
MAX_COLS_BENCH    <- if (FAST_MODE) 10L  else Inf
CV_FOLDS          <- if (FAST_MODE) 3L   else 5L
RF_TREES          <- if (FAST_MODE) 100L else 300L
BAG_TREES         <- if (FAST_MODE) 5L   else 25L
XGB_MAX_ROUNDS    <- if (FAST_MODE) 400L else 2000L
N_THREADS         <- max(1L, parallel::detectCores() - 1L)

###########################
## PART 3 : MISSING DATA ##   (learning set only)
###########################

## 0. Column groups -------------------------------------------------------
id_cols    <- c("person_id", "insee_code")
target_col <- "target"

club_cols <- c("club", "category", "federation_name", "category_name")

# employee_count and employee_count_retired contain bracket codes ("tr_0".."tr_6"),
# so treat them as categorical rather than numeric.
active_num <- c("salary", "working_hours")
active_cat <- c(
  "job_description", "occupation_42", "employment_type", "economic_sector",
  "contract_type", "job_category", "working_conditions", "employer_type",
  "job_department", "job_region", "N2", "N1", "employee_count"
)

retired_num <- c("retirement_age", "working_hours_retired", "retirement_pay")
retired_cat <- c(
  "job_description_retired", "former_occupation_42", "former_employment_type",
  "economic_sector_retired", "contract_type_retired", "job_category_retired",
  "working_conditions_retired", "employer_type_retired",
  "former_department_retired", "former_region_retired",
  "job_department_retired", "job_region_retired", "N2_retired", "N1_retired",
  "employee_count_retired"
)

other_num <- c("age", "city_population", "latitude", "longitude", "X", "Y")
all_num   <- c(active_num, retired_num, other_num)

## 1. Turn blanks and NA codes into real NA -------------------------------
na_codes <- c("", "NA", "N/A", "NC", "NON CONCERNÉ")

df <- train_clean  %>%
  filter(!is.na(.data[[target_col]])) %>%
  mutate(across(
    where(~ is.character(.x) || is.factor(.x)) & !all_of(c(id_cols, target_col)),
    ~ {
      x <- str_squish(as.character(.x))
      replace(x, toupper(x) %in% na_codes, NA_character_)
    }
  ))

## 2. Convert numeric columns, without losing values silently -------------
to_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(str_replace(x, ",", ".")))
}

present_num <- intersect(all_num, names(df))
bad <- lapply(df[present_num], function(x) unique(x[!is.na(x) & is.na(to_num(x))]))
bad <- bad[lengths(bad) > 0]
if (length(bad) > 0) {
  print(lapply(bad, head, 10))
  stop("Non-numeric values found above: recode them, or treat the column as categorical.")
}
df <- df %>% mutate(across(all_of(present_num), to_num))

## 3. Audit before imputation ---------------------------------------------
missing_summary <- tibble(
  column = names(df),
  n_na   = colSums(is.na(df)),
  pct_na = round(100 * colMeans(is.na(df)), 2)
) %>%
  arrange(desc(pct_na))

print(as.data.frame(missing_summary), row.names = FALSE)

## 4. Who is concerned by each block? -------------------------------------
has_any <- function(data, cols) {
  present <- intersect(cols, names(data))
  if (length(present) == 0) return(rep(FALSE, nrow(data)))
  rowSums(!is.na(data[present])) > 0
}

is_active  <- has_any(df, c(active_num, active_cat))
is_retired <- has_any(df, c(retired_num, retired_cat))
has_club   <- has_any(df, club_cols)

print(count(tibble(activity_type = df$activity_type, is_active, is_retired),
            activity_type, is_active, is_retired))

## 5. Flag abnormal missingness (no row is removed) -----------------------
emp_type_vec  <- if ("employment_type" %in% names(df)) df$employment_type else rep(NA_character_, nrow(df))
contract_vec  <- if ("contract_type" %in% names(df)) df$contract_type else rep(NA_character_, nrow(df))
ret_age_vec   <- if ("retirement_age" %in% names(df)) df$retirement_age else rep(NA_real_, nrow(df))
ret_pay_vec   <- if ("retirement_pay" %in% names(df)) df$retirement_pay else rep(NA_real_, nrow(df))
club_present  <- intersect(club_cols, names(df))
self_employed <- str_starts(coalesce(toupper(as.character(emp_type_vec)), ""), "NON SALARI")

anomalies <- tibble(
  anom_active_and_retired = is_active & is_retired,
  anom_active_no_emp_type = is_active & is.na(emp_type_vec),
  anom_active_no_contract = is_active & is.na(contract_vec) & !self_employed,
  anom_retired_no_age     = is_retired & is.na(ret_age_vec),
  anom_retired_no_pay     = is_retired & is.na(ret_pay_vec),
  anom_club_partial       = if (length(club_present) > 0) has_club & rowSums(is.na(df[club_present])) > 0 else rep(FALSE, nrow(df))
)

print(colSums(anomalies))

## 6. Fill the missing values ---------------------------------------------

###Case 1 : no replacement of "former_department_retired", "former_region_retired","job_department_retired", "job_region_retired", "job_region", "job_department"by department_adm / region_adm respectively

group <- if ("activity_type" %in% names(df)) coalesce(as.character(df$activity_type), "UNKNOWN") else rep("UNKNOWN", nrow(df))
fill_block <- function(data, cols, applies, numeric) {
  cols <- intersect(cols, names(data))
  for (col in cols) {
    x      <- data[[col]]
    miss    <- is.na(x)
    genuine <- miss & applies
    if (!any(miss)) next
    if (any(genuine)) data[[paste0(col, "_na")]] <- as.integer()
    
    if (numeric) {
      x         <- as.numeric(x)
      observed   <- ifelse(applies, x, NA_real_)
      global_med <- median(observed, na.rm = TRUE)
      if (!is.finite(global_med)) global_med <- 0
      by_group <- ave(observed, group, FUN = function(v) {
        m <- median(v, na.rm = TRUE)
        if (is.finite(m)) m else NA_real_
      })
      x[genuine] <- coalesce(by_group[genuine], global_med)
      x[miss & !applies] <- 0
    } else {
      x <- as.character(x)
      x[genuine] <- "UNKNOWN"
      x[miss & !applies] <- "NOT_APPLICABLE"
    }
    data[[col]] <- x
  }
  data
}

everyone <- rep(TRUE, nrow(df))
rest     <- setdiff(names(df), c(id_cols, target_col, club_cols, active_num,
                                 active_cat, retired_num, retired_cat))
rest_num <- rest[sapply(df[rest], is.numeric)]
rest_cat <- setdiff(rest, rest_num)

learning_imputed_no_replacement <- df %>%
  fill_block(active_num,  is_active,  numeric = TRUE) %>%
  fill_block(active_cat,  is_active,  numeric = FALSE) %>%
  fill_block(retired_num, is_retired, numeric = TRUE) %>%
  fill_block(retired_cat, is_retired, numeric = FALSE) %>%
  fill_block(club_cols,   has_club,   numeric = FALSE) %>%
  fill_block(rest_num,    everyone,   numeric = TRUE) %>%
  fill_block(rest_cat,    everyone,   numeric = FALSE) %>%
  if (!col %in% names(data)) {
    stop("Colonne introuvable : ", col)
  }
  bind_cols(mutate(anomalies, across(everything(), as.integer)))

setdiff(cols, names(df))
class(cols)
## 7. Final check ----------------------------------------------------------
remaining <- colSums(is.na(learning_imputed))
cat("Rows:", nrow(learning_imputed), "| Remaining NAs:", sum(remaining), "\n")
print(remaining[remaining > 0])

## 8. Benchmark setup ------------------------------------------------------
drop_cols <- c("job_description", "job_description_retired", "city_name_adm")
features  <- setdiff(names(df), c(id_cols, target_col, drop_cols))

X <- as.data.frame(df[features])
X[] <- lapply(X, function(x) if (is.numeric(x)) as.numeric(x) else as.character(x))
X <- X[, colSums(!is.na(X)) > 0, drop = FALSE]
features <- names(X)

app <- lapply(setNames(features, features), function(col) {
  if (col %in% c(active_num, active_cat)) is_active
  else if (col %in% c(retired_num, retired_cat)) is_retired
  else if (col %in% club_cols) has_club
  else rep(TRUE, nrow(X))
})

for (col in features) {
  X[[col]][is.na(X[[col]]) & !app[[col]]] <-
    if (is.numeric(X[[col]])) 0 else "NOT_APPLICABLE"
}

cols_miss <- features[colSums(is.na(X)) > 0]
if (length(cols_miss) == 0) stop("No genuine missing values: nothing to compare.")
if (length(cols_miss) > MAX_COLS_BENCH) {
  na_counts <- colSums(is.na(X[cols_miss]))
  cols_miss <- names(sort(na_counts, decreasing = TRUE))[seq_len(MAX_COLS_BENCH)]
  message("Capping cols_miss to ", length(cols_miss), " columns for runtime.")
}
cat("Columns benchmarked for genuine missing values:\n")
print(colSums(is.na(X[cols_miss])))

lv <- lapply(X[!sapply(X, is.numeric)], function(x) {
  sort(unique(c(as.character(x), "UNKNOWN", "NOT_APPLICABLE")))
})
as_fact <- function(d) {
  for (col in names(lv)) {
    d[[col]] <- factor(as.character(d[[col]]), levels = lv[[col]])
  }
  d
}

## 9. The techniques -------------------------------------------------------
methods <- c("mode", "mean", "median", "median_flag", "group_median",
             "ffill", "bfill", "linear", "spline", "bagged_trees")

mode_of <- function(v) {
  v <- v[!is.na(v)]
  if (length(v) == 0) return(NA)
  u <- unique(v)
  u[which.max(tabulate(match(v, u)))]
}

# Learns only from rows where fit = TRUE; prevents cross-split interpolation leakage
impute <- function(data, fit, method, allow_positional_interp = FALSE) {
  out <- data
  for (col in cols_miss) {
    x    <- data[[col]]
    need <- which(is.na(x))
    if (length(need) == 0) next
    num   <- is.numeric(x)
    donor <- x
    donor[!(fit & app[[col]])] <- NA
    obs <- which(!is.na(donor))
    
    fallback <- if (length(obs) == 0) {
      if (num) 0 else "UNKNOWN"
    } else if (num) {
      median(donor[obs])
    } else {
      mode_of(donor[obs])
    }
    value <- rep(fallback, length(need))
    
    if (length(obs) > 1) {
      if (method == "mode") {
        value <- rep(mode_of(donor[obs]), length(need))
      } else if (method == "mean" && num) {
        value <- rep(mean(donor[obs]), length(need))
      } else if (method == "group_median") {
        by_g   <- tapply(donor[obs], group[obs], if (num) median else mode_of)
        mapped <- unname(by_g[group[need]])
        value  <- ifelse(is.na(mapped), fallback, mapped)
      } else if (method %in% c("ffill", "bfill") && allow_positional_interp) {
        first <- method == "bfill"
        v <- zoo::na.locf(donor, na.rm = FALSE, fromLast = first)
        v <- zoo::na.locf(v, na.rm = FALSE, fromLast = !first)
        value <- v[need]
      } else if (method == "linear" && num && allow_positional_interp) {
        value <- approx(obs, donor[obs], xout = need, rule = 2)$y
      } else if (method == "spline" && num && allow_positional_interp) {
        v <- spline(obs, donor[obs], xout = need, method = "natural")$y
        value <- pmin(pmax(v, min(donor[obs])), max(donor[obs]))
      } else if (method == "bagged_trees") {
        d <- as_fact(data)
        preds <- head(setdiff(features, col), 15)
        rec <- recipe(~ ., data = d[obs, c(col, preds), drop = FALSE]) %>%
          step_impute_bag(all_of(col), trees = BAG_TREES,
                          impute_with = imp_vars(all_of(preds)))
        prep_rec <- prep(rec, training = d[obs, c(col, preds), drop = FALSE])
        v <- bake(prep_rec, new_data = d[need, c(col, preds), drop = FALSE])[[col]]
        value <- if (num) as.numeric(v) else as.character(v)
      }
    }
    value[is.na(value)] <- fallback
    out[[col]][need] <- value
    if (method == "median_flag") {
      out[[paste0(col, "_na")]] <- as.integer(seq_along(x) %in% need)
    }
  }
  out
}

## 10. TEST A: can the method recover values we hide? ----------------------
methods_a <- if (RUN_BAGGED_IN_A) {
  setdiff(methods, "median_flag")
} else {
  setdiff(methods, c("median_flag", "bagged_trees"))
}

mask_test <- function(seed, mechanism, prop = 0.10) {
  set.seed(seed)
  X_mask <- X
  hidden <- list()
  age    <- if ("age" %in% names(df)) coalesce(df$age, median(df$age, na.rm = TRUE)) else rep(0, nrow(df))
  for (col in cols_miss) {
    cand <- which(app[[col]] & !is.na(X[[col]]))
    if (length(cand) < 20) next
    w <- if (mechanism == "MAR") rank(age[cand]) else NULL
    hidden[[col]] <- sample(cand, ceiling(prop * length(cand)), prob = w)
    X_mask[[col]][hidden[[col]]] <- NA
  }
  
  fit_mask <- rep(TRUE, nrow(X))
  if (length(hidden) > 0) {
    fit_mask[unique(unlist(hidden))] <- FALSE
  }
  
  bind_rows(lapply(methods_a, function(m) {
    filled <- impute(X_mask, fit_mask, m, allow_positional_interp = FALSE)
    bind_rows(lapply(names(hidden), function(col) {
      truth <- X[[col]][hidden[[col]]]
      guess <- filled[[col]][hidden[[col]]]
      num   <- is.numeric(truth)
      denom <- sd(X[[col]][fit_mask & app[[col]]], na.rm = TRUE)
      error <- if (num) {
        if (!is.finite(denom) || denom == 0) NA_real_ else sqrt(mean((truth - guess)^2)) / denom
      } else {
        mean(truth != guess)
      }
      tibble(method = m, mechanism, seed, column = col,
             type = if (num) "numeric (NRMSE)" else "categorical (error rate)",
             error)
    }))
  }))
}

grid <- if (FAST_MODE) {
  expand.grid(seed = 1L, mechanism = c("MCAR", "MAR"), stringsAsFactors = FALSE)
} else {
  expand.grid(seed = 1:3, mechanism = c("MCAR", "MAR"), stringsAsFactors = FALSE)
}
test_a <- bind_rows(Map(mask_test, grid$seed, grid$mechanism))

result_a <- test_a %>%
  filter(is.finite(error)) %>%
  group_by(mechanism, type, method) %>%
  summarise(error = mean(error), .groups = "drop") %>%
  arrange(mechanism, type, error)
cat("\n=== TEST A: reconstruction error (lower is better) ===\n")
print(as.data.frame(result_a), row.names = FALSE)

## 11. TEST B: which method gives the best predictions? --------------------
y     <- df[[target_col]]
is_cl <- !is.numeric(y) || n_distinct(y) <= 10
if (is_cl) y <- factor(y)
cat("\nTask:", if (is_cl) "classification (log loss)" else "regression (RMSE)", "\n")

set.seed(42)
K <- CV_FOLDS
strata <- if (is_cl) y else rep(1, length(y))
fold <- ave(seq_along(y), strata,
            FUN = function(i) sample(rep_len(sample(K), length(i))))

complete_row <- rowSums(is.na(X)) == 0
cat("Rows kept by deletion:", round(100 * mean(complete_row), 1), "%\n")

score_fold <- function(k, m) {
  t0    <- proc.time()[3]
  train <- fold != k
  test  <- which(fold == k)
  if (m == "deletion") {
    train <- train & complete_row
    if (sum(train) < 50) return(NA_real_)
    d <- as_fact(impute(X, train, "median", allow_positional_interp = FALSE))
  } else {
    d <- as_fact(impute(X, train, m, allow_positional_interp = FALSE))
  }
  y_train <- droplevels(y[train])
  model <- ranger::ranger(
    x = d[train, , drop = FALSE], y = y_train,
    probability = is_cl, num.trees = RF_TREES,
    num.threads = N_THREADS, seed = 42
  )
  pred <- predict(model, d[test, , drop = FALSE], num.threads = N_THREADS)$predictions
  cat(sprintf("  [fold %d | %s] %.1fs\n", k, m, proc.time()[3] - t0))
  
  if (!is_cl) return(sqrt(mean((y[test] - pred)^2)))
  if (is.null(dim(pred))) return(NA_real_)
  j <- match(as.character(y[test]), colnames(pred))
  p <- ifelse(is.na(j), 0, pred[cbind(seq_along(test), j)])
  -mean(log(pmax(p, 1e-15)))
}

cv_methods  <- if (RUN_BAGGED_IN_CV) methods else setdiff(methods, "bagged_trees")
all_methods <- c(cv_methods, "deletion")
scores <- sapply(all_methods, function(m) {
  cat("Cross-validating:", m, "\n")
  sapply(1:K, score_fold, m = m)
})

result_b <- tibble(method = all_methods,
                   score  = colMeans(scores, na.rm = TRUE),
                   se     = apply(scores, 2, sd, na.rm = TRUE) / sqrt(K)) %>%
  arrange(score)
cat("\n=== TEST B: cross-validated score (lower is better) ===\n")
print(as.data.frame(result_b), row.names = FALSE)

## 12. Decision ------------------------------------------------------------
best      <- result_b[1, ]
close_set <- result_b$method[which(result_b$score <= best$score + best$se)]
chosen    <- all_methods[all_methods %in% close_set][1]

cat("\nBest score      :", best$method,
    "\nEquivalent      :", paste(close_set, collapse = ", "),
    "\nRecommended     :", chosen, "\n")


#########################################################
## PART 4 : ML Models for the learning set (fixed)     ##
#########################################################

train_final <- learning_imputed

# Grouping of variables for job_description
excluded_from_categorization_pcs <- "MISSING_ACTIVE"
if ("job_description" %in% names(train_final)) {
  x <- as.character(train_final$job_description)
  train_final$pcs2 <- factor(ifelse(x %in% excluded_from_categorization_pcs, x, substr(x, 1, 2)))
  train_final$pcs1 <- factor(ifelse(x %in% excluded_from_categorization_pcs, x, substr(x, 1, 1)))
}

# Keep only features that actually exist in train_final
candidate_models <- list(
  m01 = c("age", "sex"),
  m02 = c("age", "sex", "salary"),
  m03 = c("age", "pcs1", "pcs2")
)
modeles <- lapply(candidate_models, function(cols) intersect(cols, names(train_final)))
modeles <- modeles[lengths(modeles) > 0]

# Preparation (classification target aligned with TEST B)
train <- train_final[!is.na(train_final[[target_col]]), , drop = FALSE]
y_ml  <- factor(train[[target_col]])
if (anyNA(y_ml)) stop("Target still contains NAs after factor conversion.")

levels_y  <- levels(y_ml)
num_class <- length(levels_y)
is_binary <- num_class == 2L

txt <- sapply(train, function(v) is.character(v) || is.logical(v))
train[txt] <- lapply(train[txt], factor)

set.seed(123)
pli     <- ave(seq_along(y_ml), y_ml,
               FUN = function(i) sample(rep_len(sample(5L), length(i))))
fichier <- "resultats_rf_gb.csv"

logloss_vec <- function(y_true_fac, pred_mat) {
  idx <- cbind(seq_along(y_true_fac), as.integer(y_true_fac))
  p <- pmax(pred_mat[idx], 1e-15)
  -mean(log(p))
}

# Median / mode learned on training fold ONLY, with safe factor-level alignment
imputer <- function(app, val) {
  for (v in names(app)) {
    na_app <- is.na(app[[v]])
    na_val <- is.na(val[[v]])
    if (!any(na_app) && !any(na_val)) next
    
    obs <- app[[v]][!na_app]
    if (length(obs) == 0) next
    
    if (is.numeric(obs)) {
      valeur <- median(obs)
      if (any(na_app)) {
        ind <- paste0(v, "_manquant")
        app[[ind]] <- as.integer(na_app)
        val[[ind]] <- as.integer(na_val)
      }
      app[[v]][na_app] <- valeur
      val[[v]][na_val] <- valeur
    } else {
      app_chr <- as.character(app[[v]])
      val_chr <- as.character(val[[v]])
      valeur  <- names(which.max(table(as.character(obs))))
      if (any(na_app)) {
        ind <- paste0(v, "_manquant")
        app[[ind]] <- as.integer(na_app)
        val[[ind]] <- as.integer(na_val)
      }
      app_chr[na_app] <- valeur
      val_chr[na_val] <- valeur
      lv_v <- sort(unique(c(app_chr, val_chr)))
      app[[v]] <- factor(app_chr, levels = lv_v)
      val[[v]] <- factor(val_chr, levels = lv_v)
    }
  }
  list(app = app, val = val)
}

for (nom in names(modeles)) {
  if (file.exists(fichier) && nom %in% read.csv(fichier)$modele) next
  t_mod <- proc.time()[3]
  
  d    <- train[, modeles[[nom]], drop = FALSE]
  mf   <- model.frame(~ ., d, na.action = na.pass)
  X_mm <- model.matrix(~ . - 1, mf)
  s_rf <- s_gb <- numeric(5)
  
  for (k in 1:5) {
    app <- which(pli != k)
    val <- which(pli == k)
    
    # 1. Random forest (probability)
    imp <- imputer(d[app, , drop = FALSE], d[val, , drop = FALSE])
    rf  <- ranger(
      x = imp$app, y = droplevels(y_ml[app]),
      probability = TRUE, num.trees = RF_TREES,
      min.node.size = 10, num.threads = N_THREADS, seed = 123
    )
    p_rf <- predict(rf, imp$val, num.threads = N_THREADS)$predictions
    P_rf <- matrix(0, nrow = length(val), ncol = num_class, dimnames = list(NULL, levels_y))
    common_rf <- intersect(colnames(p_rf), levels_y)
    P_rf[, common_rf] <- p_rf[, common_rf, drop = FALSE]
    s_rf[k] <- logloss_vec(y_ml[val], P_rf)
    rm(rf, imp, p_rf, P_rf)
    
    # 2. Gradient boosting (native NA handling)
    y_app_0 <- as.integer(y_ml[app]) - 1L
    y_val_0 <- as.integer(y_ml[val]) - 1L
    dapp <- xgb.DMatrix(X_mm[app, , drop = FALSE], label = y_app_0)
    dval <- xgb.DMatrix(X_mm[val, , drop = FALSE], label = y_val_0)
    
    params_gb <- if (is_binary) {
      list(objective = "binary:logistic", eval_metric = "logloss",
           eta = 0.05, max_depth = 4, nthread = N_THREADS)
    } else {
      list(objective = "multi:softprob", num_class = num_class,
           eval_metric = "mlogloss", eta = 0.05, max_depth = 4, nthread = N_THREADS)
    }
    
    gb <- xgb.train(
      params = params_gb, data = dapp, nrounds = XGB_MAX_ROUNDS,
      evals = list(val = dval), early_stopping_rounds = 30, verbose = 0
    )
    raw_pred <- predict(gb, dval)
    if (is_binary) {
      P_gb <- cbind(1 - raw_pred, raw_pred)
      colnames(P_gb) <- levels_y
    } else {
      P_gb <- matrix(raw_pred, nrow = length(val), ncol = num_class, byrow = TRUE)
      colnames(P_gb) <- levels_y
    }
    s_gb[k] <- logloss_vec(y_ml[val], P_gb)
    rm(gb, dapp, dval, raw_pred, P_gb)
  }
  gc()
  cat(sprintf("Model %s finished in %.1fs\n", nom, proc.time()[3] - t_mod))
  
  gain  <- 100 * (mean(s_rf) - mean(s_gb)) / mean(s_rf)
  choix <- if (gain >= 2 && sum(s_gb < s_rf) >= 4) "GB" else "RF"
  
  write.table(data.frame(modele = nom, logloss_rf = mean(s_rf),
                         logloss_gb = mean(s_gb), gain_pct = gain,
                         choix = choix),
              fichier, sep = ",", row.names = FALSE,
              append = file.exists(fichier),
              col.names = !file.exists(fichier))
}

library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork) # optional; falls back to cowplot/base layout if not installed

# Ensure `chosen` exists (falls back to "mode" if plotting in a fresh session)
if (!exists("chosen")) chosen <- "mode"

# 1. TEST A plot: Reconstruction error (MCAR & MAR) -----------------------
p_test_a <- result_a %>%
  mutate(
    is_chosen = method == chosen,
    method    = reorder(method, error)
  ) %>%
  ggplot(aes(x = error, y = method, fill = is_chosen)) +
  geom_col(width = 0.72) +
  facet_grid(mechanism ~ type, scales = "free_x") +
  scale_fill_manual(values = c("FALSE" = "#9AA5B1", "TRUE" = "#1B6CA8"), guide = "none") +
  labs(
    title    = "TEST A: Reconstruction error",
    subtitle = paste0("Highlighted = recommended method (", chosen, "); lower is better"),
    x        = "Error (NRMSE for numeric, error rate for categorical)",
    y        = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text       = element_text(face = "bold")
  )

# 2. TEST B plot: Cross-validated prediction error (± 1 SE) --------------
best_cutoff <- result_b$score[1] + result_b$se[1]

p_test_b <- result_b %>%
  mutate(
    is_chosen = method == chosen,
    method    = reorder(method, -score)
  ) %>%
  ggplot(aes(x = score, y = method, color = is_chosen)) +
  geom_vline(xintercept = best_cutoff, linetype = "dashed", color = "#D97706", linewidth = 0.7) +
  geom_errorbarh(aes(xmin = score - se, xmax = score + se), height = 0.25, linewidth = 0.8) +
  geom_point(size = 3.2) +
  scale_color_manual(values = c("FALSE" = "#4B5563", "TRUE" = "#1B6CA8"), guide = "none") +
  labs(
    title    = "TEST B: Cross-validated log loss (± 1 SE)",
    subtitle = "Dashed line = 1-SE rule threshold from best score",
    x        = "Log loss (lower is better)",
    y        = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank())

# 3. PART 4 plot: RF vs. GB from resultats_rf_gb.csv (if present) --------
has_part4 <- file.exists("resultats_rf_gb.csv")
if (has_part4) {
  res_ml <- read.csv("resultats_rf_gb.csv")
  metric_cols <- intersect(c("logloss_rf", "logloss_gb", "rmse_rf", "rmse_gb"), names(res_ml))
  ml_long <- res_ml %>%
    select(modele, all_of(metric_cols)) %>%
    pivot_longer(-modele, names_to = "model_metric", values_to = "value") %>%
    mutate(model = ifelse(grepl("_rf$", model_metric), "RF", "GB"))
  
  p_part4 <- ggplot(ml_long, aes(x = modele, y = value, fill = model)) +
    geom_col(position = position_dodge(width = 0.7), width = 0.62) +
    scale_fill_manual(values = c("RF" = "#3B82F6", "GB" = "#10B981")) +
    labs(
      title = "PART 4: RF vs. GB by model",
      x     = "Model",
      y     = "Error (lower is better)",
      fill  = NULL
    ) +
    theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank())
}

# 4. Combine & export ----------------------------------------------------
if (requireNamespace("patchwork", quietly = TRUE)) {
  final_plot <- if (has_part4) {
    (p_test_a / (p_test_b | p_part4)) +
      plot_layout(heights = c(1.35, 1)) +
      plot_annotation(
        title   = "Missing-data & model error comparison",
        caption = paste("Selected method for downstream pipeline:", chosen)
      )
  } else {
    (p_test_a / p_test_b) +
      plot_layout(heights = c(1.35, 1))
  }
  print(final_plot)
  ggsave("missing_data_comparison.png", final_plot, width = 12, height = 9, dpi = 300)
} else {
  print(p_test_a)
  print(p_test_b)
  if (has_part4) print(p_part4)
  ggsave("test_a_errors.png", p_test_a, width = 10, height = 6, dpi = 300)
  ggsave("test_b_errors.png", p_test_b, width = 8,  height = 5, dpi = 300)
  if (has_part4) ggsave("part4_rf_gb.png", p_part4, width = 7, height = 4.5, dpi = 300)
}