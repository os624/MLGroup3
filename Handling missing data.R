###########################################
## Comparing missing-data techniques     ##
## (learning set only)                   ##
###########################################
#install.packages(c("dplyr","stringr","zoo","recipes","ipred","ranger"))

library(dplyr)
library(stringr)
library(zoo)
library(recipes)
library(ipred)
library(ranger)

###########################
## PART 3 : MISSING DATA ##   (learning set only)
###########################

## 0. Column groups 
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

df <- learning_set_complete %>%
  filter(!is.na(.data[[target_col]])) %>%
  mutate(across(
    where(~ is.character(.x) || is.factor(.x)) & !all_of(c(id_cols, target_col)),
    ~ {
      x <- str_squish(as.character(.x))
      replace(x, toupper(x) %in% na_codes, NA)
    }
  ))

## 2. Convert numeric columns, without losing values silently -------------
to_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(str_replace(x, ",", ".")))
}

bad <- lapply(df[all_num], function(x) unique(x[!is.na(x) & is.na(to_num(x))]))
bad <- bad[lengths(bad) > 0]
if (length(bad) > 0) {
  print(lapply(bad, head, 10))
  stop("Non-numeric values found above: recode them, or treat the column as categorical.")
}
df <- df %>% mutate(across(all_of(all_num), to_num))

## 3. Audit before imputation ---------------------------------------------
missing_summary <- tibble(
  column = names(df),
  n_na   = colSums(is.na(df)),
  pct_na = round(100 * colMeans(is.na(df)), 2)
) %>%
  arrange(desc(pct_na))

print(as.data.frame(missing_summary), row.names = FALSE)

## 4. Who is concerned by each block? -------------------------------------
has_any <- function(data, cols) rowSums(!is.na(data[cols])) > 0

is_active  <- has_any(df, c(active_num, active_cat))
is_retired <- has_any(df, c(retired_num, retired_cat))
has_club   <- has_any(df, club_cols)

# CHECK THIS TABLE: e.g. employed people with is_active = FALSE are suspicious
print(count(tibble(activity_type = df$activity_type, is_active, is_retired),
            activity_type, is_active, is_retired))

## 5. Flag abnormal missingness (no row is removed) -----------------------
self_employed <- str_starts(coalesce(toupper(df$employment_type), ""), "NON SALARI")

anomalies <- tibble(
  anom_active_and_retired      = is_active & is_retired,
  anom_active_no_emp_type      = is_active & is.na(df$employment_type),
  anom_active_no_contract      = is_active & is.na(df$contract_type) & !self_employed,
  anom_retired_no_age          = is_retired & is.na(df$retirement_age),
  anom_retired_no_pay          = is_retired & is.na(df$retirement_pay),
  anom_club_partial            = has_club & rowSums(is.na(df[club_cols])) > 0
)

print(colSums(anomalies))

## 6. Fill the missing values ---------------------------------------------
# Not concerned  -> "NOT_APPLICABLE" (categories) or 0 (numbers)
# Really missing -> "UNKNOWN" or median by activity_type, plus a _na flag
group <- coalesce(as.character(df$activity_type), "UNKNOWN")

fill_block <- function(data, cols, applies, numeric) {
  for (col in cols) {
    x       <- data[[col]]
    miss    <- is.na(x)
    genuine <- miss & applies
    if (!any(miss)) next
    if (any(genuine)) data[[paste0(col, "_na")]] <- as.integer(genuine)
    
    if (numeric) {
      x        <- as.numeric(x)
      observed <- ifelse(applies, x, NA_real_)
      by_group <- ave(observed, group, FUN = function(v) median(v, na.rm = TRUE))
      x[genuine] <- coalesce(by_group[genuine], median(observed, na.rm = TRUE))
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

learning_imputed <- df %>%
  fill_block(active_num,  is_active,  numeric = TRUE) %>%
  fill_block(active_cat,  is_active,  numeric = FALSE) %>%
  fill_block(retired_num, is_retired, numeric = TRUE) %>%
  fill_block(retired_cat, is_retired, numeric = FALSE) %>%
  fill_block(club_cols,   has_club,   numeric = FALSE) %>%
  fill_block(rest_num,    everyone,   numeric = TRUE) %>%
  fill_block(rest_cat,    everyone,   numeric = FALSE) %>%
  bind_cols(mutate(anomalies, across(everything(), as.integer)))

## 7. Final check ----------------------------------------------------------
remaining <- colSums(is.na(learning_imputed))
cat("Rows:", nrow(learning_imputed), "| Remaining NAs:", sum(remaining), "\n")
print(remaining[remaining > 0])

## 8. Benchmark setup ------------------------------------------------------
drop_cols <- c("job_description", "job_description_retired", "city_name_adm")
features  <- setdiff(names(df), c(id_cols, target_col, drop_cols))

X <- as.data.frame(df[features])
X[] <- lapply(X, function(x) if (is.numeric(x)) as.numeric(x) else as.character(x))
X <- X[, colSums(!is.na(X)) > 0]
features <- names(X)

# Which rows is each column relevant for?
app <- lapply(setNames(features, features), function(col) {
  if (col %in% c(active_num, active_cat)) is_active
  else if (col %in% c(retired_num, retired_cat)) is_retired
  else if (col %in% club_cols) has_club
  else rep(TRUE, nrow(X))
})

# Structural missingness is NOT what we test: fill it once, with constants
for (col in features) {
  X[[col]][is.na(X[[col]]) & !app[[col]]] <-
    if (is.numeric(X[[col]])) 0 else "NOT_APPLICABLE"
}

cols_miss <- features[colSums(is.na(X)) > 0]
if (length(cols_miss) == 0) stop("No genuine missing values: nothing to compare.")
cat("Columns with genuine missing values:\n")
print(colSums(is.na(X[cols_miss])))

lv      <- lapply(X[!sapply(X, is.numeric)], function(x) sort(unique(c(x, "UNKNOWN"))))
as_fact <- function(d) { for (col in names(lv)) d[[col]] <- factor(d[[col]], lv[[col]]); d }

## 9. The techniques -------------------------------------------------------
# Listed from simplest to most complex (used to break ties)
methods <- c("mode", "mean", "median", "median_flag", "group_median",
             "ffill", "bfill", "linear", "spline", "bagged_trees")

mode_of <- function(v) {
  v <- v[!is.na(v)]
  u <- unique(v)
  u[which.max(tabulate(match(v, u)))]
}

# Learns only from rows where fit = TRUE, fills every genuine NA
impute <- function(data, fit, method) {
  out <- data
  for (col in cols_miss) {
    x    <- data[[col]]
    need <- which(is.na(x))
    if (length(need) == 0) next
    num   <- is.numeric(x)
    donor <- x
    donor[!(fit & app[[col]])] <- NA
    obs      <- which(!is.na(donor))
    fallback <- if (length(obs) == 0) { if (num) 0 else "UNKNOWN" }
    else if (num) median(donor[obs]) else mode_of(donor)
    value <- rep(fallback, length(need))
    
    if (length(obs) > 1) {
      if (method == "mode") {
        value <- rep(mode_of(donor), length(need))
      } else if (method == "mean" && num) {
        value <- rep(mean(donor[obs]), length(need))
      } else if (method == "group_median") {
        by_g <- tapply(donor[obs], group[obs],
                       if (num) median else mode_of)
        value <- unname(by_g[group[need]])
      } else if (method %in% c("ffill", "bfill")) {
        first <- method == "bfill"
        v <- zoo::na.locf(donor, na.rm = FALSE, fromLast = first)
        v <- zoo::na.locf(v, na.rm = FALSE, fromLast = !first)
        value <- v[need]
      } else if (method == "linear" && num) {
        value <- approx(obs, donor[obs], xout = need, rule = 2)$y
      } else if (method == "spline" && num) {
        v <- spline(obs, donor[obs], xout = need, method = "natural")$y
        value <- pmin(pmax(v, min(donor[obs])), max(donor[obs]))
      } else if (method == "bagged_trees") {
        d <- as_fact(data)
        rec <- recipe(~ ., data = d[obs, ]) %>%
          step_impute_bag(all_of(col), trees = 25,
                          impute_with = imp_vars(all_of(setdiff(features, col))))
        v <- bake(prep(rec, training = d[obs, ]), new_data = d[need, ])[[col]]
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
mask_test <- function(seed, mechanism, prop = 0.10) {
  set.seed(seed)
  X_mask <- X
  hidden <- list()
  age    <- coalesce(df$age, median(df$age, na.rm = TRUE))
  for (col in cols_miss) {
    cand <- which(app[[col]] & !is.na(X[[col]]))
    if (length(cand) < 20) next
    # MCAR: pure chance. MAR: older people are more often missing
    w <- if (mechanism == "MAR") rank(age[cand]) else NULL
    hidden[[col]] <- sample(cand, ceiling(prop * length(cand)), prob = w)
    X_mask[[col]][hidden[[col]]] <- NA
  }
  
  bind_rows(lapply(setdiff(methods, "median_flag"), function(m) {
    filled <- impute(X_mask, rep(TRUE, nrow(X)), m)
    bind_rows(lapply(names(hidden), function(col) {
      truth <- X[[col]][hidden[[col]]]
      guess <- filled[[col]][hidden[[col]]]
      num   <- is.numeric(truth)
      error <- if (num) sqrt(mean((truth - guess)^2)) / sd(X[[col]][app[[col]]], na.rm = TRUE)
      else mean(truth != guess)
      tibble(method = m, mechanism, seed, column = col,
             type = if (num) "numeric (NRMSE)" else "categorical (error rate)",
             error)
    }))
  }))
}

grid   <- expand.grid(seed = 1:3, mechanism = c("MCAR", "MAR"), stringsAsFactors = FALSE)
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
K <- 5
strata <- if (is_cl) y else rep(1, length(y))
fold <- ave(seq_along(y), strata,
            FUN = function(i) sample(rep_len(sample(K), length(i))))

complete_row <- rowSums(is.na(X)) == 0
cat("Rows kept by deletion:", round(100 * mean(complete_row), 1), "%\n")

score_fold <- function(k, m) {
  train <- fold != k
  test  <- which(fold == k)
  if (m == "deletion") {
    # Delete incomplete TRAINING rows only: all test rows must still be predicted
    train <- train & complete_row
    if (sum(train) < 50) return(NA_real_)
    d <- as_fact(impute(X, train, "median"))
  } else {
    d <- as_fact(impute(X, train, m))
  }
  model <- ranger::ranger(x = d[train, ], y = droplevels(y[train]),
                          probability = is_cl, num.trees = 300, seed = 42)
  pred <- predict(model, d[test, ])$predictions
  if (!is_cl) return(sqrt(mean((y[test] - pred)^2)))
  j <- match(as.character(y[test]), colnames(pred))
  p <- pred[cbind(seq_along(test), j)]
  p[is.na(p)] <- 0
  -mean(log(pmax(p, 1e-15)))
}

all_methods <- c(methods, "deletion")
scores <- sapply(all_methods, function(m) {
  cat("Cross-validating:", m, "\n")
  sapply(1:K, score_fold, m = m)
})

result_b <- tibble(method = all_methods,
                   score  = colMeans(scores),
                   se     = apply(scores, 2, sd) / sqrt(K)) %>%
  arrange(score)
cat("\n=== TEST B: cross-validated score (lower is better) ===\n")
print(as.data.frame(result_b), row.names = FALSE)

## 12. Decision ------------------------------------------------------------
# One-standard-error rule: among methods close to the best, take the simplest
best      <- result_b[1, ]
close_set <- result_b$method[which(result_b$score <= best$score + best$se)]
chosen    <- all_methods[all_methods %in% close_set][1]

cat("\nBest score      :", best$method,
    "\nEquivalent      :", paste(close_set, collapse = ", "),
    "\nRecommended     :", chosen, "\n")



#########################################################
## PART 4 : ML Models for the learning set (à terminer)##   
#########################################################

library(ranger)
library(xgboost)

#########grouping of variables for job_description

table(train_final$job_description)
excluded_from_categorization_pcs <- "MISSING_ACTIVE"
x <- as.character(train_final$job_description)
train_final$pcs2 <- factor(ifelse(x %in% excluded_from_categorization_pcs, x, substr(x, 1, 2)))
train_final$pcs1 <- factor(ifelse(x %in% excluded_from_categorization_pcs, x, substr(x, 1, 1)))  # big group between 1 and 6


modeles <- list(
  m01 = c("age", "sexe"),
  m02 = c("age", "sexe", "revenu",)   
)

# préparation
train <- train[!is.na(train_final$target), ]   # we do not do imputations on the target
txt <- sapply(train, function(v) is.character(v) || is.logical(v))
train[txt] <- lapply(train[txt], factor)

set.seed(123)
pli <- sample(rep(1:5, length.out = nrow(train)))
coeurs <- max(1, parallel::detectCores() - 1)
fichier <- "resultats_rf_gb.csv"
rmse <- function(obs, pred) sqrt(mean((obs - pred)^2))

# médiane / mode appris sur la partie apprentissage, pour la RF
imputer <- function(app, val) {
  for (v in names(app)) {
    na_app <- is.na(app[[v]])
    na_val <- is.na(val[[v]])
    if (!any(na_app) && !any(na_val)) next
    obs <- app[[v]][!na_app]
    valeur <- if (is.numeric(obs)) median(obs) else names(which.max(table(obs)))
    if (any(na_app)) {
      ind <- paste0(v, "_manquant")
      app[[ind]] <- as.integer(na_app)
      val[[ind]] <- as.integer(na_val)
    }
    app[[v]][na_app] <- valeur
    val[[v]][na_val] <- valeur
  }
  list(app = app, val = val)
}

for (nom in names(modeles)) {
  if (file.exists(fichier) && nom %in% read.csv(fichier)$modele) next
  
  d <- train[, modeles[[nom]], drop = FALSE]
  X <- model.matrix(~ . - 1, model.frame(~ ., d, na.action = na.pass))
  s_rf <- s_gb <- numeric(5)
  
  for (k in 1:5) {
    app <- which(pli != k)
    val <- which(pli == k)
    
    # 1. random forest (référence)
    imp <- imputer(d[app, , drop = FALSE], d[val, , drop = FALSE])
    rf <- ranger(x = imp$app, y = train$y[app], num.trees = 300,
                 min.node.size = 10, num.threads = coeurs, seed = 123)
    s_rf[k] <- rmse(train$y[val], predict(rf, imp$val)$predictions)
    rm(rf, imp); gc()
    
    # 2. gradient boosting (gère lui-même les NA)
    dapp <- xgb.DMatrix(X[app, , drop = FALSE], label = train$y[app])
    dval <- xgb.DMatrix(X[val, , drop = FALSE], label = train$y[val])
    gb <- xgb.train(
      params = list(objective = "reg:squarederror", eta = 0.05,
                    max_depth = 4, nthread = coeurs),
      data = dapp, nrounds = 2000, evals = list(val = dval),
      early_stopping_rounds = 30, verbose = 0)
    s_gb[k] <- rmse(train$y[val], predict(gb, dval))
    rm(gb, dapp, dval); gc()
  }
  
  gain <- 100 * (mean(s_rf) - mean(s_gb)) / mean(s_rf)
  choix <- if (gain >= 2 && sum(s_gb < s_rf) >= 4) "GB" else "RF"
  
  write.table(data.frame(modele = nom, rmse_rf = mean(s_rf),
                         rmse_gb = mean(s_gb), gain_pct = gain,
                         choix = choix),
              fichier, sep = ",", row.names = FALSE,
              append = file.exists(fichier),
              col.names = !file.exists(fichier))
}


=======
    "\nRecommended     :", chosen, "\n")
>>>>>>> 273af801d6d5adf7f666bc4998cc8d3f5c80fddd
