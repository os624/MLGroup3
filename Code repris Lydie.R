######################################################################################################
## Machine learning - Group 3
## Lydie LAZURE & Orélia SINE
## In this file :
## PART I : setting the working environment and merging the learning data into a single database
## PART 2 : handling missing data & sanity checks
######################################################################################################

#Setting the working directory
setwd("C:/Users/sineo/Documents/GitHub/MLGroup3/Projet/project-3/project-3-files")


# Packages used
library(tidyr)
library(readr)
library(dplyr)

###################################################################################################
## PART 1 : setting the working environment and merging the learning data into a single database ##
###################################################################################################

## Step 1 : Learning set into a single dataset

learn_dataset <- read.csv("project-3-files/learn_dataset.csv")
colnames(learn_dataset)

learn_dataset_club <- read.csv("project-3-files/learn_dataset_club.csv")
colnames(learn_dataset_club)

learn_dataset_employment_type <- read.csv("project-3-files/learn_dataset_employment_type.csv")
colnames(learn_dataset_employment_type)

learn_dataset_job <- read.csv("project-3-files/learn_dataset_job.csv")
colnames(learn_dataset_job)

learn_dataset_retired_former <- read.csv("project-3-files/learn_dataset_retired_former.csv")
colnames(learn_dataset_retired_former)

learn_dataset_retired_jobs <- read.csv("project-3-files/learn_dataset_retired_jobs.csv")
colnames(learn_dataset_retired_jobs)

# colnames are the same as those for currently working, adding _retired to not intervert
learn_dataset_retired_jobs <- learn_dataset_retired_jobs %>%
  rename_with(~ paste0(.x, "_retired"), .cols = -person_id)
colnames(learn_dataset_retired_jobs)

learn_dataset_retired_pension <- read.csv("project-3-files/learn_dataset_retired_pension.csv")
colnames(learn_dataset_retired_pension)


learning_set_merged <- Reduce(
  function(x, y) merge(x, y, by = "person_id", all = TRUE),
  list(
    learn_dataset,
    learn_dataset_club,
    learn_dataset_employment_type,
    learn_dataset_job,
    learn_dataset_retired_former,
    learn_dataset_retired_jobs,
    learn_dataset_retired_pension
  )
)

write.csv(learning_set_merged, "learning_set_merged.csv", row.names = FALSE)

# Checking we don't have doubles 

names(learning_set_merged)

similar_cols <- tibble(column = colnames(learning_set_merged)) %>%
  mutate(base_name = sub("(_retired|\\.x|\\.y)$", "", column)) %>%
  group_by(base_name) %>%
  filter(n() > 1) %>%
  ungroup() %>%
  arrange(base_name)

print(similar_cols, n = Inf)

## Missing data and odd descriptive statistics

learning_set_merged %>%
  mutate(across(where(is.character), as.factor)) %>%
  summary()

na_summary <- learning_set_merged %>%
  summarise(across(
    everything(),
    list(
      type     = ~ class(.x)[1],
      n_na     = ~ sum(is.na(.x)),
      pct_na   = ~ round(100 * mean(is.na(.x)), 1),
      n_unique = ~ n_distinct(.x, na.rm = TRUE)
    ),
    .names = "{.col}__{.fn}"
  )) %>%
  pivot_longer(
    everything(),
    names_to = c("column", ".value"),
    names_sep = "__"
  ) %>%
  arrange(desc(n_na))

print(na_summary, n = Inf)
write.csv(na_summary, "na_summary.csv")

# We have many missing variables from additional datasets.

####################################################
## PART 2 : handling missing data & sanity checks ##
####################################################

## Sanity checks

# INSEE code
learning_set_merged$insee_code
# INSEE codes have the right format

# Coherence among individual characteristics
d <- learning_set_merged %>%
  mutate(
    retired      = !is.na(retirement_age),
    has_contract = !is.na(contract_type),
    has_salary   = !is.na(salary)
  )

# Row-level flags
flags <- d %>%
  transmute(
    person_id,
    child_with_job    = age < 14 & has_contract,
    salary_no_job     = has_salary & !has_contract,
    bad_salary        = has_salary & salary <= 0,
    bad_hours         = !is.na(working_hours) & (working_hours <= 0 | working_hours > 3000),
    retired_too_young = retired & retirement_age < 40,
    retired_after_age = retired & retirement_age > age,
    pension_not_ret   = !is.na(retirement_pay) & !retired,
    retired_salary    = retired & has_salary,
    student_retired   = is_student & retired
  ) %>%
  mutate(across(-person_id, ~ coalesce(.x, FALSE)))

colSums(flags[-1])

# We have 27 retired students ! (working on it below)
# Merging d and flags

flags %>% count(person_id) %>% filter(n > 1)

d <- d %>%
  left_join(flags, by = "person_id")

# Checking what is happening with retired students in d
retired_students <- d %>%
  filter(student_retired == TRUE) %>%
  summarize(
    n = n(),
    mean_age = mean(age, na.rm = TRUE),
    sd_age = sd(age, na.rm = TRUE),
    median_age = median(age, na.rm = TRUE),
    min_age = min(age, na.rm = TRUE),
    max_age = max(age, na.rm = TRUE),
    n_missing_age = sum(is.na(age))
  )

print(retired_students)
# Minimum age is 62, and informations in retired datasets. 
# HERE : We will need subsample to see whether retired going back to school 
# left as is is bad for predictions, or if we should include then in retired (or students)
# only.


## Contract lenght (guessing P = permanent job) (TOUJOURS EN COURS)


# Inspect target distribution and contract / working-condition cross-tabs
learning_set_merged %>%
  count(target, sort = TRUE)

learning_set_merged %>%
  count(contract_type, working_conditions, sort = TRUE)

learning_set_merged %>%
  count(contract_type_retired, working_conditions_retired, sort = TRUE)

learning_set_merged %>%
  count(activity_type, employment_type, contract_type, working_conditions, sort = TRUE)

# Flag rows with contract / working-condition incoherences

contract_issues <- learning_set_merged %>%
  mutate(
    wc_clean  = toupper(trimws(as.character(working_conditions))),
    ct_clean  = toupper(trimws(as.character(contract_type))),
    wcr_clean = toupper(trimws(as.character(working_conditions_retired))),
    ctr_clean = toupper(trimws(as.character(contract_type_retired))),
    issue_unexpected_wc = !is.na(wc_clean) & wc_clean != "" & !wc_clean %in% c("C", "P"),
    issue_unexpected_ct = !is.na(ct_clean) & ct_clean != "" & !ct_clean %in% c("C", "P", "CDD", "CDI"),
    issue_all_missing   = (is.na(wc_clean) | wc_clean == "") &
      (is.na(ct_clean) | ct_clean == "") &
      (is.na(wcr_clean) | wcr_clean == "") &
      (is.na(ctr_clean) | ctr_clean == ""),
    issue_active_retired_conflict = ((!is.na(wc_clean) & wc_clean != "") | (!is.na(ct_clean) & ct_clean != "")) &
      ((!is.na(wcr_clean) & wcr_clean != "") | (!is.na(ctr_clean) & ctr_clean != ""))
  ) %>%
  filter(
    issue_unexpected_wc |
      issue_unexpected_ct |
      issue_all_missing |
      issue_active_retired_conflict
  ) %>%
  select(
    person_id, activity_type, employment_type, target,
    contract_type, working_conditions,
    contract_type_retired, working_conditions_retired,
    starts_with("issue_")
  )

print(contract_issues)

# Reconcile and standardize contract length
learning_set_merged_clean <- learning_set_merged %>%
  mutate(
    wc_norm  = na_if(toupper(trimws(as.character(working_conditions))), ""),
    ct_norm  = na_if(toupper(trimws(as.character(contract_type))), ""),
    wcr_norm = na_if(toupper(trimws(as.character(working_conditions_retired))), ""),
    ctr_norm = na_if(toupper(trimws(as.character(contract_type_retired))), ""),
    
    active_contract_raw  = coalesce(ct_norm, wc_norm),
    retired_contract_raw = coalesce(ctr_norm, wcr_norm),
    
    contract_length_clean = case_when(
      active_contract_raw %in% c("P", "CDI") ~ "CDI",
      active_contract_raw %in% c("C", "CDD") ~ "CDD",
      is.na(active_contract_raw) & retired_contract_raw %in% c("P", "CDI") ~ "CDI_retired",
      is.na(active_contract_raw) & retired_contract_raw %in% c("C", "CDD") ~ "CDD_retired",
      is.na(active_contract_raw) & is.na(retired_contract_raw) ~ "Missing",
      TRUE ~ "Other_incoherent"
    ),
    
    contract_conflict_flag = case_when(
      !is.na(wc_norm) & !is.na(ct_norm) & wc_norm != ct_norm ~ "active_mismatch",
      (!is.na(wc_norm) | !is.na(ct_norm)) &
        (!is.na(wcr_norm) | !is.na(ctr_norm)) ~ "active_and_retired_both_present",
      TRUE ~ "ok"
    )
  ) %>%
  select(-wc_norm, -ct_norm, -wcr_norm, -ctr_norm, -active_contract_raw, -retired_contract_raw)

# Check character target distribution across cleaned contract categories
learning_set_merged_clean %>%
  count(contract_length_clean, contract_conflict_flag, target, name = "n")

target_props <- learning_set_merged_clean %>%
  filter(!is.na(target)) %>%
  count(contract_length_clean, target, name = "n") %>%
  group_by(contract_length_clean) %>%
  mutate(prop = n / sum(n)) %>%
  ungroup()

print(target_props)

# Chi-square test on non-missing cleaned categories (if target has >= 2 levels)
tab <- learning_set_merged_clean %>%
  filter(
    contract_length_clean %in% c("CDI", "CDD", "CDI_retired", "CDD_retired"),
    !is.na(target)
  ) %>%
  with(table(contract_length_clean, target))

print(tab)
if (nrow(tab) > 1 && ncol(tab) > 1) {
  print(chisq.test(tab))
}

# Retired students summary (all columns, not collapsed by empty summarize())
retired_students <- learning_set_merged_clean %>%
  filter(activity_type == "retired" & is_student == TRUE) # adjust if your dataset already has student_retired

summary(retired_students)
glimpse(retired_students)

# Check whether all *_retired columns being NA relates to target
retired_cols <- grep("_retired$", names(learning_set_merged_clean), value = TRUE)

retired_na_check <- learning_set_merged_clean %>%
  mutate(all_retired_na = if_all(all_of(retired_cols), is.na))

retired_na_check %>%
  count(all_retired_na, target, name = "n")

tab_retired_na <- with(retired_na_check, table(all_retired_na, target, useNA = "ifany"))
print(tab_retired_na)
if (nrow(tab_retired_na) > 1 && ncol(tab_retired_na) > 1) {
  print(chisq.test(table(retired_na_check$all_retired_na, retired_na_check$target)))
}


## Missing data. EN COURS : filtrer les missing values qui sont normales pour ne corriger que les anomalies

## Applied to working individuals only (is_student == 0)
# Salary, working_conditions, job_category, , economic_sector, working_hours
# job_department


## Applied to working and employed individuals only (contract_type == "CDI" | "CDD")
# employee_count, employer_type



## Applied to the retired only
# retirement_pay, former_department, former_occupation_42, former_employment_type
# retirement_age

