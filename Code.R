######################################################################################################
## Machine learning - Group 3
## Lydie LAZURE & Orélia SINE
## In this file :
## PART I : setting the working environment and merging the learning data into a single database
## PART 2 : handling missing data & sanity checks
##
######################################################################################################

# Packages used

library(tidyr)
library(readr)
library(dplyr)

###################################################################################################
## PART 1 : setting the working environment and merging the learning data into a single database ##
###################################################################################################

## Learning set into a single dataset

learn_dataset <- read.csv("project-3-files/learn_dataset.csv")
learn_dataset_club <- read.csv("project-3-files/learn_dataset_club.csv")
learn_dataset_employment_type <- read.csv("project-3-files/learn_dataset_employment_type.csv")
learn_dataset_job <- read.csv("project-3-files/learn_dataset_job.csv")
learn_dataset_retired_former <- read.csv("project-3-files/learn_dataset_retired_former.csv")
learn_dataset_retired_jobs <- read.csv("project-3-files/learn_dataset_retired_jobs.csv")
learn_dataset_retired_pension <- read.csv("project-3-files/learn_dataset_retired_pension.csv")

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

## Data cleaning checks

# Quality of the merge
colnames(learning_set_merged)
# conflicting columns : cleaning additional columns
df <- learning_set_merged
vars <- sub("\\.x$", "", grep("\\.x$", names(df), value = TRUE))

for (v in vars) {
  x <- df[[paste0(v, ".x")]]
  y <- df[[paste0(v, ".y")]]
  if (is.factor(x)) x <- as.character(x)
  if (is.factor(y)) y <- as.character(y)
  
  conflicts <- sum(!is.na(x) & !is.na(y) & x != y)
  
  if (conflicts == 0) {
    x[is.na(x)] <- y[is.na(x)]
    df[[v]] <- x
    df[[paste0(v, ".x")]] <- NULL
    df[[paste0(v, ".y")]] <- NULL
  } else {
    message(v, ": ", conflicts, " conflicting rows, left unchanged")
  }
}

learning_set_merged <- df
names(learning_set_merged)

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

####################################################
## PART 2 : handling missing data & sanity checks ##
####################################################

## Sanity checks

# INSEE code
summarize(learning_set_merged$insee_code)
# INSEE codes have the right format

# Claude suggestions (to complement and check)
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

# 5. Distributions by contract type
d %>%
  group_by(contract_type) %>%
  summarise(
    n            = n(),
    median_hours = median(working_hours, na.rm = TRUE),
    min_salary   = if (all(is.na(salary))) NA else min(salary, na.rm = TRUE),
    med_salary   = median(salary, na.rm = TRUE),
    max_salary   = if (all(is.na(salary))) NA else max(salary, na.rm = TRUE)
  )

# fin des suggestions Claude, à compléter par corrections dans le dataset

# Contract lenght (guessing P = permanent job)

c <- learning_set_merged %>%
  transmute(
    person_id,
    CDD_check = (working_conditions == "C"),
    CDI_check = (working_conditions == "P")
  ) %>%
  filter(
    CDD_check == FALSE | CDI_check == FALSE
  )

print(c)
## en cours => les mignes du pritn à corriger en fonction



## Missing data. EN COURS : filtrer les missing values qui sont normales pour ne corriger que les anomalies

## Applied to working individuals only (is_student == 0)
# Salary, working_conditions, job_category, , economic_sector, working_hours
# job_department


## Applied to working and employed individuals only (contract_type == "CDI" | "CDD")
# employee_count, employer_type



## Applied to the retired only
# retirement_pay, former_department, former_occupation_42, former_employment_type
# retirement_age

