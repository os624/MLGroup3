######################################################################################################
## Machine learning - Group 3
## Lydie LAZURE & Orélia SINE
## In this file :
## PART I : setting the working environment and merging the learning data into a single database
## PART 2 : handling missing data & sanity checks
######################################################################################################

# Packages used

library(tidyr)
library(readr)
library(dplyr)
install.packages("utf8", repos = "https://cloud.r-project.org")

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


##Learning set complemented with additional socio-economic information : rename first the columns of the different datasets with the name on the learning set (to be used for the merge), before doing it. The names of the corresponding files are each time in parentheses. The label columns are also renamed in the same format as the merging key to avoid confusion
names(learning_set_merged)
##list of variables present in two columns (but the only difference is .x or .y in the end)
#job_department, contract_type, working_hours,job_description,employer_type,job_category,employee_count, economic_sector,working_conditions
#possible explanation : in some cases, it correspond to the value we want to predict (.y) and in other cases, it is used as metaparameter to predict something else (.x)
#methodological choice : realize two merges, to have each time the correct associated label ?

#a)merge done with insee_code (city_admin.csv, city_loc.csv, city_pop.csv)
#b)merge done with activity_type (code_activity_type.csv)
#c)merge done with club(code_club.csv)
#d)merge done with contract_type.x (code_contract_type.csv)
#e)merge done with economic_sector.y(code_economic_sector.csv)
#f)merge done with employee_count.y(code_employee_count.csv)
#g)merge done with employer_type.y(code_employer_type.csv)
#h)merge done with employment_type (code_employment_type.csv)
#i)merge done with highest_diploma (code_highest_diploma.csv)
#j)merge done with household_type(code_household_type.csv)
#k)merge done with job_category.x(code_job_category.csv)
#l)merge done with job_description (code_job_description.csv)
#m)merge done with



learning_set_merged_complete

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
learning_set_merged$insee_code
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

