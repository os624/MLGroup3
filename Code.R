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
library(utf8)
#install.packages("utf8", repos = "https://cloud.r-project.org")

###################################################################################################
## PART 1 : setting the working environment and merging the learning data into a single database ##
###################################################################################################

## Step 1 : Learning set into a single dataset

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

## Step 2 : Learning set complemented with additional socio-economic information : 
names(learning_set_merged)
#list of variables present in two columns (but the only difference is .x or .y in the end)
#job_department, contract_type, working_hours,job_description,employer_type,job_category,employee_count, economic_sector,working_conditions
#possible explanation : in some cases, it correspond to the value we want to predict (.y) and in other cases, it is used as metaparameter to predict something else (.x)
#methodological choice : When there are additional information in the file, a merge is done to have them all in the same learning set. For the labels, the modalities are also renamed instead of having the different codes

#a)merge done with insee_code (city_adm.csv, city_loc.csv, city_pop.csv)
city_adm <- read.csv("city_adm.csv")
city_loc <- read.csv("city_loc.csv")
city_pop <- read.csv("city_pop.csv")
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "insee_code", all = TRUE),
  list(
    learning_set_merged,city_pop, city_loc, city_adm
  )
)

#b)changing labels for activity_type using code_activity_type.csv
code_activity_type <- read.csv("code_activity_type.csv")
learning_set_complete$activity_type <- factor(learning_set_complete$activity_type,levels=code_activity_type$Code,labels=code_activity_type$Libellé)

#c)merge done with club(code_club.csv)
code_club <- read.csv("code_club.csv")
names(code_club)[names(code_club)=="Code"] <- "club"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "club", all = TRUE),
  list(
    learning_set_complete,code_club
  )
)

#d)changing labels for contract_type.x and contract_type.y using code_contract_type.csv
code_contract_type <- read.csv("code_contract_type.csv")
learning_set_complete$contract_type.x <- factor(learning_set_complete$contract_type.x,levels=code_contract_type$Code,labels=code_contract_type$Libellé)
learning_set_complete$contract_type.y <- factor(learning_set_complete$contract_type.y,levels=code_contract_type$Code,labels=code_contract_type$Libellé)

#e)changing labels for economic_sector.x and economic_sector.y using code_economic_sector.csv
code_economic_sector <- read.csv("code_economic_sector.csv")
learning_set_complete$economic_sector.x <- factor(learning_set_complete$economic_sector.x,levels=code_economic_sector$Code,labels=code_economic_sector$Libellé)
learning_set_complete$economic_sector.y <- factor(learning_set_complete$economic_sector.y,levels=code_economic_sector$Code,labels=code_economic_sector$Libellé)

#f)changing labels for employee_count.x and employee_count.y using code_employee_count.csv
code_employee_count <- read.csv("code_employee_count.csv")
learning_set_complete$employee_count.x <- factor(learning_set_complete$employee_count.x,levels=code_employee_count$Code,labels=code_employee_count$Libellé)
learning_set_complete$employee_count.y <- factor(learning_set_complete$employee_count.y,levels=code_employee_count$Code,labels=code_employee_count$Libellé)

#g)changing labels for employer_type.x and employer_type.y using code_employer_type.csv
code_employer_type <- read.csv("code_employer_type.csv")
learning_set_complete$employer_type.x <- factor(learning_set_complete$employer_type.x,levels=code_employer_type$Code,labels=code_employer_type$Libellé)
learning_set_complete$employer_type.y <- factor(learning_set_complete$employer_type.y,levels=code_employer_type$Code,labels=code_employer_type$Libellé)

#h)changing labels for employment_type using code_employment_type.csv
code_employment_type <- read.csv("code_employment_type.csv")
learning_set_complete$employment_type <- factor(learning_set_complete$employment_type,levels=code_employment_type$Code,labels=code_employment_type$Libellé)

#i)changing labels for highest_diploma using code_highest_diploma.csv
code_highest_diploma <- read.csv("code_highest_diploma.csv")
learning_set_complete$highest_diploma <- factor(learning_set_complete$highest_diploma,levels=code_highest_diploma$Code,labels=code_highest_diploma$Libellé)

#j)changing labels for household_type using code_household_type.csv
code_household_type <- read.csv("code_household_type.csv")
learning_set_complete$household_type <- factor(learning_set_complete$household_type,levels=code_household_type$Code,labels=code_household_type$Libellé)

#k)changing labels for job_category.x and job_category.y using code_job_category.csv
code_job_category <- read.csv("code_job_category.csv")
learning_set_complete$job_category.x <- factor(learning_set_complete$job_category.x,levels=code_job_category$Code,labels=code_job_category$Libellé)
learning_set_complete$job_category.y <- factor(learning_set_complete$job_category.y,levels=code_job_category$Code,labels=code_job_category$Libellé)

#l)changing labels and merge for job_description.x and job.description.y using code_job_description.csv, code_job_description_map.csv, code_job_description_n1.csv and code_job_description_n2.csv
code_job_description <- read.csv("code_job_description.csv")
code_job_description_map <- read.csv("code_job_description_map.csv")
code_job_description_n1 <- read.csv("code_job_description_n1.csv")
code_job_description_n2 <- read.csv("code_job_description_n2.csv")
code_job_description_map$N1 <- factor(code_job_description_map$N1,levels=code_job_description_n1$Code,labels=code_job_description_n1$Libellé)
code_job_description_map$N2 <- factor(code_job_description_map$N2,levels=code_job_description_n2$Code,labels=code_job_description_n2$Libellé)
code_job_description_map$N3 <- factor(code_job_description_map$N3,levels=code_job_description$Code,labels=code_job_description$Libellé)
learning_set_complete$job_description.x <- factor(learning_set_complete$job_description.x,levels=code_job_description$Code,labels=code_job_description$Libellé)
learning_set_complete$job_description.y <- factor(learning_set_complete$job_description.y,levels=code_job_description$Code,labels=code_job_description$Libellé)

# merge the additional information for job_description.x
code_job_description.x_map <- code_job_description_map
names(code_job_description.x_map) <- c("job_description.x", "N2.x", "N1.x")
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "job_description.x", all = TRUE),
  list(
    learning_set_complete,code_job_description.x_map
  )
)

#merge the additional information for job_description.y
code_job_description.y_map <-code_job_description_map
names(code_job_description.y_map) <- c("job_description.y", "N2.y", "N1.y")
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "job_description.y", all = TRUE),
  list(
    learning_set_complete,code_job_description.y_map
  )
)

#m)changing labels for occupation_42 and former_occupation_42 using code_occupation_42.csv

#n)merge done with working_condition(code_working_conditions.csv)
#o)merge done with job_department and former_department (departments.csv, regions.csv)

learning_set_complete <- learning_set_complete[!(learning_set_complete$person_id %in% NA), ] #to remove the lines were there is no individual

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

