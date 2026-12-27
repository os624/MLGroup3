######################################################################################################
## Machine learning - Group 3
## Lydie LAZURE & Orélia SINE
## In this file :
## PART I : setting the working environment and merging the learning data and labels descriptions into a single database
## PART I : setting the working environment and merging the learning data into a single database
## PART 2 : handling missing data & sanity checks
######################################################################################################

#Setting the working directory
setwd("C:/Users/sineo/Documents/GitHub/MLGroup3/Projet/project-3/project-3-files")

# Packages used
library(tidyr)
library(readr)
library(dplyr)
install.packages("tinytex")
tinytex::install_tinytex()
library(stringr)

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

## Learning set complemented with additional socio-economic information : 
names(learning_set_merged)
#list of variables present in two columns (but the only difference is that one refer to the non-retired and the other refer to the retired)
#job_department, contract_type, working_hours,job_description,employer_type,job_category,employee_count, economic_sector,working_conditions
#methodological choice : When there are additional information in the file, a merge is done to have them all in the same learning set. 
# For the labels, the modalities are also renamed instead of having the different codes

# a) merge done with insee_code (city_adm.csv, city_loc.csv, city_pop.csv)

# INSEE code sanity check
learning_set_merged$insee_code
# INSEE codes have the right format

city_adm <- read.csv("project-3-files/city_adm.csv")
city_loc <- read.csv("project-3-files/city_loc.csv")
city_pop <- read.csv("project-3-files/city_pop.csv")
names(city_adm)[names(city_adm) == "department"] <- "department_adm"
names(city_adm)[names(city_adm) == "Nom.de.la.commune"] <- "city_name_adm"
names(city_adm)[names(city_adm) == "city_type"] <- "city_type_adm"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "insee_code", all = TRUE),
  list(
    learning_set_merged,city_pop, city_loc, city_adm
  )
)
# b) changing labels for departments and regions for job_department, job_department_retired 
# and former_department_retired using departments.csv and regions.csv

departments <- read.csv("project-3-files/departments.csv")
regions <- read.csv("project-3-files/regions.csv")
names(regions)[names(regions) == "Nom.de.la.région"] <- "Libellé_region"
names(departments)[names(departments) == "Nom.du.département"] <- "Libellé_department"
departments$region <- factor(departments$region,levels=regions$region,labels=regions$Libellé_region)

# merge and change labels for job_department
job_department_complete <- departments
names(job_department_complete)[names(job_department_complete) == "department"] <- "job_department"
names(job_department_complete)[names(job_department_complete) == "region"] <- "job_region"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "job_department", all = TRUE),
  list(
    learning_set_complete,job_department_complete
  )
)
learning_set_complete$job_department <- NULL ##to remove the column with the department code and only keep the one with the name(which will be the new job_department variable)
names(learning_set_complete)[names(learning_set_complete) == "Libellé_department"] <- "job_department"

#merge and change labels for former_department_retired
former_department_retired_complete <- departments
names(former_department_retired_complete)[names(former_department_retired_complete) == "department"] <- "former_department_retired"
names(former_department_retired_complete)[names(former_department_retired_complete) == "region"] <- "former_region_retired"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "former_department_retired", all = TRUE),
  list(
    learning_set_complete,former_department_retired_complete
  )
)
learning_set_complete$former_department_retired <- NULL ##to remove the column with the department code and only keep the one with the name(which will be the new former_department_retired variable)
names(learning_set_complete)[names(learning_set_complete) == "Libellé_department"] <- "former_department_retired"

# merge and change labels for job_department_retired
job_department_retired_complete <- departments
names(job_department_retired_complete)[names(job_department_retired_complete) == "department"] <- "job_department_retired"
names(job_department_retired_complete)[names(job_department_retired_complete) == "region"] <- "job_region_retired"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "job_department_retired", all = TRUE),
  list(
    learning_set_complete,job_department_retired_complete
  )
)
learning_set_complete$job_department_retired <- NULL ##to remove the column with the department code and only keep the one with the name(which will be the new job_department_retired variable)
names(learning_set_complete)[names(learning_set_complete) == "Libellé_department"] <- "job_department_retired"

# c) changing labels for activity_type using code_activity_type.csv
code_activity_type <- read.csv("project-3-files/code_activity_type.csv")
learning_set_complete$activity_type <- factor(learning_set_complete$activity_type,levels=code_activity_type$Code,labels=code_activity_type$Libellé)

# d) merge done with club(code_club.csv)
code_club <- read.csv("project-3-files/code_club.csv")
names(code_club)[names(code_club)=="Code"] <- "club"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "club", all = TRUE),
  list(
    learning_set_complete,code_club
  )
)
names(learning_set_complete)[names(learning_set_complete)=="Nom.fédération"] <- "federation_name"
names(learning_set_complete)[names(learning_set_complete)=="Catégorie"] <- "category"
names(learning_set_complete)[names(learning_set_complete)=="Nom.catégorie"] <- "category_name"

# e) changing labels for contract_type and contract_type_retired using code_contract_type.csv
code_contract_type <- read.csv("project-3-files/code_contract_type.csv")
learning_set_complete$contract_type <- factor(learning_set_complete$contract_type,levels=code_contract_type$Code,labels=code_contract_type$Libellé)
learning_set_complete$contract_type_retired <- factor(learning_set_complete$contract_type_retired,levels=code_contract_type$Code,labels=code_contract_type$Libellé)

# f) changing labels for economic_sector and economic_sector_retired using code_economic_sector.csv
code_economic_sector <- read.csv("project-3-files/code_economic_sector.csv")
learning_set_complete$economic_sector <- factor(learning_set_complete$economic_sector,levels=code_economic_sector$Code,labels=code_economic_sector$Libellé)
learning_set_complete$economic_sector_retired <- factor(learning_set_complete$economic_sector_retired,levels=code_economic_sector$Code,labels=code_economic_sector$Libellé)

# g) changing labels for employee_count and employee_count_retired using code_employee_count.csv
code_employee_count <- read.csv("project-3-files/code_employee_count.csv")
learning_set_complete$employee_count <- factor(learning_set_complete$employee_count,levels=code_employee_count$Code,labels=code_employee_count$Libellé)
learning_set_complete$employee_count_retired <- factor(learning_set_complete$employee_count_retired,levels=code_employee_count$Code,labels=code_employee_count$Libellé)

# h) changing labels for employer_type and employer_type_retired using code_employer_type.csv
code_employer_type <- read.csv("project-3-files/code_employer_type.csv")
learning_set_complete$employer_type <- factor(learning_set_complete$employer_type,levels=code_employer_type$Code,labels=code_employer_type$Libellé)
learning_set_complete$employer_type_retired <- factor(learning_set_complete$employer_type_retired,levels=code_employer_type$Code,labels=code_employer_type$Libellé)

# i) changing labels for employment_type using code_employment_type.csv
code_employment_type <- read.csv("project-3-files/code_employment_type.csv")
learning_set_complete$employment_type <- factor(learning_set_complete$employment_type,levels=code_employment_type$Code,labels=code_employment_type$Libellé)

# j) changing labels for highest_diploma using code_highest_diploma.csv
code_highest_diploma <- read.csv("project-3-files/code_highest_diploma.csv")
learning_set_complete$highest_diploma <- factor(learning_set_complete$highest_diploma,levels=code_highest_diploma$Code,labels=code_highest_diploma$Libellé)

# k) changing labels for household_type using code_household_type.csv
code_household_type <- read.csv("project-3-files/code_household_type.csv")
learning_set_complete$household_type <- factor(learning_set_complete$household_type,levels=code_household_type$Code,labels=code_household_type$Libellé)

# l) changing labels for job_category and job_category_retired using code_job_category.csv
code_job_category <- read.csv("project-3-files/code_job_category.csv")
learning_set_complete$job_category <- factor(learning_set_complete$job_category,levels=code_job_category$Code,labels=code_job_category$Libellé)
learning_set_complete$job_category_retired <- factor(learning_set_complete$job_category_retired,levels=code_job_category$Code,labels=code_job_category$Libellé)

# m) changing labels and merge for job_description and 
# job.description_retired using code_job_description.csv, code_job_description_map.csv, code_job_description_n1.csv and code_job_description_n2.csv

code_job_description <- read.csv("project-3-files/code_job_description.csv")
code_job_description_map <- read.csv("project-3-files/code_job_description_map.csv")
code_job_description_n1 <- read.csv("project-3-files/code_job_description_n1.csv")
code_job_description_n2 <- read.csv("project-3-files/code_job_description_n2.csv")

code_job_description_map$N1 <- factor(code_job_description_map$N1,levels=code_job_description_n1$Code,labels=code_job_description_n1$Libellé)
code_job_description_map$N2 <- factor(code_job_description_map$N2,levels=code_job_description_n2$Code,labels=code_job_description_n2$Libellé)
code_job_description_map$N3 <- factor(code_job_description_map$N3,levels=code_job_description$Code,labels=code_job_description$Libellé)
learning_set_complete$job_description <- factor(learning_set_complete$job_description,levels=code_job_description$Code,labels=code_job_description$Libellé)
learning_set_complete$job_description_retired <- factor(learning_set_complete$job_description_retired,levels=code_job_description$Code,labels=code_job_description$Libellé)

# merge the additional information for job_description_retired
code_job_description_retired_map <-code_job_description_map
names(code_job_description_retired_map) <- c("job_description_retired", "N2_retired", "N1_retired")
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "job_description_retired", all = TRUE),
  list(
    learning_set_complete,code_job_description_retired_map
  )
)

# merge the additional information for job_description
names(code_job_description_map) <- c("job_description", "N2", "N1")
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "job_description", all = TRUE),
  list(
    learning_set_complete,code_job_description_map
  )
)

# n) changing labels for occupation_42 and former_occupation_42 using code_occupation_42.csv
code_occupation_42 <- read.csv("project-3-files/code_occupation_42.csv")
learning_set_complete$occupation_42 <- factor(learning_set_complete$occupation_42,levels=code_occupation_42$Code,labels=code_occupation_42$Libellé)
learning_set_complete$former_occupation_42 <- factor(learning_set_complete$former_occupation_42,levels=code_occupation_42$Code,labels=code_occupation_42$Libellé)

# o) changing labels for working_conditions and working_conditions_retired using code_working_conditions.csv
code_working_conditions <- read.csv("project-3-files/code_working_conditions.csv")
learning_set_complete$working_conditions <- factor(learning_set_complete$working_conditions,levels=code_working_conditions$Code,labels=code_working_conditions$Libellé)
learning_set_complete$working_conditions_retired <- factor(learning_set_complete$working_conditions_retired,levels=code_working_conditions$Code,labels=code_working_conditions$Libellé)

names(learning_set_complete)

## Removal of the lines were there is no individual_id (which were added after the merges)
learning_set_complete <- learning_set_complete[!(learning_set_complete$person_id %in% NA), ]
## Step 3 Missing data and odd descriptive statistics
write.csv(learning_set_complete, "learning_set_complete.csv", row.names = FALSE)

####################################################
## PART 2 : handling missing data & sanity checks ##
####################################################
## Missing data and odd descriptive statistics

learning_set_complete %>%
  mutate(across(where(is.character), as.factor)) %>%
  summary()

na_summary <- learning_set_complete %>%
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
write.csv(na_summary, "na_summary_learning_set_complete.csv")

# We have many missing variables from additional datasets.

###############################################
# Coherence among individual characteristics ##
###############################################

d <- learning_set_complete %>%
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

########################################################
# We have 27 retired students ! (working on it below) ##
########################################################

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
# left as this is bad for predictions, or if we should include then in retired (or students)
# only.

##################
## Départements ##
##################

#verification for matching values for department : does department_adm correspond to job_department ? former_department_retired ? or job_department_retired ? [to be finished]
job_department <- as.character(learning_set_complete$job_department)
department_adm <- as.character(learning_set_complete$department_adm)

identical_d <- (job_department == department_adm) %in% TRUE | (is.na(job_department) & is.na(department_adm))

all(identical_d)     # TRUE if all the values are the same for all the lines
sum(!identical_d)    # number of differences
learning_set_complete[!identical_d, c("job_department", "department_adm")]   # if the lines are not the same


#########################################
## Contract length (TOUJOURS EN COURS) ##
#########################################

# Check person_id uniqueness & missingness across the full dataset
person_id_overview <- learning_set_complete %>%
  summarise(
    total_rows          = n(),
    n_distinct_id       = n_distinct(person_id, na.rm = TRUE),
    n_na_id             = sum(is.na(person_id)),
    n_blank_id          = sum(!is.na(person_id) & trimws(as.character(person_id)) == ""),
    n_duplicate_rows    = total_rows - n_distinct_id - n_na_id
  )

print(as.data.frame(person_id_overview), row.names = FALSE)

# Inspect person_id specifically inside contract_issues (duplicates + issue counts per person)
issues_by_person <- contract_issues %>%
  group_by(person_id) %>%
  summarise(
    n_flagged_rows = n(),
    n_distinct_et  = n_distinct(employment_type, na.rm = TRUE),
    n_distinct_ct  = n_distinct(contract_type, na.rm = TRUE),
    across(starts_with("issue_"), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(desc(n_flagged_rows), person_id)

print(as.data.frame(issues_by_person), row.names = FALSE)

## Missing data. EN COURS : filtrer les missing values qui sont normales pour ne corriger que les anomalies

## Applied to working individuals only (is_student == 0)
# Salary, working_conditions, job_category, , economic_sector, working_hours
# job_department


## Applied to working and employed individuals only (contract_type == "CDI" | "CDD")
# employee_count, employer_type



## Applied to the retired only
# retirement_pay, former_department, former_occupation_42, former_employment_type
# retirement_age

