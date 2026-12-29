##################################################################################################################
## Machine learning - Group 3
## Lydie LAZURE & Orélia SINE
## In this file :
## PART 0 : Setting the working environment
## PART 1: Merging the learning data into a single database and creation of a glossary with the labels
## PART 2 : Sanity checks
## PART 3 : Handling missing data
##################################################################################################################

######################################################
## PART 0 : setting the working environment ##
######################################################

#Setting the working directory
#setwd("C:/Users/sineo/Documents/GitHub/MLGroup3/Projet/project-3")

# Packages used
library(tidyr)
library(readr)
library(dplyr)
#install.packages("tinytex")
#tinytex::install_tinytex()
library(stringr)
library(forcats)
#install.packages("rsample")
library(rsample)
library(recipes)
library(knitr)

##########################################################################################################
## PART 1 : Merging the learning data into a single database and creation of a glossary with the labels ##
##########################################################################################################

## 1.1 - MERGE OF THE LEARNING SET INTO A SINGLE DATASET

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

## 1.2 - LEARNING SET COMPLEMENTED WITH ADDITIONAL SOCIO-ECONOMIC INFORMATION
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
# b) merge for job_department, job_department_retired and former_department_retired using departments.csv and regions.csv

departments <- read.csv("project-3-files/departments.csv")
regions <- read.csv("project-3-files/regions.csv")
names(regions)[names(regions) == "Nom.de.la.région"] <- "region_name"
names(departments)[names(departments) == "Nom.du.département"] <- "department_name"

# merge using job_department
job_department_complete <- departments
names(job_department_complete)[names(job_department_complete) == "department"] <- "job_department"
names(job_department_complete)[names(job_department_complete) == "region"] <- "job_region"
names(job_department_complete)[names(job_department_complete) == "department_name"] <- "job_department_name"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "job_department", all = TRUE),
  list(
    learning_set_complete,job_department_complete
  )
)
#merge for former_department_retired
former_department_retired_complete <- departments
names(former_department_retired_complete)[names(former_department_retired_complete) == "department"] <- "former_department_retired"
names(former_department_retired_complete)[names(former_department_retired_complete) == "region"] <- "former_region_retired"
names(former_department_retired_complete)[names(former_department_retired_complete) == "department_name"] <- "former_department_name_retired"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "former_department_retired", all = TRUE),
  list(
    learning_set_complete,former_department_retired_complete
  )
)

# merge for job_department_retired
job_department_retired_complete <- departments
names(job_department_retired_complete)[names(job_department_retired_complete) == "department"] <- "job_department_retired"
names(job_department_retired_complete)[names(job_department_retired_complete) == "region"] <- "job_region_retired"
names(job_department_retired_complete)[names(job_department_retired_complete) == "department_name"] <- "job_department_name_retired"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "job_department_retired", all = TRUE),
  list(
    learning_set_complete,job_department_retired_complete
  )
)

# c) merge done with club(code_club.csv)
code_club <- read.csv("project-3-files/code_club.csv")
names(code_club)[names(code_club)=="Code"] <- "club"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "club", all = TRUE),
  list(
    learning_set_complete,code_club
  )
)
names(learning_set_complete)[names(learning_set_complete)=="Nom.fédération"] <- "federation_name"
names(learning_set_complete)[names(learning_set_complete)=="Categorie"] <- "category"
names(learning_set_complete)[names(learning_set_complete)=="Nom.catégorie"] <- "category_name"

# d) merge for job_description and job.description_retired using code_job_description.csv, code_job_description_map.csv, code_job_description_n1.csv and code_job_description_n2.csv
code_job_description <- read.csv("project-3-files/glossary_sources/code_job_description.csv")
code_job_description_map <- read.csv("project-3-files/glossary_sources/code_job_description_map.csv")
code_job_description_n1 <- read.csv("project-3-files/glossary_sources/code_job_description_n1.csv")
code_job_description_n2 <- read.csv("project-3-files/glossary_sources/code_job_description_n2.csv")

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

#############################
## Departments and regions ##
#############################

#verification for matching values for department : does department_adm correspond to job_department ? former_department_retired ? or job_department_retired ? 
job_department <- as.character(learning_set_complete$job_department)
former_department_retired <- as.character(learning_set_complete$former_department_retired)
job_department_retired <- as.character(learning_set_complete$job_department_retired)
department_adm <- as.character(learning_set_complete$department_adm)

identical_department <- with(learning_set_complete,
                             (job_department == department_adm| former_department_retired == department_adm | job_department_retired == department_adm) %in% TRUE |
                               (is.na(job_department) & is.na(job_department_retired) & is.na(former_department_retired) & is.na(department_adm))
)
sum(identical_department)    # department_adm is identical to at least one of the 3 others department variables, or the 4 missing variables
sum(!identical_department)   # the other cases
table(identical_department)

identical_d <- (job_department == department_adm) %in% TRUE | (is.na(job_department) & is.na(department_adm))
####17669 cases where department_adm is different from one of the 3 types of departments and only 7355 where it is equal.Department_adm is related to the Insee code, i.e the code of the city of residence.
##We can make the hypothesis that people work /have worked at least in the region in which they live and thus create a new column region_adm in the learning_set_complete to make the imputations (this will be useful afterwards, when using different data for the predictive models)

# merge with department_adm
region_adm <- departments
region_adm$department_name <- NULL
names(region_adm)[names(region_adm) == "department"] <- "department_adm"
names(region_adm)[names(region_adm) == "region"] <- "region_adm"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "department_adm", all = TRUE),
  list(
    learning_set_complete,region_adm
  )
)
learning_set_complete <- learning_set_complete[!(learning_set_complete$person_id %in% NA), ]

names(learning_set_complete) #To check that all the merges went well and that there are no mistakes in the names
## Removal of the lines were there is no individual_id (which were added after the merges)
learning_set_complete <- learning_set_complete[!(learning_set_complete$person_id %in% NA), ]

## 1.3 - MISSING DATA AND ODD DESCRIPTIVE STATISTICS 
write.csv(learning_set_complete, "learning_set_complete.csv", row.names = FALSE)

## 1.4 - GLOSSARY WITH CORRESPONDING VARIABLES 
## modification of the names for regions.csv and department.csv

lines_region <- readLines("project-3-files/regions.csv")
lines_region[1] <- sub("Nom de la région", "Libellé", lines_region[1], fixed = TRUE)
lines_region[1] <- sub("region", "Code", lines_region[1], fixed = TRUE)
writeLines(lines_region,"project-3-files/regions_copie.csv")

lines_departments <- readLines("project-3-files/departments.csv")
lines_departments[1]<- sub("Nom du département", "Libellé", lines_departments[1], fixed = TRUE)
lines_departments[1] <- sub("department", "Code", lines_departments[1], fixed = TRUE)
writeLines(lines_departments,"project-3-files/departments_copie.csv")

## creation of the glossary

files <- list.files("glossary_sources", pattern = "\\.csv$", full.names = TRUE)
glossary <- lapply(files, read_csv, col_types = cols(.default = "c")) |>
  bind_rows() |>
  select(Code, Libellé) |>
  distinct() |>
  arrange(Code)

View(glossary)
write_excel_csv(glossary, "glossary.csv")

############################
## PART 2 : Sanity checks ##
############################

## 2.1 - IDENTIFICATION OF VARIABLES WITH MISSING DATA 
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

## 2.2 - IDENTIFICATION OF INCOHERENT CASES

self_emp_codes <- c("ce_2_1", "ce_2_2", "ce_2_3")
salaried_codes <- c("ce_1_1", "ce_1_2", "ce_1_3", "ce_1_4", "ce_1_5", "ce_1_6")
app_intern_et  <- c("ce_1_1", "ce_1_4")

d <- learning_set_complete %>%
  mutate(
    et_code        = str_to_lower(str_squish(as.character(employment_type))),
    ret_et_code    = str_to_lower(str_squish(as.character(former_employment_type))),
    act_code       = str_to_lower(str_squish(as.character(activity_type))),
    ct_code        = str_to_upper(str_squish(as.character(contract_type))),
    occ_code       = str_to_lower(str_squish(as.character(occupation_42))),
    
    retired        = !is.na(retirement_age) | !is.na(retirement_pay) | (act_code == "ta_2_1"),
    has_contract   = !is.na(contract_type),
    has_salary     = !is.na(salary),
    has_ret_ct     = !is.na(contract_type_retired),
    has_ret_wc     = !is.na(working_conditions_retired),
    has_ret_hours  = !is.na(working_hours_retired),
    has_former_et  = !is.na(ret_et_code),
    
    is_self_emp      = et_code %in% self_emp_codes,
    is_salaried_et   = et_code %in% salaried_codes,
    is_app_or_intern = (et_code %in% app_intern_et) | (ct_code == "APP"),
    is_former_self   = ret_et_code %in% self_emp_codes,
    is_active_act    = act_code == "ta_1_1",
    is_unemployed    = act_code == "ta_1_2",
    is_retired_act   = act_code == "ta_2_1",
    is_student_act   = act_code == "ta_2_2",
    is_child_act     = act_code == "ta_2_3",
    
    not_app_or_intern = coalesce(!is_app_or_intern, TRUE),
    not_csp_8_4       = coalesce(occ_code != "csp_8_4", TRUE)
  ) %>%
  add_count(person_id, name = "n_person_id")

flags <- d %>%
  transmute(
    person_id,
    
    # First checks
    child_with_job          = (age < 14 | is_child_act) & has_contract,
    salary_no_job           = has_salary & !has_contract & !is_self_emp,
    bad_salary              = has_salary & salary <= 0,
    bad_hours               = !is.na(working_hours) & (working_hours <= 0 | working_hours > 3000),
    retired_too_young       = retired & retirement_age < 40,
    retired_after_age       = retired & retirement_age > age,
    pension_not_ret         = !is.na(retirement_pay) & !retired,
    retired_salary          = retired & has_salary,
    student_retired         = (is_student | is_student_act) & retired,
    
    # Age & demographics
    bad_age                 = !is.na(age) & (age < 0 | age > 115),
    age_child_act_mismatch  = (!is.na(age) & age < 14 & !is_child_act) | (!is.na(age) & age >= 14 & is_child_act),
    student_too_old         = (is_student_act | (is_student & is_student_act)) & !is.na(age) & age > 35,
    student_flag_old_worker = is_student & is_active_act & !is.na(age) & age > 35 & not_app_or_intern,
    child_working_hours     = !is.na(age) & age < 14 & !is.na(working_hours) & working_hours > 0,
    
    # Active employment, contract & pay
    contract_no_et          = has_contract & is.na(et_code),
    active_no_et            = is_active_act & is.na(et_code),
    salaried_no_contract    = is_salaried_et & !has_contract,
    salary_self_emp_ct      = is_self_emp & has_contract,
    hours_no_job            = !is.na(working_hours) & working_hours > 0 & !has_contract & !is_self_emp,
    extreme_salary          = has_salary & not_app_or_intern & (salary < 200 | salary > 500000),
    emp_count_zero_or_neg   = !is.na(employee_count) & employee_count <= 0,
    job_desc_retired_active = !is.na(job_description_retired) & !retired,
    
    # Retirement & former-job consistency
    retired_no_age          = !is.na(retirement_pay) & is.na(retirement_age),
    retired_bad_pay         = !is.na(retirement_pay) & retirement_pay <= 0,
    retired_bad_hours       = has_ret_hours & (working_hours_retired <= 0 | working_hours_retired > 3000),
    retired_has_hours       = retired & has_ret_hours & working_hours_retired > 0 & !is_retired_act,
    retired_active_ct       = retired & has_contract,
    retired_has_et          = retired & !is.na(et_code),
    active_has_ret_ct       = !retired & (has_ret_ct | has_ret_wc),
    former_et_active_ct     = !retired & has_former_et & has_contract,
    former_et_self_ret_ct   = is_former_self & has_ret_ct,
    retired_no_former_et = retired & !has_former_et & !has_ret_ct &
      coalesce(!(occ_code %in% c("csp_8_5", "csp_8_6")), TRUE),
    retired_emp_cnt_bad     = !is.na(employee_count_retired) & employee_count_retired <= 0,
    
    # Activity vs status mismatches
    retired_flag_not_act    = (retired & !is_retired_act) | (is_retired_act & !retired),
    inactive_has_et         = (is_child_act | is_student_act) & !is.na(et_code),
    unemployed_has_et       = is_unemployed & !is.na(et_code),
    student_with_salary     = (is_student | is_student_act) & has_salary &
      !is.na(working_hours) & working_hours > 2000 &
      not_csp_8_4 & not_app_or_intern,
    
    # Geography & coordinates
    bad_lat                 = !is.na(latitude)  & (latitude < -90  | latitude > 90),
    bad_lon                 = !is.na(longitude) & (longitude < -180 | longitude > 180),
    france_coord_drift      = !is.na(latitude) & !is.na(longitude) &
      (latitude < 41 | latitude > 51.5 | longitude < -5.5 | longitude > 10),
    coords_missing_xy       = (!is.na(latitude) & is.na(X)) | (is.na(latitude) & !is.na(X)),
    dept_region_missing     = !is.na(job_department) & is.na(job_region),
    
    # IDs & duplicates
    missing_person_id       = is.na(person_id) | str_trim(as.character(person_id)) == "",
    dup_person_id           = !missing_person_id & n_person_id > 1L,
    missing_insee           = is.na(insee_code) | str_trim(as.character(insee_code)) == ""
  ) %>%
  mutate(across(-person_id, ~ coalesce(as.logical(.x), FALSE)))

flag_counts <- sort(colSums(flags[-1]), decreasing = TRUE)
print(flag_counts)

#### 2.3 - HANDLING OF INCOHERENT CASES
#######################
## We have 1 bad age ##
#######################

flags %>% filter(bad_age == TRUE)
learning_set_complete %>% filter(person_id == "92942")

# This person is 119 and working, which is unlikely. We drop it from the dataset. 

bad_ids <- flags %>%
  filter(bad_age | (bad_age & salaried_no_contract)) %>%
  pull(person_id)

train_clean <- learning_set_complete %>%
train_clean <- train_df %>%
  filter(!(person_id %in% bad_ids))

################################
## We have 2 extreme salaries ##
################################

flags %>% filter(extreme_salary == TRUE) ## to identify extreme salaries
train_clean %>% filter(person_id == "33010" | person_id == "51976")

# Contrat d'apprentissage, doesn't look weird. Keeping them.

######################################
## We have 9 students with salaries ##
######################################

student_salary_ids <- flags %>%
  filter(student_with_salary) %>%
  pull(person_id) %>%
  unique()

flags%>% filter(student_with_salary==TRUE)
student_salary_rows <- train_clean %>%
  filter(person_id %in% student_salary_ids)
# 2 are in Apprentissage, which makes sense
# the rest are not students. We fix the column is.student with FALSE.
student_salary_rows

#################################
## We have 27 retired students ##
#################################

student_retired_id <- flags %>%
  filter(student_retired) %>%
  pull(person_id) %>%
  unique()

student_retired_rows <- train_clean %>%
  filter(person_id %in% student_retired_id)

student_retired_rows

# Retired might go back to school. We treat it as noise and keep as is.

##################################
## We have 160 student_too_old	##
##################################

student_too_old_id <- flags %>%
  filter(student_too_old) %>%
  pull(person_id) %>%
  unique()

student_too_old_rows <- learning_set_complete %>%
  filter(person_id %in% student_too_old_id)

student_too_old_rows

# Again, might go back to school. We treat it as noise and keep as is.

#########################
## salaried_no_contract ##
#########################

salaried_no_contract_id <- flags %>%
  filter(salaried_no_contract) %>%
  pull(person_id) %>%
  unique()

salaried_no_contract_rows <- learning_set_complete %>%
  filter(person_id %in% salaried_no_contract_id)

salaried_no_contract_rows

# The whole active work job block is missing for them, but we have all individual info. 
# Dropping could add bias (missing block could be due to common characteristics)
# So we keep as is.


#############################
## student_flag_old_worker ##
#############################

student_flag_old_worker_id <- flags %>%
  filter(student_flag_old_worker) %>%
  pull(person_id) %>%
  unique()

flags %>% filter(extreme_salary == TRUE)
learning_set_complete %>% filter(person_id == "33010" | person_id == "51976")

# Contrat d'apprentissage, doesn't look weird. Keeping them.

######################################
## We have 9 students with salaries ##
######################################

student_salary_ids <- flags %>%
  filter(student_with_salary) %>%
  pull(person_id) %>%
  unique()

student_salary_rows <- learning_set_complete %>%
  filter(person_id %in% student_salary_ids)

# 2 are in Apprentissage, which makes sense
# the rest are not students. We fix the column is.student with FALSE.

#################################
## We have 27 retired students ##
#################################

student_retired_id <- flags %>%
  filter(student_retired) %>%
  pull(person_id) %>%
  unique()

student_retired_rows <- learning_set_complete %>%
  filter(person_id %in% student_retired_id)

student_retired_rows

# Retired might go back to school. We treat it as noise and keep as is.

##################################
## We have 160 student_too_old	##
##################################

student_too_old_id <- flags %>%
  filter(student_too_old) %>%
  pull(person_id) %>%
  unique()

student_too_old_rows <- learning_set_complete %>%
  filter(person_id %in% student_too_old_id)

student_too_old_rows

# Again, might go back to school. We treat it as noise and keep as is.

#########################
## salaried_no_contract ##
#########################

salaried_no_contract_id <- flags %>%
  filter(salaried_no_contract) %>%
  pull(person_id) %>%
  unique()

salaried_no_contract_rows <- learning_set_complete %>%
  filter(person_id %in% salaried_no_contract_id)

salaried_no_contract_rows

# The whole active work job block is missing for them, but we have all individual info. 
# Dropping could add bias (missing block could be due to common characteristics)
# So we keep as is.


#############################
## student_flag_old_worker ##
#############################

student_flag_old_worker_id <- flags %>%
  filter(student_flag_old_worker) %>%
  pull(person_id) %>%
  unique()

student_flag_old_worker_rows <- learning_set_complete %>%
  filter(person_id %in% student_flag_old_worker_id)

student_flag_old_worker_rows

# is.student should be false, we correct it, no need to drop.

# Code de nettoyage :
#act_code == "ta_1_1" &
#!coalesce(is_app_intern, FALSE) &
#  (
#    (!is.na(working_hours) & working_hours > 2000) |
#      (!is.na(age) & age > old_worker_age_cutoff)
#  )


#########################################
## Contract length (TOUJOURS EN COURS) ##
#########################################

# Check person_id uniqueness & missingness across the full dataset : everything okay
person_id_overview <- learning_set_complete %>%
  summarise(
    total_rows          = n(),
    n_distinct_id       = n_distinct(person_id, na.rm = TRUE),
    n_na_id             = sum(is.na(person_id)),
    n_blank_id          = sum(!is.na(person_id) & trimws(as.character(person_id)) == ""),
    n_duplicate_rows    = total_rows - n_distinct_id - n_na_id
  )

print(as.data.frame(person_id_overview), row.names = FALSE)

# Inspect person_id specifically inside contract_issues (duplicates + issue counts per person) [à revoir]
contract_issues <- flags$contract_no_et
issues_by_person <- contract_issues  %>%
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

###########################
## PART 3 : MISSING DATA ##
###########################

### 3.1 DIAGNOSIS
# 1. Exact column groups from colnames(learning_set_complete)
id_meta_cols <- c(
  "person_id", "insee_code", "club", "category", "federation_name", "category_name"
)

target_col <- "target"

demo_cols <- c("age", "sex", "household_type", "is_student", "activity_type", "highest_diploma")

geo_cols <- c(
  "city_population", "latitude", "longitude", "X", "Y",
  "city_name_adm", "city_type_adm", "department_adm", "job_department", "job_region"
)

active_num_cols <- c("salary", "working_hours", "employee_count")
active_cat_cols <- c(
  "job_description", "occupation_42", "employment_type", "economic_sector",
  "contract_type", "job_category", "working_conditions", "employer_type", "N2", "N1"
)

retired_num_cols <- c("retirement_age", "working_hours_retired", "employee_count_retired", "retirement_pay")
retired_cat_cols <- c(
  "job_description_retired", "former_occupation_42", "former_employment_type",
  "economic_sector_retired", "contract_type_retired", "job_category_retired",
  "working_conditions_retired", "employer_type_retired",
  "former_department_retired", "former_region_retired",
  "job_department_retired", "job_region_retired", "N2_retired", "N1_retired"
)

all_num_cols <- unique(c(
  active_num_cols, retired_num_cols,
  "age", "city_population", "latitude", "longitude", "X", "Y"
))

parse_num_safe <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  parse_number(
    as.character(x),
    na = c("", "NA", "N/A", "NC", "NON CONCERNÉ", "MISSING_ACTIVE", "MISSING_RETIRED", "MISSING_OTHER")
  )
}

# 2. Clean blank strings -> NA & audit missingness
df_clean <- learning_set_complete %>%
  mutate(across(where(~ is.character(.x) || is.factor(.x)), ~ {
    x <- str_squish(as.character(.x))
    na_if(x, "")
  }))

missing_summary <- tibble(
  column = names(df_clean),
  n_na   = colSums(is.na(df_clean)),
  pct_na = round(100 * colSums(is.na(df_clean)) / nrow(df_clean), 2)
) %>%
  arrange(desc(pct_na))

print(as.data.frame(missing_summary), row.names = FALSE)

# 3. Structural encoding + missingness indicators (computed before numeric parsing)
key_num_indicators <- all_num_cols

df_structured <- df_clean %>%
  filter(!is.na(.data[[target_col]])) %>%
  mutate(
    across(all_of(key_num_indicators), ~ as.integer(is.na(.x)), .names = "{.col}_na"),
    
    # Parse numeric columns safely before factoring/imputing so group medians stay <double>
    across(all_of(all_num_cols), parse_num_safe),
    
    # Structural labels for active vs retired categoricals
    across(all_of(active_cat_cols), ~ fct_na_value_to_level(factor(.x), level = "MISSING_ACTIVE")),
    across(all_of(retired_cat_cols), ~ fct_na_value_to_level(factor(.x), level = "MISSING_RETIRED")),
    
    # Remaining demographic / geo / meta categoricals
    across(c("sex", "household_type", "activity_type", "highest_diploma",
             "city_name_adm", "city_type_adm", "department_adm",
             "job_department", "job_region", "club", "category",
             "federation_name", "category_name"),
           ~ fct_na_value_to_level(factor(.x), level = "MISSING_OTHER")),
    
    is_student = as.logical(coalesce(is_student, FALSE))
  )

# Inspect any columns that had non-numeric strings before coercion
non_numeric_audit <- df_clean %>%
  select(all_of(all_num_cols)) %>%
  summarise(across(everything(), ~ sum(!is.na(.x) & is.na(parse_num_safe(.x)))))
print(non_numeric_audit)

# 4. Leakage-safe train/test split + group-aware numeric imputation
set.seed(42)
split    <- initial_split(df_structured, prop = 0.8, strata = target)
train_df <- training(split)
test_df  <- testing(split)

train_group_meds <- train_df %>%
  group_by(activity_type) %>%
  summarise(
    across(all_of(all_num_cols), ~ median(.x, na.rm = TRUE), .names = "med_{.col}"),
    .groups = "drop"
  )

global_meds <- summarise(
  train_df,
  across(all_of(all_num_cols), ~ median(.x, na.rm = TRUE))
)

impute_by_group <- function(data) {
  out <- data %>% left_join(train_group_meds, by = "activity_type")
  for (col in all_num_cols) {
    med_col <- paste0("med_", col)
    g_med   <- as.numeric(global_meds[[col]])
    out[[col]] <- coalesce(as.numeric(out[[col]]), as.numeric(out[[med_col]]), g_med)
    out[[med_col]] <- NULL
  }
  out
}

train_imputed <- impute_by_group(train_df)
test_imputed  <- impute_by_group(test_df)

# 5. Recipes pass (zero-variance removal + any leftover nominal/numeric NAs)
rec <- recipe(target ~ ., data = train_imputed) %>%
  update_role(person_id, insee_code, new_role = "id") %>%
  step_zv(all_predictors()) %>%
  step_impute_median(all_numeric_predictors(), -all_outcomes()) %>%
  step_impute_mode(all_nominal_predictors(), -all_outcomes())

rec_prep    <- prep(rec, training = train_imputed)
train_final <- bake(rec_prep, new_data = train_imputed)
test_final  <- bake(rec_prep, new_data = test_imputed)

cat("Train remaining NAs:", sum(is.na(train_final)), "\n")
cat("Test remaining NAs: ", sum(is.na(test_final)), "\n")


### 3.2. FIXES

# 1. Clean blanks -> NA (preserving exact column names)
df_clean <- learning_set_complete %>%
  filter(!is.na(target)) %>%
  mutate(across(where(~ is.character(.x) || is.factor(.x)), ~ {
    x <- str_squish(as.character(.x))
    na_if(x, "")
  }))

# 2. Detect ABNORMAL missingness (block mismatches + cross-cohort contradictions)
abnormal_audit <- df_clean %>%
  mutate(
    has_active_core  = !is.na(contract_type) | !is.na(salary) | !is.na(working_hours),
    has_active_et    = !is.na(employment_type),
    has_retired_core = !is.na(retirement_pay) | !is.na(contract_type_retired) | !is.na(job_description_retired),
    has_retired_age  = !is.na(retirement_age),
    has_club_any     = !is.na(club) | !is.na(category) | !is.na(federation_name) | !is.na(category_name),
    has_club_all     = !is.na(club) & !is.na(category) & !is.na(federation_name) & !is.na(category_name),
    
    anom_active_partial_block  = (has_active_core != has_active_et),
    anom_retired_partial_block = (has_retired_core != has_retired_age),
    anom_both_active_retired   = (has_active_core & has_retired_core),
    anom_club_partial          = (has_club_any & !has_club_all),
    anom_active_hours_no_ct    = (!is.na(working_hours) & is.na(contract_type) &
                                    !str_starts(coalesce(toupper(employment_type), ""), "NON SALARI")),
    anom_retired_hours_no_pay  = (!is.na(working_hours_retired) & is.na(retirement_pay)),
    
    n_abnormal_flags = as.integer(anom_active_partial_block) +
      as.integer(anom_retired_partial_block) +
      as.integer(anom_both_active_retired) +
      as.integer(anom_club_partial) +
      as.integer(anom_active_hours_no_ct) +
      as.integer(anom_retired_hours_no_pay)
  )

cat("Abnormal missingness counts:\n")
print(colSums(select(abnormal_audit, starts_with("anom_"))))

# 3. Column groups for structural encoding & numeric parsing
active_cat_cols <- c(
  "club", "category", "federation_name", "category_name",
  "employment_type", "contract_type", "working_conditions", "employer_type",
  "job_description", "economic_sector", "job_category",
  "job_department", "job_region", "N2", "N1"
)

retired_cat_cols <- c(
  "job_description_retired", "former_occupation_42", "former_employment_type",
  "economic_sector_retired", "contract_type_retired", "job_category_retired",
  "working_conditions_retired", "employer_type_retired",
  "former_department_retired", "former_region_retired",
  "job_department_retired", "job_region_retired", "N2_retired", "N1_retired"
)

num_cols <- c(
  "salary", "working_hours", "employee_count",
  "retirement_age", "working_hours_retired", "employee_count_retired", "retirement_pay",
  "age", "city_population", "latitude", "longitude", "X", "Y"
)

na_indicator_cols <- unique(c(active_cat_cols, retired_cat_cols, num_cols))

# Set MAX_ANOM <- Inf if you do not want to drop multi-anomaly rows
MAX_ANOM <- 2L

df_ml_ready <- abnormal_audit %>%
  filter(n_abnormal_flags <= MAX_ANOM) %>%
  mutate(
    # Missingness indicators before structural labeling / numeric coercion
    across(all_of(na_indicator_cols), ~ as.integer(is.na(.x)), .names = "{.col}_na"),
    
    # Structural labels for active vs retired categoricals
    across(all_of(active_cat_cols),  ~ fct_na_value_to_level(factor(.x), level = "STRUCT_MISSING_ACTIVE")),
    across(all_of(retired_cat_cols), ~ fct_na_value_to_level(factor(.x), level = "STRUCT_MISSING_RETIRED")),
    
    # Safe numeric parsing
    across(
      all_of(num_cols),
      ~ parse_number(as.character(.x), na = c("", "NA", "N/A", "NC", "NON CONCERNÉ"))
    ),
    
    is_student = as.integer(coalesce(as.logical(is_student), FALSE)),
    across(starts_with("anom_"), as.integer)
  ) %>%
  select(
    -has_active_core, -has_active_et, -has_retired_core,
    -has_retired_age, -has_club_any, -has_club_all
  )

# 4. Recipe on the full learning set (no train/test split yet)
rec_ml <- recipe(target ~ ., data = df_ml_ready) %>%
  update_role(person_id, insee_code, new_role = "id") %>%
  step_rm(any_of(c("job_description", "job_description_retired", "city_name_adm"))) %>%
  step_zv(all_predictors()) %>%
  step_unknown(all_nominal_predictors(), -all_outcomes(), new_level = "MISSING_UNKNOWN") %>%
  step_novel(all_nominal_predictors(), -all_outcomes(), new_level = "NEW_LEVEL") %>%
  step_other(all_nominal_predictors(), -all_outcomes(), threshold = 0.01, other = "RARE_LEVEL") %>%
  step_impute_median(all_numeric_predictors(), -all_outcomes()) %>%
  step_dummy(all_nominal_predictors(), -all_outcomes(), one_hot = FALSE)

rec_ml_prep <- prep(rec_ml, training = df_ml_ready)
x_learning  <- bake(rec_ml_prep, new_data = df_ml_ready)

cat("x_learning dims:", dim(x_learning), "| NAs:", sum(is.na(x_learning)), "\n")

# Diagnostic check in case any column still has NAs
na_cols_learning <- sort(colSums(is.na(x_learning)), decreasing = TRUE)
if (any(na_cols_learning > 0)) {
  cat("Remaining NAs in x_learning by column:\n")
  print(head(na_cols_learning[na_cols_learning > 0], 30))
}
