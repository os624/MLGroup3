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

# Check person_id uniqueness & missingness across the full dataset : everything okay
person_id_overview <- learning_set_merged %>%
  summarise(
    total_rows          = n(),
    n_distinct_id       = n_distinct(person_id, na.rm = TRUE),
    n_na_id             = sum(is.na(person_id)),
    n_blank_id          = sum(!is.na(person_id) & trimws(as.character(person_id)) == ""),
    n_duplicate_rows    = total_rows - n_distinct_id - n_na_id
  )

print(as.data.frame(person_id_overview), row.names = FALSE)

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

## modification of the names for regions.csv and department.csv

lines_region <- readLines("project-3-files/glossary_sources/regions.csv")
lines_region[1] <- sub("Nom de la région", "Libellé", lines_region[1], fixed = TRUE)
lines_region[1] <- sub("region", "Code", lines_region[1], fixed = TRUE)
writeLines(lines_region,"project-3-files/glossary_sources/regions.csv")

lines_departments <- readLines("project-3-files/glossary_sources/departments.csv")
lines_departments[1]<- sub("Nom du département", "Libellé", lines_departments[1], fixed = TRUE)
lines_departments[1] <- sub("department", "Code", lines_departments[1], fixed = TRUE)
writeLines(lines_departments,"project-3-files/glossary_sources/departments.csv")

## creation and renaming of the dataframes
departments <- read.csv("project-3-files/glossary_sources/departments.csv")
regions <- read.csv("project-3-files/glossary_sources/regions.csv")
names(regions)[names(regions) == "Libellé"] <- "region_name"
names(departments)[names(departments) == "Libellé"] <- "department_name"

# merge using job_department
job_department_complete <- departments
names(job_department_complete)[names(job_department_complete) == "Code"] <- "job_department"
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
names(former_department_retired_complete)[names(former_department_retired_complete) == "Code"] <- "former_department_retired"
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
names(job_department_retired_complete)[names(job_department_retired_complete) == "Code"] <- "job_department_retired"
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
code_job_description_map <- read.csv("project-3-files/code_job_description_map.csv")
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

# merge with department_adm
region_adm <- departments
region_adm$department_name <- NULL
names(region_adm)[names(region_adm) == "Code"] <- "department_adm"
names(region_adm)[names(region_adm) == "region"] <- "region_adm"
learning_set_complete <- Reduce(
  function(x, y) merge(x, y, by = "department_adm", all = TRUE),
  list(
    learning_set_complete,region_adm
  )
)
names(learning_set_complete) #To check that all the merges went well and that there are no mistakes in the names
## Removal of the lines were there is no individual_id (which were added after the merges)
learning_set_complete <- learning_set_complete[!(learning_set_complete$person_id %in% NA), ]

#Verification of the job departments 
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

## 1.3 - MISSING DATA AND ODD DESCRIPTIVE STATISTICS 
write.csv(learning_set_complete, "learning_set_complete.csv", row.names = FALSE)

## 1.4 - GLOSSARY WITH CORRESPONDING VARIABLES 

## creation of the glossary

files <- list.files("project-3-files/glossary_sources", pattern = "\\.csv$", full.names = TRUE)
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
    working_hours  = !is.na(working_hours),
    working_conditions = !is.na(working_conditions),
    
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
            
### to identify and show all the possible incoherences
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
    #student_too_old         = (is_student_act | (is_student & is_student_act)) & !is.na(age) & age > 35,
    student_flag_old_worker = is_student & is_active_act & !is.na(age) & age > 35 & not_app_or_intern,
    child_working_hours     = !is.na(age) & age < 14 & !is.na(working_hours) & working_hours > 0,
    
    # Active employment, contract & pay
    contract_no_et          = has_contract & is.na(et_code),
    active_no_et            = is_active_act & is.na(et_code),
    salaried_no_contract    = is_salaried_et & !has_contract,
    salary_self_emp_ct      = is_self_emp & has_contract,
    hours_no_job            = !is.na(working_hours) & working_hours > 0 & !has_contract & !is_self_emp,
    extreme_salary          = has_salary & not_app_or_intern & (salary < 6147.36), ##here 6147.36 corresponds to the lowest possible annual gross wage for apprenticeship (512.28*12)
    emp_count_zero_or_neg   = !is.na(employee_count) & employee_count <= 0,
    job_desc_retired_active = !is.na(job_description_retired) & !retired,
    working_condition_working_hours_mismatch = working_conditions=="C" & working_hours<1607 & extreme_salary==FALSE,
    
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
    #student_with_salary     = (is_student | is_student_act) & has_salary &
     # !is.na(working_hours) & working_hours > 2000 &
     # not_csp_8_4 & not_app_or_intern,
    
    # Geography & coordinates
    bad_lat                 = !is.na(latitude)  & (latitude < -90  | latitude > 90),
    bad_lon                 = !is.na(longitude) & (longitude < -180 | longitude > 180),
    france_coord_drift      = !is.na(latitude) & !is.na(longitude) &
      (latitude < 41 | latitude > 51.5 | longitude < -5.5 | longitude > 10),
    coords_missing_xy       = (!is.na(latitude) & is.na(X)) | (is.na(latitude) & !is.na(X)),

    # IDs & duplicates
    missing_person_id       = is.na(person_id) | str_trim(as.character(person_id)) == "",
    dup_person_id           = !missing_person_id & n_person_id > 1L,
    missing_insee           = is.na(insee_code) | str_trim(as.character(insee_code)) == ""
  ) %>%
  mutate(across(-person_id, ~ coalesce(as.logical(.x), FALSE)))

flag_counts <- sort(colSums(flags[-1]), decreasing = TRUE)
print(flag_counts)

#### 2.3 - HANDLING OF INCOHERENT CASES
train_clean <- learning_set_complete

#######################
## We have 1 bad age ##
#######################

flags %>% filter(bad_age == TRUE)
View(train_clean[train_clean$person_id %in% "92942", ]) ##to see the age
# This person is 119 and working, which is unlikely. We drop them from the dataset.
train_clean<- train_clean[!train_clean$person_id %in% "92942", ]

################################
## We have 907 extreme salaries ##
################################

extreme_salaries_id <- flags %>%
  filter(extreme_salary) %>%
  pull(person_id) %>%
  unique()

extreme_salaries_rows <- train_clean %>%
  filter(person_id %in% extreme_salaries_id)

###verification of the active job variables 

table(extreme_salaries_rows$age) ## the individuals are between 16 and 74
table(extreme_salaries_rows$is_student) #856 are not declared as students and 50 are declared as students
table(extreme_salaries_rows$activity_type) #the code of their activity type is ta_1_1 (for individuals active in the labor market, including interns or apprentice)
table(extreme_salaries_rows$occupation_42) #only one person is in the group "profession libérales"
table(extreme_salaries_rows$employment_type) #modalities : "placés dans une agence d'intérim", "emplois aidés", "autres emplois à durée limitée", "emplois sans durée limitée". No apprenticeship nor self-employed
table(extreme_salaries_rows$salary) # range between 513 and 6145
table(extreme_salaries_rows$contract_type) ## All possible modalities except APP ("Contrat d'apprentissage")
table(extreme_salaries_rows$job_category) ##2 modalities : ordinary job or other
table(extreme_salaries_rows$working_conditions) ## all possible modalities : full-time / part-time / not concerned 
table(extreme_salaries_rows$working_hours) ## range between 36 and 2204

#####################################working on individuals for whom is_student is true##############################
#####################################################################################################################
extreme_salaries_student_id <- extreme_salaries_rows %>%
  filter(is_student) %>%
  pull(person_id) %>%
  unique()

extreme_salaries_student_id_rows <- extreme_salaries_rows %>%
  filter(person_id %in% extreme_salaries_student_id)

table(extreme_salaries_student_id_rows$age) ## between 18 and 67
table(extreme_salaries_student_id_rows$occupation_42) ##the jobs are diverse but the majority is "personnels des services directs aux particuliers"
table(extreme_salaries_student_id_rows$employment_type) ## no interns
table(extreme_salaries_student_id_rows$salary) #range from 550 to 6111
table(extreme_salaries_student_id_rows$contract_type) ## All possible modalities except apprenticeship
table(extreme_salaries_student_id_rows$job_category) ## "emploi ordinaire" or others
table(extreme_salaries_student_id_rows$working_conditions) ## 23 full time / 4 not concerned / 23 part-time
table(extreme_salaries_student_id_rows$working_hours) ## between 122 and 1856

##extraction of students declaring to work full time but with an annual working time lower than 1607 hours
test_not_actual_full_time_student <- (extreme_salaries_student_id_rows$working_conditions %in% "C" & extreme_salaries_student_id_rows$working_hours < 1607) %in% TRUE
id_not_actual_full_time_student_hours_salary_to_correct <- unique(extreme_salaries_student_id_rows$person_id[test_not_actual_full_time_student])

#visualization of their salaries and working time for students with working time < 1607
table(extreme_salaries_student_id_rows$salary[extreme_salaries_student_id_rows$person_id %in% id_not_actual_full_time_student_hours_salary_to_correct], useNA = "ifany") ##salaries vary between 550 and 6064 < 22768,2 € (annual minimum wage on January 1st 2027)
table(extreme_salaries_student_id_rows$working_hours[extreme_salaries_student_id_rows$person_id %in% id_not_actual_full_time_student_hours_salary_to_correct], useNA = "ifany") ##working hours vary between 132 and 823 < 1607h (annual working hours for full time workers)
table(extreme_salaries_student_id_rows$age[extreme_salaries_student_id_rows$person_id %in% id_not_actual_full_time_student_hours_salary_to_correct], useNA = "ifany") ## between 18 and 67 years old 
table(extreme_salaries_student_id_rows$contract_type[extreme_salaries_student_id_rows$person_id %in% id_not_actual_full_time_student_hours_salary_to_correct],useNA = "ifany") ## working contract : AUT/CDD/CDI/TOA

#Sanity check 1 : for students with less than 1607 hours worked and annual wage lower than annual minimum wage : change their working status from full time to part time
ids_status_to_correct <- id_not_actual_full_time_student_hours_salary_to_correct
cible_status_to_correct <-train_clean$person_id %in% ids_status_to_correct
sum(ids_status_to_correct %in%train_clean$person_id)# number of lines concerned, correct
train_clean[cible_status_to_correct, c("person_id", "working_conditions")] # check before modification : correct
train_clean$working_conditions[cible_status_to_correct] <- "P"


##extraction of students declaring to work full time and with an annual working time higher than 1607 hours (to check if the salary is coherent)
test_actual_full_time_student <- (extreme_salaries_student_id_rows$working_conditions %in% "C" & extreme_salaries_student_id_rows$working_hours >= 1607) %in% TRUE
id_actual_full_time_student_hours_salary_to_correct <- unique(extreme_salaries_student_id_rows$person_id[test_actual_full_time_student])

#visualization of their age, salaries and working time for students with working time >= 1607
table(extreme_salaries_student_id_rows$salary[extreme_salaries_student_id_rows$person_id %in% id_actual_full_time_student_hours_salary_to_correct], useNA = "ifany") ## 2 salaries : 2799 and 4475 < 22768,2 € (annual minimum wage on January 1st 2027)
table(extreme_salaries_student_id_rows$working_hours[extreme_salaries_student_id_rows$person_id %in% id_actual_full_time_student_hours_salary_to_correct], useNA = "ifany") ## 2 working hours : 1819 and 1856 > 1607h (annual working hours for full time workers)
table(extreme_salaries_student_id_rows$age[extreme_salaries_student_id_rows$person_id %in% id_actual_full_time_student_hours_salary_to_correct], useNA = "ifany") ## 23 and 24 years old 
table(extreme_salaries_student_id_rows$contract_type[extreme_salaries_student_id_rows$person_id %in% id_actual_full_time_student_hours_salary_to_correct],useNA = "ifany") ## working contract : AUT

#Sanity check 2 : to be kept as outliers 

#####################################working on individuals for whom is_student is false##############################
#####################################################################################################################
extreme_salaries_no_student_id <- extreme_salaries_rows %>%
  filter(!is_student) %>%
  pull(person_id) %>%
  unique()

extreme_salaries_no_student_id_rows <- extreme_salaries_rows %>%
  filter(person_id %in% extreme_salaries_no_student_id)

table(extreme_salaries_no_student_id_rows$age) ## between 16 and 74 years old
table(extreme_salaries_no_student_id_rows$occupation_42) ## diverse occupations, not retired
table(extreme_salaries_no_student_id_rows$employment_type) ## all employed (no self_employed)
table(extreme_salaries_no_student_id_rows$salary) # between 395 and 6145
table(extreme_salaries_no_student_id_rows$contract_type) ## All except APP (apprenticeship)
table(extreme_salaries_no_student_id_rows$job_category) ## Ordinary job (O) or Others (X) but no apprenticeship
table(extreme_salaries_no_student_id_rows$working_conditions) ## 546 full-time / 67 not concerned / 244 part-time
table(extreme_salaries_no_student_id_rows$working_hours) ## between 36 and 2204

##extraction of workers(not student) declaring to work full time but with an annual working time lower than 1607 hours
test_not_actual_full_time_no_student <- (extreme_salaries_no_student_id_rows$working_conditions %in% "C" & extreme_salaries_no_student_id_rows$working_hours < 1607) %in% TRUE
id_not_actual_full_time_no_student_hours_salary <- unique(extreme_salaries_no_student_id_rows$person_id[test_not_actual_full_time_no_student])

#visualization of their salaries and working time for individuals (not students) with working time < 1607
table(extreme_salaries_no_student_id_rows$salary[extreme_salaries_no_student_id_rows$person_id %in% id_not_actual_full_time_no_student_hours_salary], useNA = "ifany") ##salaries vary between 652 and 6135 < 22768,2 € (annual minimum wage on January 1st 2027)
table(extreme_salaries_no_student_id_rows$working_hours[extreme_salaries_no_student_id_rows$person_id %in% id_not_actual_full_time_no_student_hours_salary], useNA = "ifany") ##working hours vary between 109 and 1340 < 1607h (annual working hours for full time workers)
table(extreme_salaries_no_student_id_rows$age[extreme_salaries_no_student_id_rows$person_id %in% id_not_actual_full_time_no_student_hours_salary], useNA = "ifany") ## between 18 and 74 years old
table(extreme_salaries_no_student_id_rows$contract_type[extreme_salaries_no_student_id_rows$person_id %in% id_not_actual_full_time_no_student_hours_salary],useNA = "ifany") ## working contract : all contract types except APP

#Sanity check 1 : for individuals (no students) with less than 1607 hours worked and annual wage lower than annual minimum wage : change their working status from full time to part time
ids_status_to_correct_no_student <- id_not_actual_full_time_no_student_hours_salary
cible_status_to_correct_no_student <-train_clean$person_id %in% ids_status_to_correct_no_student
sum(ids_status_to_correct_no_student %in%train_clean$person_id)# number of lines concerned, correct : 546 individuals for which the modification needs to be done (<=> all full-time changed into part-time because of the mismatch)
train_clean[cible_status_to_correct_no_student, c("person_id", "working_conditions")] # check before modification : correct
train_clean$working_conditions[cible_status_to_correct] <- "P"




######################################
## We have 7 students with salaries : not sure that we still need it as 
## the normal students can have a salarythey should already be handled with extreme salaries ?##
######################################

##flags %>% filter(student_with_salary == TRUE) ## to have the individuals id
##View(train_clean[train_clean$person_id %in% c("7832","27668","79991","82290","90817","95366","99265"), ])

##train_clean<- train_clean[!train_clean$person_id %in% "88007", ]

# 2 are in Apprentissage, which makes sense
# the rest are not students. We fix the column is.student with FALSE.
#student_salary_rows

#################################
## We have 27 retired students ##
#################################

student_retired_id <- flags %>%
  filter(student_retired) %>%
  pull(person_id) %>%
  unique()

student_retired_id

student_retired_rows <- train_clean %>%
  filter(person_id %in% student_retired_id)

table(student_retired_rows$age) ##age between 62 and 91
table(student_retired_rows$occupation_42) ##all declared as retired

# Retired might go back to school. We treat it as noise and keep as is.

##################################
## We have 2 student_too_old suggestion here to remove it as well, because the threshold of 35 is subjective and making adjustments
## based on the age only is a strong assumption. Also in the previous test : we already admitted retired students
##################################

#student_too_old_id <- flags %>%
  #filter(student_too_old) %>%
  #pull(person_id) %>%
  #unique()

#student_too_old_rows <- learning_set_complete %>%
  #filter(person_id %in% student_too_old_id)

#student_too_old_rows

# Again, might go back to school. We treat it as noise and keep as is.

#########################
## 1015 salaried_no_contract ##
#########################

salaried_no_contract_id <- flags %>%
  filter(salaried_no_contract) %>%
  pull(person_id) %>%
  unique()

salaried_no_contract_rows <- train_clean %>%
  filter(person_id %in% salaried_no_contract_id)

salaried_no_contract_rows

# Only the occupation and the information on the employment type is provided
# The rest of active work job block is missing for them, but we have all individual info. 
# Dropping could add bias (missing block could be due to common characteristics)
# So we keep as is.

#############################
## 85 student_flag_old_worker : risk of redundancy with extreme salaries as well ? ##
#############################

#student_flag_old_worker_id <- flags %>%
 # filter(student_flag_old_worker) %>%
 # pull(person_id) %>%
 # unique()

#flags %>% filter(extreme_salary == TRUE)
#learning_set_complete %>% filter(person_id == "33010" | person_id == "51976")

# Contrat d'apprentissage, doesn't look weird. Keeping them.

###########################
## PART 3 : MISSING DATA ##
###########################

#########################################################
## Best Missing-Data Imputer (from your benchmark)     ##
## Winner: `mode` (TEST B: 0.5089 log loss, 1-SE pick) ##
#########################################################
# - Structural non-applicability -> "NOT_APPLICABLE" (cat) / 0 (num)
# - Genuine missingness -> `mode` (fitted strictly on fit_idx)

.bm_na_codes     <- c("", "NA", "N/A", "NC", "NON CONCERNÉ")
.bm_id_cols      <- c("person_id","insee_code")
.bm_club_cols    <- c("club", "category", "federation_name", "category_name")
.bm_active_num   <- c("salary", "working_hours")
.bm_active_cat   <- c(
  "job_description", "occupation_42", "employment_type", "economic_sector",
  "contract_type", "job_category", "working_conditions", "employer_type",
  "job_department", "job_region", "N2", "N1", "employee_count"
)
.bm_retired_num  <- c("retirement_age", "working_hours_retired", "retirement_pay")
.bm_retired_cat  <- c(
  "job_description_retired", "former_occupation_42", "former_employment_type",
  "economic_sector_retired", "contract_type_retired", "job_category_retired",
  "working_conditions_retired", "employer_type_retired",
  "former_department_retired", "former_region_retired",
  "job_department_retired", "job_region_retired", "N2_retired", "N1_retired",
  "employee_count_retired"
)
.bm_other_num    <- c("age", "city_population", "latitude", "longitude", "X", "Y")
.bm_all_num      <- c(.bm_active_num, .bm_retired_num, .bm_other_num)

.bm_to_num <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(str_replace(x, ",", ".")))
}

.bm_mode_of <- function(v) {
  v <- v[!is.na(v)]
  if (length(v) == 0) return(NA)
  u <- unique(v)
  u[which.max(tabulate(match(v, u)))]
}

.bm_has_any <- function(data, cols) {
  present <- intersect(cols, names(data))
  if (length(present) == 0) return(rep(FALSE, nrow(data)))
  rowSums(!is.na(data[present])) > 0
}

fit_mode_imputer <- function(data, fit_idx, target_col = "target") {
  d <- data
  protected <- intersect(c(.bm_id_cols, target_col), names(d))
  d <- d %>% mutate(across(
    where(~ is.character(.x) || is.factor(.x)) & !all_of(protected),
    ~ {
      x <- str_squish(as.character(.x))
      replace(x, toupper(x) %in% .bm_na_codes, NA_character_)
    }
  ))
  num_p <- intersect(.bm_all_num, names(d))
  if (length(num_p) > 0) d <- d %>% mutate(across(all_of(num_p), .bm_to_num))
  
  is_active  <- .bm_has_any(d, c(.bm_active_num, .bm_active_cat))
  is_retired <- .bm_has_any(d, c(.bm_retired_num, .bm_retired_cat))
  has_club   <- .bm_has_any(d, .bm_club_cols)
  
  features <- setdiff(names(d), protected)
  app <- lapply(setNames(features, features), function(col) {
    if (col %in% c(.bm_active_num, .bm_active_cat)) is_active
    else if (col %in% c(.bm_retired_num, .bm_retired_cat)) is_retired
    else if (col %in% .bm_club_cols) has_club
    else rep(TRUE, nrow(d))
  })
  
  # Fill structural non-applicability once
  for (col in features) {
    miss_struct <- is.na(d[[col]]) & !app[[col]]
    if (any(miss_struct)) {
      d[[col]][miss_struct] <- if (is.numeric(d[[col]])) 0 else "NOT_APPLICABLE"
    }
  }
  
  # Learn `mode` strictly from `fit_idx`
  modes <- lapply(setNames(features, features), function(col) {
    donor <- d[[col]]
    donor[!(seq_len(nrow(d)) %in% fit_idx & app[[col]])] <- NA
    val <- .bm_mode_of(donor)
    if (is.na(val)) if (is.numeric(d[[col]])) 0 else "UNKNOWN" else val
  })
  
  list(protected = protected, features = features, app = app, modes = modes)
}

apply_mode_imputer <- function(data, model, target_col = "target") {
  d <- data
  protected <- intersect(c(.bm_id_cols, target_col), names(d))
  d <- d %>% mutate(across(
    where(~ is.character(.x) || is.factor(.x)) & !all_of(protected),
    ~ {
      x <- str_squish(as.character(.x))
      replace(x, toupper(x) %in% .bm_na_codes, NA_character_)
    }
  ))
  num_p <- intersect(.bm_all_num, names(d))
  if (length(num_p) > 0) d <- d %>% mutate(across(all_of(num_p), .bm_to_num))
  
  is_active  <- .bm_has_any(d, c(.bm_active_num, .bm_active_cat))
  is_retired <- .bm_has_any(d, c(.bm_retired_num, .bm_retired_cat))
  has_club   <- .bm_has_any(d, .bm_club_cols)
  
  for (col in model$features) {
    if (!col %in% names(d)) next
    applies <- if (col %in% c(.bm_active_num, .bm_active_cat)) is_active
    else if (col %in% c(.bm_retired_num, .bm_retired_cat)) is_retired
    else if (col %in% .bm_club_cols) has_club
    else rep(TRUE, nrow(d))
    
    miss <- is.na(d[[col]])
    if (any(miss & !applies)) {
      d[[col]][miss & !applies] <- if (is.numeric(d[[col]])) 0 else "NOT_APPLICABLE"
    }
    miss_gen <- is.na(d[[col]]) & applies
    if (any(miss_gen)) {
      d[[col]][miss_gen] <- model$modes[[col]]
    }
  }
  d
}
# Usage in your ML script:
# imp_fit   <- fit_mode_imputer(learning_set_complete, fit_idx = train_idx)
# train_imp <- apply_mode_imputer(learning_set_complete[train_idx, ], imp_fit)
# valid_imp <- apply_mode_imputer(learning_set_complete[valid_idx, ], imp_fit)