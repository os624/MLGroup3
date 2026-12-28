######################################################################################################
## Machine learning - Group 3
## Lydie LAZURE & Orélia SINE
## In this file :
## PART I : setting the working environment and merging the learning data and labels descriptions into a single database
## PART I : setting the working environment and merging the learning data into a single database
## PART 2 : handling missing data & sanity checks
######################################################################################################

#Setting the working directory
setwd("C:/Users/sineo/Documents/GitHub/MLGroup3/Projet/project-3")

# Packages used
library(tidyr)
library(readr)
library(dplyr)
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

names(learning_set_complete)

## Removal of the lines were there is no individual_id (which were added after the merges)
learning_set_complete <- learning_set_complete[!(learning_set_complete$person_id %in% NA), ]
## Step 3 Missing data and odd descriptive statistics
write.csv(learning_set_complete, "learning_set_complete.csv", row.names = FALSE)

##Step 4 Creation of a glossary with all the corresponding variables
##modification of the names for regions.csv and department.csv
lines_region <- readLines("C:/Users/sineo/Documents/GitHub/MLGroup3/Projet/project-3/project-3-files/regions.csv")
lines_region[1] <- sub("Nom de la région", "Libellé", lines_region[1], fixed = TRUE)
lines_region[1] <- sub("region", "Code", lines_region[1], fixed = TRUE)
writeLines(lines_region,"C:/Users/sineo/Documents/GitHub/MLGroup3/Projet/project-3/project-3-files/regions_copie.csv")

lines_departments <- readLines("C:/Users/sineo/Documents/GitHub/MLGroup3/Projet/project-3/project-3-files/departments.csv")
lines_departments[1]<- sub("Nom du département", "Libellé", lines_departments[1], fixed = TRUE)
lines_departments[1] <- sub("department", "Code", lines_departments[1], fixed = TRUE)
writeLines(lines_departments,"C:/Users/sineo/Documents/GitHub/MLGroup3/Projet/project-3/project-3-files/departments_copie.csv")

##creation of the glossary
library(readr)
library(dplyr)
files <- list.files("glossary_sources", pattern = "\\.csv$", full.names = TRUE)
glossary <- lapply(files, read_csv, col_types = cols(.default = "c")) |>
  bind_rows() |>
  select(Code, Libellé) |>
  distinct() |>
  arrange(Code)

View(glossary)
write_excel_csv(glossary, "glossary.csv")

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

#############################
## Departments and regions ##
############################

#verification for matching values for department : does department_adm correspond to job_department ? former_department_retired ? or job_department_retired ? [to be finished]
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
##We can make the hypothesis that people work /have worked at least in the region in which they live and thus create a new column region_adm in the learning_set_complete to make the imputations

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

