######################################################################################################
## Machine learning - Group 3
## Lydie LAZURE & Orélia SINE
## In this file :
## PART I : setting the working environment and merging the learning data into a single database
##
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