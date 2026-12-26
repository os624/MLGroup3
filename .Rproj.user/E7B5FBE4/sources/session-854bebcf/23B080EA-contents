############################Machine Learning Project Group 3 #################################################

####Part 1 : setting the working environment and merging the learning data into a single database
setwd("C:/Users/sineo/Documents/GitHub/MLGroup3/Projet/project-3/project-3-files")
learn_dataset <- read.csv("learn_dataset.csv")
learn_dataset_club <- read.csv("learn_dataset_club.csv")
learn_dataset_employment_type <- read.csv("learn_dataset_employment_type.csv")
learn_dataset_job <- read.csv("learn_dataset_job.csv")
learn_dataset_retired_former <- read.csv("learn_dataset_retired_former.csv")
learn_dataset_retired_jobs <- read.csv("learn_dataset_retired_jobs.csv")
learn_dataset_retired_pension <- read.csv("learn_dataset_retired_pension.csv")

key <- "person_id"
list_learn_merge <- list(learn_dataset,learn_dataset_club,learn_dataset_employment_type,learn_dataset_job,learn_dataset_retired_former,learn_dataset_retired_jobs,learn_dataset_retired_pension)
learning_set_merged <- Reduce(function(x, y) merge(x, y, by = key, all = TRUE), list_learn_merge)


