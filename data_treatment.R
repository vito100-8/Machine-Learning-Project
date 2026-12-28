source("libraries.R")

rm(list = ls())  


#loading full dataset

#for learning
df_learn <- read.csv("./data/learn_dataset.csv")


files <- list.files(path = "./data/", pattern = "^learn_.*\\.csv$", full.names = TRUE)


data_list <- lapply(files, read.csv)
names(data_list) <- tools::file_path_sans_ext(basename(files))

#change variables with similar names (between active and retired job characteristics)
data_list$learn_dataset_retired_jobs <- data_list$learn_dataset_retired_jobs |>
  rename_with(~ paste0("retired_", .x), .cols = -person_id)


full_data <- Reduce(function(x, y) merge(x, y, by = "person_id", all.x = TRUE), data_list)



