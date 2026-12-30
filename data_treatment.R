source("libraries.R")

rm(list = ls())  

# define a seed for tractability
seed_used <- 1005L

# create files with relative paths
project_dir <- list()
project_dir$root    <- here()
project_dir$data    <- here(project_dir$root, "data")    
project_dir$output  <- here(project_dir$root, "output")  

lapply(project_dir, function(i) dir.create(i, recursive = T, showWarnings = F))

#loading full dataset and treating missing values

files <- list.files("./data", pattern = "^learn_.*\\.csv$", full.names = TRUE)
data_list <- lapply(files, read.csv, na.strings = c("", "NA"))
names(data_list) <- tools::file_path_sans_ext(basename(files))

data_list$learn_dataset_retired_jobs <- data_list$learn_dataset_retired_jobs |>
  rename_with(~ paste0("retired_", .x), .cols = -person_id)


#Here the aim is to distinguish between two types : 
#   - Logical ones : eg a student does not have a job -> "Non applicable"
#   - Random ones :  eg a worker with no wage indicated -> interpolation



# random missing values -> will be treated during pre-processing inside resampling loop
# Stay NAat this stage



# Non applicable type of missing variables, 
# numeric ones take -1 value (so that they will not be interpolated)
# Categorical take "non applicable" value

full_data <- data_list$learn_dataset
other_files <- setdiff(names(data_list), "learn_dataset")

for (file in other_files) {
  new_data <- data_list[[file]]
  full_data <- left_join(full_data, new_data, by = "person_id")
  
  # absent is TRUE for people who are not in this file
  absent <- !(full_data$person_id %in% new_data$person_id)
  
  for (var in setdiff(names(new_data), "person_id")) {
    if (is.numeric(full_data[[var]])) {
      full_data[absent, var] <- -1
    } else {
      full_data[absent, var] <- "Non Applicable"
    }
  }
  
  # 1 = person is in the file, 0 = not applicable
  full_data[[paste0("in_", file)]] <- as.numeric(!absent)
}

# generating more general subgroups 
full_data <- full_data |>
  mutate(status = case_when(
    activity_type == "ta_1_1" ~ "employed",
    activity_type == "ta_1_2" ~ "unemployed",
    activity_type == "ta_2_1" ~ "retired",
    activity_type == "ta_2_2" ~ "student",
    activity_type %in% c("ta_2_3", "ta_2_4", "ta_2_5") ~ "other unemployed",
    TRUE ~ "unknown"
  ))


#summarize subgroup sizes
table(full_data$status)