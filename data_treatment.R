# Data loading and cleaning ----------------------------------------------------
# 
# Joining learn / test datasets
# Treating outside resampling missing values
# Sanity check
#

# create files with relative paths
project_dir <- list()
project_dir$root    <- here()
project_dir$data    <- here(project_dir$root, "data")    
project_dir$output  <- here(project_dir$root, "output")  

lapply(project_dir, function(i) dir.create(i, recursive = T, showWarnings = F))

# ---------------------------------------------------------------------------

# 1.) Loading full dataset and treating missing values

learn_files <- list.files("./data", pattern = "^learn_.*\\.csv$", full.names = TRUE)
learn_data_list <- lapply(learn_files, read.csv, na.strings = c("", "NA"))
names(learn_data_list) <- tools::file_path_sans_ext(basename(learn_files))

# We do not coalesce the same columns of the job and the retired_job dataset => add prefix instead
## eg retired persons last salary 
learn_data_list$learn_dataset_retired_jobs <- learn_data_list$learn_dataset_retired_jobs |>
  rename_with(~ paste0("retired_", .x), .cols = -person_id)


# 2.) Treating missing values

# Distinguish :
##  - Logical ones : eg a student does not have a job -> "Non applicable"
##  - Random ones :  eg a worker with no wage indicated -> imputation depending on the model

## "random" missing values will be treated inside the resampling loop
## "logical" missing values are treated externally : 
### Numeric ones take -1 value (so that they will not be interpolated)
### Categorical take "Non Applicable" value

baseline_learn_df <- learn_data_list$learn_dataset ### for future performance comparison
enriched_learn_df <- learn_data_list$learn_dataset
other_learn_files <- setdiff(names(learn_data_list), "learn_dataset")

for (file in other_learn_files) {
  new <- learn_data_list[[file]]
  enriched_learn_df <- left_join(enriched_learn_df, new, by = "person_id")
  
  # absent is TRUE for people who are not in this file
  absent <- !(enriched_learn_df$person_id %in% new$person_id)
  
  for (var in setdiff(names(new), "person_id")) {
    if (is.numeric(enriched_learn_df[[var]])) {
      enriched_learn_df[absent, var] <- -1
    } else {
      enriched_learn_df[absent, var] <- "Non Applicable"
    }
  }
  
  # 1 = person is in the file, 0 = not applicable
  enriched_learn_df[[paste0("in_", file)]] <- as.numeric(!absent)
}

# Create the subgroups that will be used to report performance 
enriched_learn_df <- enriched_learn_df |>
  mutate(status = case_when(
    activity_type == "ta_1_1" ~ "employed",
    activity_type == "ta_1_2" ~ "unemployed",
    activity_type == "ta_2_1" ~ "retired",
    activity_type == "ta_2_2" ~ "student",
    activity_type %in% c("ta_2_3", "ta_2_4", "ta_2_5") ~ "other unemployed",
    TRUE ~ "unknown"
  ))

# 3.) Coalesce retired and employed identical columns together
## 0 overlap checked !
## salary missing from retired dataset => previous "logical" NA treatment

job_cols <- setdiff(names(learn_data_list$learn_dataset_job), "person_id")

for (col in job_cols) {
  retired_col <- paste0("retired_", col)
  if (retired_col %in% names(enriched_learn_df)) {
    use_retired <- enriched_learn_df$in_learn_dataset_job == 0 &
      enriched_learn_df$in_learn_dataset_retired_jobs == 1
    enriched_learn_df[[col]][use_retired] <- enriched_learn_df[[retired_col]][use_retired]
    enriched_learn_df[[retired_col]] <- NULL
  }
}

## Correct value according to job situation
## retired + (no former status or last job missing) -> NA (to be imputed)
## retired + self-employed -> "Non applicable"
## retired + else -> real value
retired       <- enriched_learn_df$activity_type == "ta_2_1"
no_last_job   <- enriched_learn_df$in_learn_dataset_retired_jobs == 0
no_former     <- enriched_learn_df$in_learn_dataset_retired_former == 0
was_employee  <- startsWith(enriched_learn_df$former_employment_type, "ce_1")

unknown_former <- retired & no_former
unknown_job    <- retired & no_last_job & (no_former | was_employee)

job_cat_cols    <- setdiff(c(job_cols, "retired_former_department"),
                           c("salary", "working_hours"))
former_cat_cols <- c("former_occupation_42", "former_employment_type")

enriched_learn_df[unknown_job, job_cat_cols]       <- NA
enriched_learn_df[unknown_former, former_cat_cols] <- NA

## Transforming into dummy for XGBoost
enriched_learn_df$is_student <- as.integer(enriched_learn_df$is_student)

# 4.) Sanity checks => later


# 5.) Save final datasets

saveRDS(baseline_learn_df, file.path(project_dir$data, "baseline_learn_df.rds"))
saveRDS(enriched_learn_df, file.path(project_dir$data, "enriched_learn_df.rds"))