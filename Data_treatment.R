# Data loading and cleaning ----------------------------------------------------
# 
# Joining learn / test datasets
# Treating outside resampling missing values
#
# ------------------------------------------------------------------------------

# create files with relative paths
project_dir <- list()
project_dir$root    <- here()
project_dir$data    <- here(project_dir$root, "data")    
project_dir$output  <- here(project_dir$root, "output")  

lapply(project_dir, function(i) dir.create(i, recursive = T, showWarnings = F))

#-------------------------------------------------------------------------------

#iterate for both learning and test set 
for (set in c("learn", "test")) {

  # 1.) Loading full dataset and treating missing values
  
  files <- list.files(project_dir$data,
                      pattern = paste0("^", set, "_dataset.*\\.csv$"),
                      full.names = TRUE)
  data_list <- lapply(files, read.csv, na.strings = c("", "NA"))
  
  ## Test files take the names of the learning files, so both sets get the same columns (in_learn_dataset_job...)
  names(data_list) <- sub(paste0("^", set), "learn", tools::file_path_sans_ext(basename(files)))
  
  ## Leading 0 of the city codes must be kept (01001, not 1001)
  stopifnot(is.character(data_list$learn_dataset$insee_code))
  
  # We do not coalesce the same columns of the job and the retired_job dataset => add prefix instead
  ## eg retired persons last salary 
  data_list$learn_dataset_retired_jobs <- data_list$learn_dataset_retired_jobs |>
    rename_with(~ paste0("retired_", .x), .cols = -person_id)
  
  # 2.) Treating missing values
  
  # Distinguish :
  ##  - Logical ones : eg a student does not have a job -> "Non applicable"
  ##  - Random ones :  eg a worker with no wage indicated -> imputation depending on the model
  
  ## "random" missing values will be treated inside the resampling loop
  ## "logical" missing values are treated externally : 
  ### Numeric ones take -1 value (so that they will not be interpolated)
  ### Categorical take "Non Applicable" value
  
  baseline_df <- data_list$learn_dataset ### for future performance comparison
  enriched_df <- data_list$learn_dataset
  other_files <- setdiff(names(data_list), "learn_dataset")
  
  for (file in other_files) {
    new <- data_list[[file]]
    enriched_df <- left_join(enriched_df, new, by = "person_id")
    
    # absent is TRUE for people who are not in this file
    absent <- !(enriched_df$person_id %in% new$person_id)
    
    for (var in setdiff(names(new), "person_id")) {
      if (is.numeric(enriched_df[[var]])) {
        enriched_df[absent, var] <- -1
      } else {
        enriched_df[absent, var] <- "Non Applicable"
      }
    }
    
    # 1 = person is in the file, 0 = not applicable
    enriched_df[[paste0("in_", file)]] <- as.numeric(!absent)
  }
  
  
  # Create the subgroups that will be used to report performance 
  enriched_df <- enriched_df |>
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
  
  job_cols <- setdiff(names(data_list$learn_dataset_job), "person_id")
  
  for (col in job_cols) {
    retired_col <- paste0("retired_", col)
    if (retired_col %in% names(enriched_df)) {
      use_retired <- enriched_df$in_learn_dataset_job == 0 &
        enriched_df$in_learn_dataset_retired_jobs == 1
      enriched_df[[col]][use_retired] <- enriched_df[[retired_col]][use_retired]
      enriched_df[[retired_col]] <- NULL
    }
  }
  
  ## Correct value according to job situation
  ## retired + (no former status or last job missing) -> NA (to be imputed)
  ## retired + self-employed -> "Non applicable"
  ## retired + else -> real value
  retired       <- enriched_df$activity_type == "ta_2_1"
  no_last_job   <- enriched_df$in_learn_dataset_retired_jobs == 0
  no_former     <- enriched_df$in_learn_dataset_retired_former == 0
  was_employee  <- startsWith(enriched_df$former_employment_type, "ce_1")
  
  unknown_former <- retired & no_former
  unknown_job    <- retired & no_last_job & (no_former | was_employee)
  
  job_cat_cols    <- setdiff(c(job_cols, "retired_former_department"),
                             c("salary", "working_hours"))
  former_cat_cols <- c("former_occupation_42", "former_employment_type")
  
  enriched_df[unknown_job, job_cat_cols]       <- NA
  enriched_df[unknown_former, former_cat_cols] <- NA
  
  
  # 5.) Save final datasets
  
  # 4.) Save final datasets
  
  saveRDS(baseline_df, file.path(project_dir$data, paste0("baseline_", set, "_df.rds")))
  saveRDS(enriched_df, file.path(project_dir$data, paste0("enriched_", set, "_df.rds")))
}
