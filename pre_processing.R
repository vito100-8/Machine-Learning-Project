# Feature engineering outside of the resampling loop ---------------------------
#
# All data transformation below is independent from the target variable and from
# fitting on each fold during training.

library(dplyr)

# ---------------------------------------------------------------------------

# 1.)  Transform city population into log + clean geographical info
## Raw data highly right-skewed which could be not well handled by tree models
## Remove redundant columns + population in levels

attach_geography <- function(df, geo) {
  df <- left_join(df, geo, by = "insee_code")
  if ("city_population" %in% names(df)) {
    df$log_city_population <- log1p(df$city_population)
  }
  redundant_cols <- c(
    "city_population", ### replaced by log
    "latitude", "longitude", ### already have Lambert X/Y
    "Nom de la commune",
    "Nom du département",
    "Nom de la région",
    "insee_code"
  )
  df |> select(-any_of(redundant_cols))
  df
}

# 2.) Reduce cardinality in sport category
## Already low proportion of people being in a club, to much noise added if we keep 92 categories

attach_club_category <- function(df, code_club) {
  if (!"club" %in% names(df) || is.null(code_club)) return(df)
  lookup <- setNames(as.character(code_club$Categorie), code_club$Code)
  df$club_category <- unname(lookup[df$club])
  # Persons with no club at all get the same "Non Applicable" sentinel
  df$club_category[!df$in_club] <- "Non Applicable"
  df |> select(-club)
  df
}

# 3.) Reduce cardinality in job category (N3 -> N2)
## From 401 distinct codes to 29 categories

map_job_description_to_coarser_level <- function(df, code_map) {
  if (!"job_description" %in% names(df) || is.null(code_map)) return(df)
  lookup <- setNames(as.character(code_map[["N2"]]), as.character(code_map[["N3"]])  )
  
  raw_code <- as.character(df$job_description)
  mapped   <- unname(lookup[raw_code])
  # Persons with no club at all get the same "Non Applicable" sentinel
  is_not_applicable <- !is.na(raw_code) & raw_code == "NOT_APPLICABLE"
  mapped[is_not_applicable] <- "NOT_APPLICABLE"
  
  df$job_description_n2 <- mapped
  df |> select(-job_description)
  df
}

# 4.) Create the subgroups that will be used to report performance
## Minimum : employees, other workers, retired, without a job

