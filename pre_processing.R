# Feature engineering outside of the resampling loop ---------------------------
#
# All data transformation below is independent from the target variable and from
# fitting on each fold during training.
# ---------------------------------------------------------------------------

# 0.) Load cleaned dataset + create geographical/admin dataset

enriched_learn_df <- readRDS(here(project_dir$data, "enriched_learn_df.rds"))

# Load all geo/admin datasets
city_adm <- read_csv(here(project_dir$data, "city_adm.csv"))
city_loc <- read_csv(here(project_dir$data, "city_loc.csv"))
city_pop <- read_csv(here(project_dir$data, "city_pop.csv"))
departments <- read_csv(here(project_dir$data, "departments.csv"))
regions <- read_csv(here(project_dir$data, "regions.csv"))

geo_df <- left_join(city_adm, city_loc, by = "insee_code")
geo_df <- left_join(geo_df, city_pop, by = "insee_code")
if ("department" %in% names(geo_df)) geo_df <- left_join(geo_df, departments, by = "department")
if ("region" %in% names(geo_df)) geo_df <- left_join(geo_df, regions, by = "region")

# 1.)  Transform city population into log + clean geographical info
## Raw data highly right-skewed which could be not well handled by tree models
## Remove redundant columns + population in levels

enriched_learn_df <- enriched_learn_df |>
  left_join(geo_df, by = "insee_code")
if ("city_population" %in% names(enriched_learn_df)) enriched_learn_df$log_city_population <- log1p(enriched_learn_df$city_population)
  
redundant_geo_cols <- c(
  "city_population", ### replaced by log
  "latitude", "longitude", ### already have Lambert X/Y
  "insee_code"
)

enriched_learn_df <- enriched_learn_df |>
  select(-any_of(redundant_geo_cols),
         -starts_with("Nom d")) |> ### names of city, department, region (no accents here : they fail in some locales)
  mutate(region = as.character(region)) ### a code, not a quantity

# 2.) Reduce cardinality in sport category
## Already low proportion of people being in a club, to much noise added if we keep 92 categories
## Remove og code_club after mapping

code_club <- read_csv(here(project_dir$data, "code_club.csv"))
club_lookup <- setNames(as.character(code_club$Categorie), as.character(code_club$Code))
raw_club <- as.character(enriched_learn_df$club)
enriched_learn_df$club_category <- unname(club_lookup[raw_club])
# Preserve "Non Applicable" sentinel for persons not in a club
enriched_learn_df$club_category[!is.na(raw_club) & raw_club == "Non Applicable"] <- "Non Applicable"

enriched_learn_df <- enriched_learn_df |>
  select(-any_of("club"))

# 3.) Reduce cardinality in job category (N3 -> N2)
## From 401 distinct codes to 29 categories

job_map <- read_csv(here(project_dir$data, "code_job_description_map.csv"))
job_lookup <- setNames(as.character(job_map[["N2"]]), as.character(job_map[["N3"]]))
raw_job <- as.character(enriched_learn_df$job_description)
enriched_learn_df$job_description_n2 <- unname(job_lookup[raw_job])
# Preserve "Non Applicable" sentinel for persons without a detailed job description
enriched_learn_df$job_description_n2[!is.na(raw_job) & raw_job == "Non Applicable"] <- "Non Applicable"


enriched_learn_df <- enriched_learn_df |>
  select(-any_of("job_description"))

# 4.) Save dataset
## Different name from the input file, so that this script can be run twice
saveRDS(enriched_learn_df, file.path(project_dir$data, "features_learn_df.rds"))

