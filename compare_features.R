#-------------------------------------------------------------
#      CV PERFORMANCE WITH AND WITHOUT FEATURE ENGINEERING
#-------------------------------------------------------------
# Same folds, models, tuning and selection rule as Main_script.R, on 3 datasets :
#   - core     : learn_dataset.csv only
#   - enriched : all files joined (output of data_treatment.R)
#   - features : enriched + geography, job groups, club categories (output of pre_processing.R)
#
# Usage : Rscript compare_features.R            all models
#         Rscript compare_features.R xgb lgbm   only some of them

source("libraries.R")
source("data_treatment.R")
source("pre_processing.R")
source("Modelling.R")

# Settings : keep identical to Main_script.R
seed_used   <- 1005L
target      <- "target"
method      <- "grid"
size        <- 5
v_fold      <- 5
metrics     <- metric_set(roc_auc, mn_log_loss, accuracy)
main_metric <- "roc_auc"

models_fit <- list(rf = fit_rf, xgb = fit_xgb, lgbm = fit_lgbm)
models     <- commandArgs(trailingOnly = TRUE)
if (length(models) == 0) models <- names(models_fit)
stopifnot(models %in% names(models_fit))

datasets <- c(core     = "baseline_learn_df.rds",
              enriched = "enriched_learn_df.rds",
              features = "features_learn_df.rds")

load_train <- function(file) {
  readRDS(here(project_dir$data, file)) |>
    select(-any_of("status")) |>
    mutate(across(where(is.logical), as.integer), ### is_student in the core dataset
           target = factor(target))
}
trains <- lapply(datasets, load_train)

# Same persons in the same order, so the same seed gives the same folds
for (d in trains) stopifnot(identical(d$person_id, trains$core$person_id))

# Metrics of the selected configuration, fold by fold
fold_metrics <- list()
for (m in models) {
  for (d in names(trains)) {
    message("Fitting ", m, " on ", d)
    set.seed(seed_used)
    folds <- vfold_cv(trains[[d]], v = v_fold, strata = all_of(target))
    res <- models_fit[[m]](train = trains[[d]], target = target, folds = folds,
                           method = method, size = size, metrics = metrics,
                           main_metric = main_metric, seed = seed_used)
    fold_metrics[[paste(m, d)]] <- collect_metrics(res$tuning, summarize = FALSE) |>
      filter(.config == res$best_params$.config) |>
      transmute(model = m, data = d, fold = id, .metric, .estimate)
  }
}
fold_metrics <- bind_rows(fold_metrics)

# Mean and standard error over the folds
fold_metrics |>
  group_by(.metric, model, data) |>
  summarise(mean = mean(.estimate), std_err = sd(.estimate) / sqrt(n()), .groups = "drop") |>
  as.data.frame() |>
  print(digits = 4)

# Gain of the engineered features in accuracy, paired by fold
fold_metrics |>
  filter(.metric == "accuracy", data != "core") |>
  group_by(model, fold) |>
  summarise(gain = .estimate[data == "features"] - .estimate[data == "enriched"], .groups = "drop_last") |>
  summarise(mean_gain = mean(gain), std_err = sd(gain) / sqrt(n()), folds_improved = sum(gain > 0)) |>
  as.data.frame() |>
  print(digits = 3)

write_csv(fold_metrics, here(project_dir$output, paste0("feature_comparison_", paste(models, collapse = "_"), ".csv")))
