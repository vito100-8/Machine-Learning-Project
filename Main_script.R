#-------------------------------------------------------------
#                     MAIN SCRIPT
#-------------------------------------------------------------
source("libraries.R")
source("data_treatment.R")
source("pre_processing.R")
source("Modelling.R")


# GOAL : 
#   - Call relevant dataset
#   - Resampling
#   - Fitting
#   - Evaluation

#### CURRENTLY ONLY LIBRARIES IN MAIN, OTHER FILES CANNOT BE STANDALONE
#### CURRENTLY, NO CONDITIONAL MODELS, NO CORE MODELS WITHOUT ALL VARS
# AND NO EVALUATION/PREDICTION PART

#------------------------------------------------
# Settings
#------------------------------------------------

#Main settings
seed_used    <- 1005L                 # define a seed for tractability
target       <- "target"              
models       <- c("xgb", "lgbm", "rf")
method       <- "grid"                # "grid" or "bayesian"
size         <- 5                     # 30 FOR REAL MODEL
v_fold       <- 5


#CHOOSING METRICS
metrics <- metric_set(roc_auc, mn_log_loss, accuracy)
main_metric <- "roc_auc"

#load df used for training (output of pre_processing.R), removing redundant status variable
train <- readRDS(here(project_dir$data, "features_learn_df.rds")) |>
  select(-any_of("status"))

#------------------------------------------------
# Resampling
#------------------------------------------------

set.seed(seed_used)

#target variable as factor
if (!is.factor(train$target)) train$target <- factor(train$target)

#V fold CV
folds <- vfold_cv(train, 
                  v = v_fold,
                  strata = all_of(target)
                  )

#------------------------------------------------
# Fitting
#------------------------------------------------

models_fit <- list(
  rf = fit_rf,
  xgb  = fit_xgb,
  lgbm = fit_lgbm
)

results <- list()

for (m in models){
  stopifnot(m %in% names(models_fit))
  message("Fitting model: ", m)
  
  results[[m]] <- models_fit[[m]](
    train       = train,
    target      = target,
    folds       = folds,
    method      = method,
    size        = size,
    metrics     = metrics,
    main_metric = main_metric,
    seed        = seed_used
  )
}


#------------------------------------------------
# Model selection
#------------------------------------------------

# CV across models
cv_table <- bind_rows(lapply(results, `[[`, "cv_metrics"), .id = "model") |>
  select(model, .metric, mean, std_err)

print(cv_table)

# 2 case of metrics
minimize_metrics <- c("mn_log_loss", "rmse", "mae", "mape", "mase", "smape", "brier_class")
maximize_selection <- !(main_metric %in% minimize_metrics)

# First model = best performing
rank_models <- cv_table |>
  filter(.metric == main_metric) |>
  arrange(
    if (maximize_selection) desc(mean) else mean,
    std_err
  )

# Finding best model across 3
best_model_name <- rank_models$model[[1]]
best_model_fit  <- results[[best_model_name]]$model

message(
  "Selected model: ", best_model_name,
  " (", main_metric, " = ", round(rank_models$mean[[1]], 4),
  " +/- ", round(rank_models$std_err[[1]], 4), ")"
)


#------------------------------------------------
# Prediction
#------------------------------------------------