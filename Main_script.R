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
main_metric <- "accuracy"

#load df used for training, removing redundant status variable
train <- readRDS(here(project_dir$data, "enriched_learn_df.rds")) |>
  select(-any_of("status"))

#------------------------------------------------
# Resampling
#------------------------------------------------

set.seed(seed_used)

# check if target variable is a factor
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
# Evaluation
#------------------------------------------------
#### FIRST VERSION : HERE WE EVALUATE ON OUT OF FOLD SAMPLE
#### POTENTIALLY OPTIMISTIC BECAUSE VALUES USED TO SELECT
#### THE HYPERPARAMETERS (TUNE)
# ALTERNATIVE : held out fold

best <- results[[best_model_name]]
oof_pred  <- collect_predictions(best$tuning, parameters = best$best_params) ###### CHECK IF PRED STORED

est_accuracy <- accuracy(oof_pred, target, .pred_class)$.estimate
conf_mat(oof_pred, target, .pred_class)
roc_auc(oof_pred, target, .pred_C)
roc_curve(oof_pred, target, .pred_C) |> autoplot()

# difference between folds
oof_pred |>
  group_by(id) |>
  accuracy(target, .pred_class) |>
  summarise(mean = mean(.estimate), sd = sd(.estimate))

#------------------------------------------------
# Prediction
#------------------------------------------------

# Prediction : the selected model is  refitted on the whole learning set
final_model <- best$model

test     <- readRDS(here(project_dir$data, "test_set_df.rds"))
test_id  <- read.csv(here(project_dir$data, "test_dataset.csv"))$person_id

predictions <- tibble(
  person_id = test$person_id,
  target    = as.character(predict(final_model, test)$.pred_class)
)

# One valid prediction for each person of the test set
stopifnot(
  identical(predictions$person_id, test_ids),
  !anyDuplicated(predictions$person_id),
  predictions$target %in% c("C", "F")
)

write_csv(predictions, here(project_dir$output, "predictions.csv"))
writeLines(format(round(est_accuracy, 4), nsmall = 4), here(project_dir$output, "estimate.txt"))
saveRDS(final_model, here(project_dir$output, "final_model.rds"))

message("Expected accuracy on new data: ", round(evaluation$accuracy, 4))