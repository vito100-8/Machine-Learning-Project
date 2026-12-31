rm(list = ls())  
source("libraries.R")

############################ CURRENT VERSIONS : NO FEATURE ENGENEERING INSIDE THE FUNCTION

###################################
# Inside each methods : 
  
#   - Preprocessing : Kfold cross validation
#   - Tuning : simple grid or bayesian
#   - Optimization algorithm-dependant
#   - Find best hyperparameters
#   - Refit on whole set/ nested cv ?

#----------------------------------------------------------
# Functions for Random Forest
#----------------------------------------------------------



#----------------------------------------------------------
# Functions for XGBoost
#----------------------------------------------------------

# Pre processing 

## Using recipe()
preprocessing_xgb <- function(train, target, id = "person_id") {
  recipe(reformulate(".", response = target), data = train) |>
    update_role(any_of(id), new_role = "id") |>
    step_dummy(all_nominal_predictors(), one_hot = TRUE) |>   #dummy for categorical values
    step_unknown(all_nominal_predictors()) |>                  # random NA -> "unknown"
    step_indicate_na(all_numeric_predictors()) |>               # flag random numeric NA
    step_novel(all_nominal_predictors())                      # levels unseen in training
}

# Tuning  

## Input : workflow, folds, metrics wanted, tuning method, size of grid/nb of bayesian iteration

tune_xgb <- function(wf, folds, metrics, method= c("grid","bayesian"), size = 20) {
  method <- match.arg(method)
  
  #building the grid, using standard range
  params <- extract_parameter_set_dials(wf) |>
    update(
      tree_depth  = tree_depth(c(3L, 8L)),
      learn_rate  = learn_rate(c(-2, -0.7), trans = transform_log10()),  #in log scale
      min_n       = min_n(c(2L, 40L)),
      sample_size = sample_prop(c(0.6, 1))
    )
  
  if (method == "grid") {
    tune_grid(wf, 
              resamples = folds,
              grid = size,
              param_info = params, 
              metrics = metrics)
  } else {
    tune_bayes(wf, resamples = folds, 
               initial = 8, #around 2X times the number of hyperparameters
               iter = size,
               param_info = params,
               metrics = metrics,
               control = control_bayes(no_improve = 8)) #stop before iter if no progress made
  }
}

# XGB model 
fit_xgb <- function(train, test, target, v = 5,
                    method = "grid", size = 20, seed = seed_used) {

  
  train[[target]] <- factor(train[[target]])
  
  # Metrics computed
  metrics <- metric_set(mn_log_loss, roc_auc, accuracy)
  #Metrics determining the best model
  main_metric <- "roc_auc" ##### A CHANGER SI BESOIN
  
  # Model characteristics
  spec <- boost_tree(trees = 2000, # nrounds, middle of standard range
                     stop_iter = 35, # same
                     tree_depth = tune(),
                     learn_rate = tune(),
                     min_n = tune(), 
                     sample_size = tune
                     ) |>
    set_engine("xgboost") |>
    set_mode("classification")
  
  #define workflow : pre-processing and model fitting steps
  xgb_wf <- workflow() |>
    add_recipe(preprocessing_xgb(train, target)) |>
    add_model(spec)
  
  # tune hyperparams and then finding best model
  tuned <- tune_xgb(xgb_wf, folds, metrics, method, size)
  best  <- select_best(tuned, metric = main_metric)
  
  # refit the best model on the whole learning set
  final <- finalize_workflow(xgb_wf, best) |> 
    fit(train) ### A VOIR SI ON GARDE
  
  #build the predictions for the test set
  pred <- bind_cols(
    predict(final, new_data = test, type = "class"),
    predict(final, new_data = test, type = "prob"), # confidence of the model
    test
  )
  
  # output
  list(
    model       = final,
    best_params = best,
    cv_metrics  = collect_metrics(tuned) |> 
      filter(.config == best$.config), # metrics (on CV set) for the best model selected
    predictions = pred,
    tuning      = tuned
  )
}



#-------------------------------------------------------
# Functions for Light GBM
#-------------------------------------------------------