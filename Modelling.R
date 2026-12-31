rm(list = ls())  
source("libraries.R")


###################################
# Inside each methods : 
  
#   - Preprocessing : data treatment, adjustements...
#   - Tuning : simple grid or bayesian
#   - Find best hyperparameters : selection of a metric
#   - Refit on whole set (?)

#----------------------------------------------------------
# Functions for Random Forest
#----------------------------------------------------------

## Using recipe()
preprocessing_rf <- function(train, target, id = "person_id") {
  recipe(reformulate(".", response = target), data = train) |># target LHS, all other vars are RHS
    update_role(all_of(id), new_role = "id") |>               # define id as an identifier (not a var)
    step_string2factor(all_nominal_predictors()) |>         # string vars into factor
    step_novel(all_nominal_predictors()) |>                   # for groups unseen in training
    step_unknown(all_nominal_predictors()) |>                  # random NA -> "unknown"
    step_other(all_nominal_predictors(), threshold = 0.05) |>   # grouping rare groups 
    step_indicate_na() |> ### flag numeric NAs
    step_impute_median() ### impute numeric NAs
}



#----------------------------------------------------------
# Functions for XGBoost
#----------------------------------------------------------

# Pre processing 

## Using recipe()
preprocessing_xgb <- function(train, target, id = "person_id") {
  recipe(reformulate(".", response = target), data = train) |># target LHS, all other vars are RHS
    update_role(all_of(id), new_role = "id") |>               # define id as an identifier (not a var)
    step_string2factor(all_nominal_predictors()) |>         # string vars into factor
    step_unknown(all_nominal_predictors()) |>                  # random NA -> "unknown"
    step_other(all_nominal_predictors(), threshold = 0.05) |>   # grouping rare groups 
    step_novel(all_nominal_predictors()) |>                   # for groups unseen in training
    step_dummy(all_nominal_predictors(), one_hot = TRUE)       #dummy for categorical values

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
fit_xgb <- function(train, target, folds, method = c("grid", "bayesian"), size = 20) {

  train[[target]] <- factor(train[[target]])
  
  # Metrics computed
  metrics <- metric_set(mn_log_loss, roc_auc, accuracy)
  #Metrics determining the best model
  main_metric <- "roc_auc" ##### A CHANGER SI BESOIN
  
  # Model characteristics  ################## NO EARLY STOPPING
  spec <- boost_tree(trees = 2000, # nrounds, middle of standard range
                     tree_depth = tune(),
                     learn_rate = tune(),
                     min_n = tune(), 
                     sample_size = tune()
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

  # output
  list(
    model       = final,
    best_params = best,
    cv_metrics  = collect_metrics(tuned) |> 
      filter(.config == best$.config), # metrics (on CV set) for the best model selected
    tuning      = tuned
  )
}


#-------------------------------------------------------
# Functions for Light GBM
#-------------------------------------------------------

## Using recipe()
preprocessing_lgbm <- function(train, target, id = "person_id") {
  recipe(reformulate(".", response = target), data = train) |>
    step_string2factor(all_nominal_predictors()) |>         # string vars into factor
    step_novel(all_nominal_predictors()) |>                   # for groups unseen in training
    step_other(all_nominal_predictors(), threshold = 0.05)    # grouping rare groups                 

}
