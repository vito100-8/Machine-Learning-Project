###################################
# Inside each methods : 
  
#   - Preprocessing : data treatment, adjustements...
#   - Tuning : simple grid or bayesian
#   - Find best hyperparameters : selection of a metric
#   - Refit on whole set (?)

# Idea of workflow : 
# Recipe just retained and then applied at the fold level during tuning
# So no fold leakage

# NO EARLY STOPPING

# DO NOT FORGET TO REMOVE STATUS COLUMN FROM TRAIN DATA BEFORE FITTING

#----------------------------------------------------------
# Functions for Random Forest
#----------------------------------------------------------

## Using recipe()
preprocessing_rf <- function(train, target, id = "person_id") {
  recipe(reformulate(".", response = target), data = train) |># target LHS, all other vars are RHS
    update_role(all_of(id), new_role = "id") |>               # define id as an identifier (not a var)
    step_string2factor(all_nominal_predictors()) |>         # string vars into factor
    step_novel(all_nominal_predictors()) |>                   # for groups unseen in training
    step_other(all_nominal_predictors(), threshold = 0.01) |>   # grouping rare groups 
    step_unknown(all_nominal_predictors()) |>                  # random NA -> "unknown"
    step_impute_linear(working_hours,                    # linear regression to compute missing working hours
                       # avoiding taking -1 values in the computation (only variable with missing values in both dataset)
                       impute_with = imp_vars(in_learn_dataset_job, in_learn_dataset_retired_jobs)) |>
    step_impute_median(all_numeric_predictors())            # safety but should numerical imputation should not apply to any vars
}

# Tuning

tune_rf <- function(wf, folds, metrics, method = c("grid", "bayesian"), size) {
  method <- match.arg(method)
  
  params <- extract_parameter_set_dials(wf) |>
    update(
      trees = trees(c(300L, 1500L)),
      min_n = min_n(c(1L, 40L))
    )
  
  if (method == "grid") {
    tune_grid(wf,
              resamples = folds,
              grid = size,
              param_info = params,
              metrics = metrics)
  } else {
    tune_bayes(wf,
               resamples = folds,
               initial = 10,
               iter = size,
               param_info = params,
               metrics = metrics,
               control = control_bayes(no_improve = 8, save_pred = TRUE))
  }
}


# RF model
fit_rf <- function(train, target, folds, method = c("grid", "bayesian"),
                   size = 30, metrics, main_metric, seed = seed_used) {
  
  stopifnot(is.factor(train[[target]]))
  set.seed(seed)
  
   
  # model's spec
  spec <- rand_forest(trees = tune(), min_n = tune(), mtry = tune()) |>
    set_engine("ranger", 
               importance = "permutation"
               ) |>
    set_mode("classification")
  
  #define workflow : preprocessing and model specifications
  rf_wf <- workflow() |>
    add_recipe(preprocessing_rf(train, target)) |>
    add_model(spec)
  
  #tune the model and compute the best one 
  tuned <- tune_rf(rf_wf, folds, metrics, method, size)
  # 1 SE rule: fewest trees within one standard error of the best score
  best  <- select_by_one_std_err(tuned, trees, metric = main_metric)
  
  #refit the model on the whole training set (?)
  final <- finalize_workflow(rf_wf, best) |>
    fit(train)
  
  #output
  list(
    model       = final,
    best_params = best,
    cv_metrics  = collect_metrics(tuned) |>
      dplyr::filter(.config == best$.config),
    tuning      = tuned
  )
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
    step_novel(all_nominal_predictors()) |>                   # for groups unseen in training
    step_other(all_nominal_predictors(), threshold = 0.01) |>   # grouping rare groups 
    step_unknown(all_nominal_predictors()) |>                  # random NA -> "unknown"
    step_dummy(all_nominal_predictors(), one_hot = TRUE)       #dummy for categorical values

}


# Tuning  

## Input : workflow, folds, metrics wanted, tuning method, size of grid/nb of bayesian iteration

tune_xgb <- function(wf, folds, metrics, method= c("grid","bayesian"), size) {
  method <- match.arg(method)
  
  #building the grid, using standard range
  params <- extract_parameter_set_dials(wf) |>
    update(
      tree_depth  = tree_depth(c(3L, 8L)),
      learn_rate  = learn_rate(c(-2, -0.7), trans = transform_log10()),  #make sure of the log scale
      min_n       = min_n(c(2L, 40L)),
      sample_size = sample_prop(c(0.6, 1)),
      trees = trees(c(200L, 2000L))
    )
  
  if (method == "grid") {
    tune_grid(wf, 
              resamples = folds,
              grid = size,
              param_info = params, 
              metrics = metrics)
  } else {
    tune_bayes(wf, 
               resamples = folds, 
               initial = 10, #around 2X times the number of hyperparameters
               iter = size,
               param_info = params,
               metrics = metrics,
               control = control_bayes(no_improve = 8, save_pred = TRUE)) #stop before iter if no progress made
  }
}

# XGB model 
fit_xgb <- function(train, target, folds, method = c("grid", "bayesian"),
                    size = 30, metrics, main_metric,
                    seed = seed_used) {
  
  stopifnot(is.factor(train[[target]])) # check target is a factor
  set.seed(seed)
  
  
  # Model characteristics  
  spec <- boost_tree(trees = tune(),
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
  # 1 SE rule: fewest trees within one standard error of the best score
  best  <- select_by_one_std_err(tuned, trees, metric = main_metric)
  
  # refit the best model on the whole learning set
  final <- finalize_workflow(xgb_wf, best) |> 
    fit(train) ### A VOIR SI ON GARDE

  # output
  list(
    model       = final,
    best_params = best,
    cv_metrics  = collect_metrics(tuned) |> 
      dplyr::filter(.config == best$.config), # metrics (on CV set) for the best model selected
    tuning      = tuned
  )
}


#-------------------------------------------------------
# Functions for Light GBM
#-------------------------------------------------------

#Preprocessing
## Using recipe(), automatic split on factors (no need for dummies)

preprocessing_lgbm <- function(train, target, id = "person_id") {
  recipe(reformulate(".", response = target), data = train) |>
    update_role(all_of(id), new_role = "id") |>
    step_string2factor(all_nominal_predictors()) |>         # string vars into factor
    step_novel(all_nominal_predictors()) |>                   # for groups unseen in training
    step_other(all_nominal_predictors(), threshold = 0.01)    # grouping rare groups                 
}

# Tuning: grid (number or data frame) or Bayesian optimisation
tune_lgbm <- function(wf, folds, metrics, method = c("grid", "bayesian"), size) {
  method <- match.arg(method)
  
  params <- extract_parameter_set_dials(wf) |>
    update(
      tree_depth  = tree_depth(c(3L, 8L)),
      learn_rate  = learn_rate(c(-2, -0.7)),     
      min_n       = min_n(c(10L, 100L)),         
      sample_size = sample_prop(c(0.6, 1)),
      trees       = trees(c(200L, 2000L)),
      num_leaves  = num_leaves(c(7L, 127L))   
    )
  
  if (method == "grid") {
    tune_grid(wf, resamples = folds, grid = size,
              param_info = params, metrics = metrics)
  } else {
    tune_bayes(wf, 
               resamples = folds,
               initial = 10,                     
               iter = size,
               param_info = params, 
               metrics = metrics,
               control = control_bayes(no_improve = 8, save_pred = TRUE))
  }
}

#  LightGBM model
fit_lgbm <- function(train, target, folds, method = c("grid", "bayesian"),
                     size = 30, metrics, main_metric,
                     seed = seed_used) {
  
  stopifnot(is.factor(train[[target]])) # check target is a factor
  set.seed(seed)

  
  spec <- boost_tree(trees = tune(), 
                     tree_depth = tune(), 
                     learn_rate = tune(),
                     min_n = tune(), 
                     sample_size = tune()) |>
    set_engine("lightgbm", num_leaves = tune()) |>
    set_mode("classification")
  
  lgbm_wf <- workflow() |>
    add_recipe(preprocessing_lgbm(train, target)) |>
    add_model(spec)
  
  # tune hyperparams and then finding best model
  tuned <- tune_lgbm(lgbm_wf, folds, metrics, method, size)
  # 1 SE rule: fewest trees within one standard error of the best score
  best  <- select_by_one_std_err(tuned, trees, metric = main_metric)
  
  # refit the best configuration on the whole learning set (?)
  final <- finalize_workflow(lgbm_wf, best) |> 
    fit(train)
  
  #output
  list(
    model       = final,
    best_params = best,
    cv_metrics  = collect_metrics(tuned) |> 
      dplyr::filter(.config == best$.config),
    tuning      = tuned
  )
}
