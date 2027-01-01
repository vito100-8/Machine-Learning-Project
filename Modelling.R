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
# Tuning functions
#----------------------------------------------------------


## wf : workflow (recipe + model), ranges : named list of hyperparameter ranges
## Output : tuning results, best parameters, and model refitted on the whole set
tune_select_and_fit <- function(wf, train, target, folds, ranges,
                       method = c("grid", "bayesian"),
                       size = 30, metrics, main_metric){
  method <- match.arg(method)
  
  params <- extract_parameter_set_dials(wf) 
  params <- do.call(update, c(list(params), ranges))
  
  if (method == "grid") {
    tuned <- tune_grid(wf,
              resamples = folds,
              grid = size,
              param_info = params,
              metrics = metrics)
  } else {
    # finalize gives a bound for RF param mtry (number of variables : 38)
    params <- finalize(params, select(train, -all_of(c(target, "person_id"))))
    tuned  <- tune_bayes(wf,
               resamples = folds,
               initial = 10,
               iter = size,
               param_info = params,
               metrics = metrics,
               control = control_bayes(no_improve = 8, save_pred = TRUE))
  }
  

  # 1 SE rule: fewest trees within one standard error of the best score
  best  <- select_by_one_std_err(tuned, trees, metric = main_metric)
  
  #refit the best model on the whole training set (?)
  final <- finalize_workflow(wf, best) |>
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
# Hyperparameter ranges
#----------------------------------------------------------

#plausible range of hyperparam values for each model

ranges_rf <- list(
  trees = trees(c(300L, 1500L)),
  min_n = min_n(c(1L, 40L))
)

ranges_xgb <- list(
  trees       = trees(c(200L, 2000L)),
  tree_depth  = tree_depth(c(3L, 8L)),
  learn_rate  = learn_rate(c(-2, -0.7)),      # in log10 scale
  min_n       = min_n(c(2L, 40L)),
  sample_size = sample_prop(c(0.6, 1))
)

ranges_lgbm <- list(
  trees       = trees(c(200L, 2000L)),
  tree_depth  = tree_depth(c(3L, 8L)),
  learn_rate  = learn_rate(c(-2, -0.7)),    
  min_n       = min_n(c(10L, 100L)),
  sample_size = sample_prop(c(0.6, 1)),
  num_leaves  = num_leaves(c(7L, 127L))
)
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
  
  
  tune_select_and_fit(rf_wf, train, target, folds, ranges_rf, method, size, metrics, main_metric)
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
  
  tune_select_and_fit(xgb_wf, train, target, folds, ranges_xgb, method, size, metrics, main_metric)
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
  
  tune_select_and_fit(lgbm_wf, train, target, folds, ranges_lgbm, method, size, metrics, main_metric)
}
