rm(list = ls())  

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


# ---- Preprocessing (re-estimated inside each CV fold) ----
# Logical NAs are already coded: -1 (numeric) and "Non Applicable" (category).
build_xbg <- function(train, target, id = "person_id") {
  recipe(reformulate(".", response = target), data = train) |>
    update_role(any_of(id), new_role = "id") |>
    step_dummy(all_nominal_predictors(), one_hot = TRUE) |>   #dummy for categorical values
    step_unknown(all_nominal_predictors()) |>                  # random NA -> "unknown"
    step_indicate_na(all_numeric_predictors()) |>               # flag random numeric NA
    step_novel(all_nominal_predictors())                      # levels unseen in training
}

# ---- Tuning: grid or Bayesian ----
tune_xgb <- function(wf, folds, metrics, method = c("grid", "bayes"), size = 20) {
  method <- match.arg(method)
  
  params <- extract_parameter_set_dials(wf) |>
    update(
      tree_depth  = tree_depth(c(3L, 8L)),
      learn_rate  = learn_rate(c(-2, -0.7)),  # log10: 0.01 to 0.2
      min_n       = min_n(c(2L, 40L)),
      sample_size = sample_prop(c(0.6, 1))
    )
  
  if (method == "grid") {
    tune_grid(wf, resamples = folds, grid = size,
              param_info = params, metrics = metrics)
  } else {
    # 8 starting points, then up to `size` Bayesian iterations
    tune_bayes(wf, resamples = folds, initial = 8, iter = size,
               param_info = params, metrics = metrics,
               control = control_bayes(no_improve = 8))
  }
}

# XGB model 
fit_xgb <- function(train, test, target, v = 5,
                    method = "grid", size = 20, seed = 123) {
  set.seed(seed)
  train <- filter(train, !is.na(.data[[target]]))
  
  classif <- !is.numeric(train[[target]])
  if (classif) {
    train[[target]] <- factor(train[[target]])
    if (target %in% names(test)) {
      test[[target]] <- factor(test[[target]], levels = levels(train[[target]]))
    }
  }
  
  # the first metric is the one used to pick the best model
  metrics <- if (classif) metric_set(mn_log_loss, roc_auc, accuracy)
  else metric_set(rmse, mae, rsq)
  main_metric <- if (classif) "mn_log_loss" else "rmse"
  
  folds <- if (classif) vfold_cv(train, v = v, strata = all_of(target))
  else vfold_cv(train, v = v)
  
  # early stopping chooses the number of trees (up to 1000)
  spec <- boost_tree(trees = 1000, stop_iter = 30,
                     tree_depth = tune(), learn_rate = tune(),
                     min_n = tune(), sample_size = tune()) |>
    set_engine("xgboost", validation = 0.1,
               nthread = max(1, parallel::detectCores() - 1, na.rm = TRUE)) |>
    set_mode(if (classif) "classification" else "regression")
  
  wf <- workflow() |>
    add_recipe(build_xgb(train, target)) |>
    add_model(spec)
  
  tuned <- tune_xgb(wf, folds, metrics, method, size)
  best  <- select_best(tuned, metric = main_metric)
  
  # refit the best model on the whole learning set
  final <- finalize_workflow(wf, best) |> fit(train)
  preds <- augment(final, new_data = test)
  
  list(
    model       = final,
    best_params = best,
    cv_metrics  = collect_metrics(tuned) |> filter(.config == best$.config),
    predictions = preds,
    tuning      = tuned
  )
}



#-------------------------------------------------------
# Functions for Light GBM
#-------------------------------------------------------