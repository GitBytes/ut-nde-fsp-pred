#-------------------------------------------------------
#- Filename: 00_fit_tidymodels.R
#- Author: Luke Durell
#- Date: 2/19/24 UPDATED for datahub paths 10/1/25 and issues with keras regularizer
#- Description: fitting suite of stat/ML models
#-------------------------------------------------------

#- [0] dependencies ------------------------------------

library(tidymodels)
library(iml)
library(here)
library(tensorflow)

# need glmnet, xgboost

# 10/1/25
# some challenges w tensor flow and install_tensorflow()

# found path with 
# library(reticulate)
# py_config()

# reinstalled tensorflow with
# source /Users/dure918/Library/Caches/org.R-project.R/R/reticulate/uv/cache/archive-v0/-RONiZZzh4rbUbftMSIf9/bin/activate   
# /Users/dure918/Library/Caches/org.R-project.R/R/reticulate/uv/cache/archive-v0/-RONiZZzh4rbUbftMSIf9/bin/python -m pip install tensorflow keras

here::i_am("code/01_model/02_fit_and_interpret/00_fit_tidymodels.R")

# also in this code we just show fitting the mlp with one penalty

# folders to read out
dir.create(here("results", "01_model_output"), showWarnings = F)
dir.create(here("results", "01_model_output", "02_fit_and_interpret_output"), showWarnings = F)
dir.create(here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output"), showWarnings = F)

tensorflow::set_random_seed(1) # for mlp
set.seed(1)

#- [1] prep data ------------------------------------
mcpc_dat <- readRDS(here("data", "01_model", "01_mcpc_dat_train_test.rds")) 

# create mcpc_split object
mcpc_split <- mcpc_dat |> 
  dplyr::select(-c(mcpc_number, index_0_based, sd_voltage, cond_weld_condition:cond_sample_validation, train_id)) |> 
  initial_split(prop = .75) # this prop is meaningless as will be updated below - in reality closer to 78%: mean(mcpc_dat$train_id)

# update with train_ids
mcpc_split$in_id <- which(mcpc_dat$train_id == 1)
# mcpc_split
# 
# # make sure training data matches the train id of mcpc_dat
# train_dat <- training(mcpc_split)
# sum(train_dat$mean_voltage != mcpc_dat$mean_voltage[which(mcpc_dat$train_id == 1)]) # should be zero
# test_dat <- testing(mcpc_split)
# sum(test_dat$mean_voltage != mcpc_dat$mean_voltage[which(mcpc_dat$train_id == 0)]) # should be zero

mcpc_train <- training(mcpc_split) 
mcpc_test <- testing(mcpc_split) 

# resampling scheme - 5 fold CV with 2 repeats
train_folds <- vfold_cv(mcpc_train, 
                        v = 5, 
                        repeats = 2)


#- [2] write recipes to be used with different models ------------------------------------

# simple recipe 
simple_recipe <- recipe(mean_voltage ~ ., data = mcpc_train)

# poly recipe (quadratic + 2-way ints)  
poly_recipe <- simple_recipe |>
  step_poly(all_predictors()) |>
  step_interact(~ all_predictors():all_predictors())

# PCA recipe (PCA on quadratic + 2-way ints)  
pca_recipe <- simple_recipe |>
  step_poly(all_predictors()) |>
  step_interact(~ all_predictors():all_predictors()) |> 
  step_normalize(all_numeric_predictors()) |> 
  step_pca(all_predictors())

# normalized recipe (for MLP)
norm_recipe <- simple_recipe |> 
  step_normalize(all_numeric_predictors())

#- [3] specify models and tuning grids ------------------------------------

#- [3.1] elastic net ------------------------------------

# model (penalty = 0 is not quite lm(), but close)
en_spec <- linear_reg(penalty = tune(), mixture = tune()) |>
  set_engine("glmnet")

# tuning parameters
en_grid <- grid_regular(penalty(), 
                        mixture(), 
                        levels = 6)

#- [3.2] random forest ------------------------------------

# model
rf_spec <- rand_forest(mtry = tune(), trees = tune(), min_n = tune()) |>
  set_engine("randomForest", importance = TRUE) |>
  set_mode("regression")

# tuning parameters
rf_grid <- grid_regular(dials::mtry(range = c(1, 6)),
                        trees(range = c(50, 500)),
                        min_n(range = c(2, 10)), 
                        levels = 3)

#- [3.3] xgboost ------------------------------------

# model
xgb_spec <- boost_tree(tree_depth = tune(), # accepting defaults for: min_n (min node size), loss_reduction, and stop_iter
                       trees = tune(), 
                       learn_rate = tune(), 
                       mtry = tune()) |> 
  set_engine("xgboost") |> 
  set_mode("regression")

# tuning parameters
xgb_grid <- grid_regular(tree_depth(range = c(1, 6)), # include 1 as "stump" - ISL pg 322 states performs well
                         trees(range = c(10, 20)), 
                         learn_rate(range = c(.01, .5)), 
                         mtry(range = c(2, 4)), # \sqrt p = sqrt(12) = 3.5
                         levels = c(3, 2, 4, 2)) # interested in larger grid for certain hyperparams

#- [3.4] mlp ------------------------------------

# model
mlp_spec <- mlp(hidden_units = tune(), # dropout not used as penalty is regularizing, activation is softmax
                penalty = tune(),
                epochs = tune()) |>
  set_engine("keras") |> 
  set_mode("regression")


# tuning parameters
mlp_grid <- grid_regular(hidden_units(range(5, 10)), # include 1 as "stump" - ISL pg 322 states performs well
                         penalty(),
                         epochs(range(10, 50)),
                         levels = 2)

#- [4] specify and tune over grid/equations per model ------------------------------------

# global settings: 
test_metrics <- yardstick::metric_set(
  yardstick::rmse, 
  yardstick::rsq, 
  yardstick::mae, 
  yardstick::mape
  )

# first define a control grid (?)
grid_ctrl <- control_grid(
  save_pred = TRUE, 
  save_workflow = TRUE
)

##- [4.1] elastic net - simple ------------------------------------

# specify workflow 
en_simple_wflow <- workflow() |> 
  add_model(en_spec) |> 
  add_recipe(simple_recipe)

# tune
en_simple_tuned <- en_simple_wflow |> 
  tune_grid(
    resamples = train_folds, 
    control = grid_ctrl, 
    grid = en_grid, 
    metrics = test_metrics
  )

# compare across levels 
autoplot(en_simple_tuned)

# select best hyperparameters
en_simple_best <- en_simple_tuned |> 
  select_best(metric = "rmse")

# select best workflow
en_simple_wflow_best <- en_simple_wflow |> 
  finalize_workflow(en_simple_best)

# fit best 
en_simple_fitted <- en_simple_wflow_best |> 
  fit(data = mcpc_train)

# predict best
en_simple_pred <- en_simple_fitted |> 
  predict(mcpc_test) 

# test prediction metrics
en_simple_pred_metrics <- en_simple_pred |> 
  dplyr::bind_cols(mcpc_test |>  dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> # compute test metrics
  bind_cols(model = "en_simple")

# train prediction metrics
en_simple_pred_metrics_train <- en_simple_fitted |> 
  predict(mcpc_train) |> 
  dplyr::bind_cols(mcpc_train |> dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> 
  bind_cols(model = "en_simple")

##- [4.2] elastic net - poly ------------------------------------

# specify workflow 
en_poly_wflow <- workflow() |> 
  add_model(en_spec) |> 
  add_recipe(poly_recipe)

# tune
en_poly_tuned <- en_poly_wflow |> 
  tune_grid(
    resamples = train_folds, 
    control = grid_ctrl, 
    grid = en_grid, 
    metrics = test_metrics
  )

# compare across levels 
autoplot(en_poly_tuned)

# select best hyperparameters
en_poly_best <- en_poly_tuned |> 
  select_best(metric = "rmse")

# select best workflow
en_poly_wflow_best <- en_poly_wflow |> 
  finalize_workflow(en_poly_best)

# fit best 
en_poly_fitted <- en_poly_wflow_best |> 
  fit(data = mcpc_train)
  # fit(data = bind_rows(mcpc_train, mcpc_test))

# look at model
xx <- extract_fit_parsnip(en_poly_fitted) |>  tidy()

# predict best
en_poly_pred <- en_poly_fitted |> 
  predict(mcpc_test) 

# prediction metrics
en_poly_pred_metrics <- en_poly_pred |> 
  dplyr::bind_cols(mcpc_test |>  dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> # compute test metrics
  bind_cols(model = "en_poly")

# train prediction metrics
en_poly_pred_metrics_train <- en_poly_fitted |> 
  predict(mcpc_train) |> 
  dplyr::bind_cols(mcpc_train |> dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> 
  bind_cols(model = "en_poly")

##- [4.3] elastic net - pca ------------------------------------

# specify workflow 
en_pca_wflow <- workflow() |> 
  add_model(en_spec) |> 
  add_recipe(pca_recipe)

# tune
en_pca_tuned <- en_pca_wflow |> 
  tune_grid(
    resamples = train_folds, 
    control = grid_ctrl, 
    grid = en_grid, 
    metrics = test_metrics
  )

# compare across levels 
autoplot(en_pca_tuned)

# select best hyperparameters
en_pca_best <- en_pca_tuned |> 
  select_best(metric = "rmse")

# select best workflow
en_pca_wflow_best <- en_pca_wflow |> 
  finalize_workflow(en_pca_best)

# fit best 
en_pca_fitted <- en_pca_wflow_best |> 
  fit(data = mcpc_train)
# fit(data = bind_rows(mcpc_train, mcpc_test))

# look at model
xx <- extract_fit_parsnip(en_pca_fitted) |>  tidy()

# predict best
en_pca_pred <- en_pca_fitted |> 
  predict(mcpc_test) 

# prediction metrics
en_pca_pred_metrics <- en_pca_pred |> 
  dplyr::bind_cols(mcpc_test |>  dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> # compute test metrics
  bind_cols(model = "en_pca")

# train prediction metrics
en_pca_pred_metrics_train <- en_pca_fitted |> 
  predict(mcpc_train) |> 
  dplyr::bind_cols(mcpc_train |> dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> 
  bind_cols(model = "en_pca")

##- [4.4] random forest ------------------------------------

# specify workflow 
rf_wflow <- workflow() |> 
  add_model(rf_spec) |> 
  add_recipe(simple_recipe)

# tune
rf_tuned <- rf_wflow |> 
  tune_grid(
    resamples = train_folds, 
    control = grid_ctrl, 
    grid = rf_grid, 
    metrics = test_metrics
  )

# compare across levels 
autoplot(rf_tuned)

# select best hyperparameters
rf_best <- rf_tuned |> 
  select_best(metric = "rmse")

# select best workflow
rf_wflow_best <- rf_wflow |> 
  finalize_workflow(rf_best)

# fit best 
rf_fitted <- rf_wflow_best |> 
  fit(data = mcpc_train)
# fit(data = bind_rows(mcpc_train, mcpc_test))

# look at model
# xx <- extract_fit_parsnip(rf_fitted) |>  tidy()

# predict best
rf_pred <- rf_fitted |> 
  predict(mcpc_test) 

# prediction metrics
rf_pred_metrics <- rf_pred |> 
  dplyr::bind_cols(mcpc_test |>  dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> # compute test metrics
  bind_cols(model = "rf")


# train prediction metrics
rf_pred_metrics_train <- rf_fitted |> 
  predict(mcpc_train) |> 
  dplyr::bind_cols(mcpc_train |> dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> 
  bind_cols(model = "rf")


##- [4.5] xgboost ------------------------------------

# specify workflow 
xgb_wflow <- workflow() |> 
  add_model(xgb_spec) |> 
  add_recipe(simple_recipe)

# tune
xgb_tuned <- xgb_wflow |> 
  tune_grid(
    resamples = train_folds, 
    control = grid_ctrl, 
    grid = xgb_grid, 
    metrics = test_metrics
  )

# compare across levels 
autoplot(xgb_tuned)

# select best hyperparameters
xgb_best <- xgb_tuned |> 
  select_best(metric = "rmse")

# select best workflow
xgb_wflow_best <- xgb_wflow |> 
  finalize_workflow(xgb_best)

# fit best 
xgb_fitted <- xgb_wflow_best |> 
  fit(data = mcpc_train)
# fit(data = bind_rows(mcpc_train, mcpc_test))

# look at model
# xx <- extract_fit_parsnip(xgb_fitted) |>  tidy()

# predict best
xgb_pred <- xgb_fitted |> 
  predict(mcpc_test) 

# prediction metrics
xgb_pred_metrics <- xgb_pred |> 
  dplyr::bind_cols(mcpc_test |>  dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> # compute test metrics
  bind_cols(model = "xgb")

# train prediction metrics
xgb_pred_metrics_train <- xgb_fitted |> 
  predict(mcpc_train) |> 
  dplyr::bind_cols(mcpc_train |> dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> 
  bind_cols(model = "xgb")


##- [4.6] mlp ------------------------------------


# 10/1/25 UPDATE: penalty breaks 
# instead, just use a regularizer in the set_engine step
# if future want to tune penalty, need to repeat over different choices
# original tune choices were 1e-10 and 1

# model
mlp_spec <- mlp(hidden_units = tune(), # dropout not used as penalty is regularizing, activation is softmax
                # penalty = tune(), # 10/1/25 UPDATE: penalty breaks 
                epochs = tune()) |>
  # set_engine("keras") |> 
  set_engine("keras", regularizer = tf$keras$regularizers$L2(1e-10)) |> # 
  set_mode("regression")

# tuning parameters
mlp_grid <- grid_regular(hidden_units(range(5, 10)),
                         # penalty(), # 10/1/25 UPDATE: penalty breaks 
                         epochs(range(10, 50)),
                         levels = 2)

# specify workflow 
mlp_wflow <- workflow() |> 
  add_model(mlp_spec) |> 
  add_recipe(norm_recipe)

# tune
mlp_tuned <- mlp_wflow |> 
  tune_grid(
    resamples = train_folds, 
    control = grid_ctrl, 
    grid = mlp_grid, 
    metrics = test_metrics
  )

# select best hyperparameters
mlp_best <- mlp_tuned |> 
  select_best(metric = "rmse")

# select best workflow
mlp_wflow_best <- mlp_wflow |>
  finalize_workflow(mlp_best)

# fit best 
mlp_fitted <- mlp_wflow_best |> 
  fit(data = mcpc_train)
# fit(data = bind_rows(mcpc_train, mcpc_test))

# look at model
# xx <- extract_fit_parsnip(mlp_fitted) |>  tidy()

# predict best
mlp_pred <- mlp_fitted |> 
  predict(mcpc_test) 

# prediction metrics
mlp_pred_metrics <- mlp_pred |> 
  dplyr::bind_cols(mcpc_test |>  dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> # compute test metrics
  bind_cols(model = "mlp")

# train prediction metrics
mlp_pred_metrics_train <- mlp_fitted |> 
  predict(mcpc_train) |> 
  dplyr::bind_cols(mcpc_train |> dplyr::select(mean_voltage)) |> 
  test_metrics(truth = mean_voltage, .pred) |> 
  bind_cols(model = "mlp")



#- [5] redo for plotting training performance ------------------------------------
# testing out code for future workflow map. Want to compare models by train, not just test. 
# "hacky" version of this in 01_eval_interpret_tidymodels.R, but in the future, the following
# code would be better for initial fitting. 

# # list of test metrics
# test_metrics <- yardstick::metric_set(yardstick::rmse,
#                                       yardstick::rsq,
#                                       yardstick::mae,
#                                       yardstick::mape)
# 
# # list of recipes
# preprocs <- list(
#   # simple = simple_recipe,
#   # poly = poly_recipe,
#   # pca = pca_recipe,
#   simple = simple_recipe,
#   simple = simple_recipe
#   # norm = norm_recipe
# )
# 
# # list of models to match recipes
# mods <- list(
#   # en = en_spec, 
#   # en = en_spec,
#   # en = en_spec, 
#   rf = rf_spec,
#   xgb = xgb_spec
#   # mlp = mlp_spec
# )
# 
# # workflow set
# all_workflows <- workflowsets::workflow_set(
#   preproc = preprocs, 
#   models = mods, 
#   cross = FALSE
# )
# 
# # add grids to workflow set
# all_workflows <- all_workflows %>%
#   # workflowsets::option_add(id = "simple_en", grid = en_grid) |> 
#   # workflowsets::option_add(id = "poly_en", grid = en_grid) |> 
#   # workflowsets::option_add(id = "pca_en", grid = en_grid) |> 
#   workflowsets::option_add(id = "simple_rf", grid = rf_grid) |> 
#   workflowsets::option_add(id = "simple_xgb", grid = xgb_grid)
#   # workflowsets::option_add(id = "norm_mlp", grid = mlp_grid)
# 
# # map workflow
# all_workflows_res <- all_workflows |> 
#   workflowsets::workflow_map(fn = "tune_grid",
#                              resamples = train_folds,
#                              # control = tune::control_grid(parallel_over = "resamples"),
#                              seed = 1,
#                              verbose = TRUE,
#                              metrics = test_metrics)
# 
# # all_workflows_res |> 
# #   collect_metrics() |> 
# #   ggplot(aes(x = wflow_id, y = ))
#   
# # workflowsets::autoplot(all_workflows_res, metric = "rsq", id = "simple_rf")
# 
# workflowsets::autoplot(all_workflows_res, select_best = TRUE, type = "performance") +
#   theme_bw()


#- [6] read out fitted info fitted models and read out data ------------------------------------

# test metrics across best models
all_pred_metrics <- bind_rows(en_simple_pred_metrics, 
                              en_poly_pred_metrics, 
                              en_pca_pred_metrics, 
                              rf_pred_metrics, 
                              xgb_pred_metrics, 
                              mlp_pred_metrics)

saveRDS(all_pred_metrics, here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output", "pred_metrics_test.rds"))


# train metrics across best models
all_pred_metrics_train <- bind_rows(en_simple_pred_metrics_train, 
                                    en_poly_pred_metrics_train, 
                                    en_pca_pred_metrics_train, 
                                    rf_pred_metrics_train, 
                                    xgb_pred_metrics_train, 
                                    mlp_pred_metrics_train)

saveRDS(all_pred_metrics_train, here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output", "pred_metrics_train.rds"))


# fitted models
fitted_mods <- list(
  en_simple_fitted = en_simple_fitted,
  en_poly_fitted = en_poly_fitted,
  en_pca_fitted = en_pca_fitted,
  rf_fitted = rf_fitted,
  xgb_fitted = xgb_fitted,
  mlp_fitted = mlp_fitted
)

saveRDS(fitted_mods, here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output", "fitted_mods.rds"))



# best wflows per model
wflows <- list(en_simple_wflow_best = en_simple_wflow_best,
               en_poly_wflow_best = en_poly_wflow_best,
               en_pca_wflow_best = en_pca_wflow_best,
               rf_wflow_best = rf_wflow_best,
               xgb_wflow_best = xgb_wflow_best,
               mlp_wflow_best = mlp_wflow_best)

saveRDS(wflows, here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output", "wflows.rds"))

# data 
saveRDS(mcpc_split, here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output", "mcpc_split_data.rds"))





