#-------------------------------------------------------
#- Filename: 01_eval_interpret_tidymodels.R
#- Author: Luke Durell
#- Date: 1/19/24 UPDATED for datahub paths 10/1/25
#- Description: create performance plots, RF importance plots
#-------------------------------------------------------

#- [0] dependencies ------------------------------------

library(tidymodels)
library(stringr)
library(iml)
library(here)
library(randomForest) # for var imp plot

# set up 
dir.create(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output"), showWarnings = F)
dir.create(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "ale_plots"), showWarnings = F)
dir.create(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "line_plots"), showWarnings = F)
       
here::i_am("code/01_model/02_fit_and_interpret/01_eval_interpret_tidymodels.R")

tensorflow::set_random_seed(1) # for mlp
set.seed(1)

#- [1] read in fitted objs ------------------------------------

# prediction metrics
pred_metrics_test <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output", "pred_metrics_test.rds"))
pred_metrics_train <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output", "pred_metrics_train.rds"))

# fitted models
fitted_mods <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output", "fitted_mods.rds"))

# best trained workflows
wflows <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output", "wflows.rds"))

# train/test split data
mcpc_split <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "00_fit_tidymodels_output", "mcpc_split_data.rds"))

# original wrangled data with condition label for plotting
mcpc_dat <- readRDS(here("data", "01_model", "01_mcpc_dat_train_test.rds")) # cond_sample_validation has been filtered in 00_train_test_split.R

mcpc_dat <- mcpc_dat |> 
  mutate(cond_label = paste0(cond_weld_condition, ", ", cond_temp_C, "\u00B0C, ", cond_traverse_velocity_ipm, "ipm, ", cond_force_lbs, "lbs"))


  # dplyr::select(-c(index_0_based, sd_voltage, cond_weld_condition:cond_sample_validation))
  
#- [2] computing training prediction metrics and compare across models------------------------------------

# need to compute training metrics (skipped in 00_fit_tidymodels.R - in future should capture these)
# set.seed(1)
# tensorflow::set_random_seed(19) # for mlp

# define test metrics
test_metrics <- yardstick::metric_set(rmse, rsq, mae, mape)

# define training data
mcpc_train <- rsample::training(mcpc_split)
mcpc_test <- rsample::testing(mcpc_split)

# # init empty dataframe
# pred_metrics_train <- data.frame()
# 
# # loop over wflows and fill dataframe with results - takes ~3 mins b/c fitting the MLP
# for (i in 1:length(wflows)) {
#   
#   wflow <- wflows[[i]]
#   name <- str_extract(names(wflows)[i], ".*(?=_wflow_best)") # drop wflow_best off end of name
#   
#   pred_metrics_wflow <- wflow |> 
#     fit(data = mcpc_train) |> 
#     predict(mcpc_train) |> 
#     dplyr::bind_cols(mcpc_train |> dplyr::select(mean_voltage)) |> 
#     test_metrics(truth = mean_voltage, .pred) |> 
#     bind_cols(model = name)
#   
#   pred_metrics_train <- bind_rows(pred_metrics_train, pred_metrics_wflow)
# }

# update model ordering by MAE
mae_only_train <- pred_metrics_train |> 
  as.data.frame() |> 
  filter(.metric == "mae")

model_order_train <- mae_only_train$model[order(mae_only_train$.estimate)] # vector to factorize and order: RF is best

metric_plot_train <- pred_metrics_train |> 
  as.data.frame() |> 
  mutate(model = factor(model, levels = model_order_train)) |> 
  ggplot(aes(x = model, y = .estimate, color = model)) +
  geom_point() +
  # geom_point(aes(x = factor(model, level = model_order))) + # order by lowest MAE
  facet_wrap(~.metric, scales = "free_y") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(title = "RF and xgboost perform best across regression metrics (train data)") +
  ylab("metric")

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "compare_models_metrics_plot_train.png"), 
       metric_plot_train, 
       width = 13.8*.75,
       height = 9.17*.5)

# different title and dimensions for paper
metric_plot_train_paper <- pred_metrics_train |> 
  as.data.frame() |> 
  mutate(model = factor(model, levels = model_order_train)) |> 
  ggplot(aes(x = model, y = .estimate)) +
  geom_point(size = 2) +
  # geom_point() +
  # geom_point(aes(x = factor(model, level = model_order))) + # order by lowest MAE
  facet_wrap(~.metric, scales = "free_y") +
  theme_bw() +
  theme(
    text = element_text(size = 20),
    axis.title.x = element_text(size = 24),
    axis.title.y = element_text(size = 24),
    axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1) 
  ) +
  labs(y = "Metric", x = "Model", color = "Model")

metric_plot_train_paper

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "compare_models_metrics_plot_train_paper.pdf"), 
       metric_plot_train_paper, 
       width = 6,
       height = 4.5)


#- [3] compare TEST prediction metrics across models------------------------------------

# update model ordering by MAE
# mae_only <- pred_metrics |> 
#   as.data.frame() |> 
#   filter(.metric == "mae")
# 
# model_order <- mae_only$model[order(mae_only$.estimate)] # vector to factorize and order: RF is best

metric_plot <- pred_metrics_test |> 
  as.data.frame() |> 
  # mutate(model = factor(model, levels = model_order)) |> 
  mutate(model = factor(model, levels = model_order_train)) |> 
  ggplot(aes(x = model, y = .estimate, color = model)) +
  geom_point() +
  # geom_point(aes(x = factor(model, level = model_order))) + # order by lowest MAE
  facet_wrap(~.metric, scales = "free_y") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)) +
  labs(title = "RF and elastic net perform best across regression metrics (test data)") +
  ylab("metric")

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "compare_models_metrics_plot_test.png"), 
       metric_plot, 
       width = 13.8*.75,
       height = 9.17*.5)



#- [4] obtain data set with test/train predictions for rf and xgb ------------------------------------

# mcpc_train in_id has been constructed to matche mcpc_dat, see 00_fit_tidymodels line 28

set.seed(1) # make sure seed is set before fitting!
# fit RF
# rf_fitted <- wflows$rf_wflow_best |> 
#   fit(data = mcpc_train)

rf_fitted <- fitted_mods$rf_fitted

rf_train_pred <- rf_fitted |> predict(mcpc_train) # train predictions
rf_test_pred <- rf_fitted |> predict(mcpc_test) # test predictions

# fit xgb
# xgb_fitted <- wflows$xgb_wflow_best |> 
#   fit(data = mcpc_train)

xgb_fitted <- fitted_mods$xgb_fitted

xgb_train_pred <- xgb_fitted |> predict(mcpc_train) # train predictions
xgb_test_pred <- xgb_fitted |> predict(mcpc_test) # test predictions

# bind together with mcpc_dat for plotting, etc.
mcpc_dat_train_id <- mcpc_dat |> dplyr::filter(train_id==1)
mcpc_dat_test_id <- mcpc_dat |> dplyr::filter(train_id==0)

mcpc_dat_train_join <- mcpc_dat_train_id |> 
  bind_cols(rf_pred = rf_train_pred$.pred, 
            xgb_pred = xgb_train_pred$.pred)

mcpc_dat_test_join <- mcpc_dat_test_id |> 
  bind_cols(rf_pred = rf_test_pred$.pred, 
            xgb_pred = xgb_test_pred$.pred)

# this is the dataset with predictions for train/test and both model types for future plotting
mcpc_dat_pred <- bind_rows(mcpc_dat_train_join, 
                           mcpc_dat_test_join)

saveRDS(mcpc_dat_pred, here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "mcpc_dat_pred.rds"))
write.csv(mcpc_dat_pred, here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "mcpc_dat_pred.csv"), row.names = F)

#- [5] pred vs true TEST ------------------------------------

##- [5.1] pred vs true RF (test) ------------------------------------

pred_obs_plot_RF <- mcpc_dat_pred |> 
  dplyr::filter(mcpc_dat_pred$train_id == 0) |> 
  ggplot(aes(x = mean_voltage, y = rf_pred, color = cond_label)) + 
  geom_abline(color = "gray50", lty = 2) + 
  geom_point(alpha = 0.5) + 
  coord_obs_pred() + 
  labs(title = "RF observed vs. predicted plot", x = "observed", y = "predicted") +
  # labs(title = "RF predicts with low bias, although variability increases with magnitude", x = "observed", y = "predicted") +
  theme_bw()
# pred_obs_plot_RF

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "obs_vs_pred_RF.png"), 
       pred_obs_plot_RF, 
       width = 13.8*.75,
       height = 9.17*.65)

# redo for paper
pred_obs_plot_RF <- mcpc_dat_pred |> 
  dplyr::filter(mcpc_dat_pred$train_id == 0) |> 
  ggplot(aes(x = mean_voltage, y = rf_pred, color = cond_weld_condition)) + 
  geom_abline(color = "gray50", lty = 2) + 
  geom_point(alpha = 0.5) + 
  coord_obs_pred() + 
  labs(x = "Observed", y = "Predicted", color = "Condition") +
  # labs(title = "RF predicts with low bias, although variability increases with magnitude", x = "observed", y = "predicted") +
  theme_bw() +
  theme(
    text = element_text(size = 12),
    axis.title.x = element_text(size = 14),
    axis.title.y = element_text(size = 14),
  ) +
  guides(color = guide_legend(override.aes = list(alpha = 1))) # override the alpha in legend

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "obs_vs_pred_RF_paper.pdf"), 
       pred_obs_plot_RF, 
       width = 6,
       height = 4)

##- [5.2] pred vs true xgb (test) ------------------------------------

pred_obs_plot_xgb <- mcpc_dat_pred |> 
  dplyr::filter(mcpc_dat_pred$train_id == 0) |> 
  ggplot(aes(x = mean_voltage, y = xgb_pred, color = cond_label)) + 
  geom_abline(color = "gray50", lty = 2) + 
  geom_point(alpha = 0.5) + 
  coord_obs_pred() + 
  labs(title = "xgboost observed vs. predicted plot", x = "observed", y = "predicted") +
  # labs(title = "xgb predicts with low bias, and some outliers are present", x = "observed", y = "predicted") +
  theme_bw()

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "obs_vs_pred_xgb.png"), 
       pred_obs_plot_xgb, 
       width = 13.8*.75,
       height = 9.17*.65)


#- [5] RF-based importance ------------------------------------
randomForest_obj <- extract_fit_parsnip(rf_fitted)$fit # extract rf obj
rf_imp <- varImpPlot(randomForest_obj, type = 1) # obtain % inc MSE

# get into data frame for wrangling names
rf_imp_df <- data.frame(
  var = attributes(rf_imp)$dimnames[[1]], # process params
  pct_inc_MSE = c(rf_imp) # pct inc mse value
  ) |> 
  mutate(var_clean = case_when( # clean up names
    var == "pp_forge_position_mm" ~ "Forge Pos (mm)",
    var == "pp_traverse_velocity_mm_min" ~ "Traverse Vel (mm/min)",
    var == "pp_forge_velocity_mm_min" ~ "Forge Vel (mm/min)",
    var == "pp_traverse_force_N" ~ "Traverse Force (N)",
    var == "pp_cross_feed_force_N" ~ "Cross Feed Force (N)",
    var == "pp_forge_force_N" ~ "Forge Force (N)",
    var == "pp_spindle_speed_RPM" ~ "Spindle Speed (RPM)",
    var == "pp_spindle_torque_Nm" ~ "Spindle Torque (Nm)",
    var == "pp_spindle_power_kW" ~ "Spindle Power (kW)",
    var == "pp_traverse_power_kW" ~ "Traverse Power (kW)",
    var == "pp_tool_temperature_C" ~ "Tool Temp (C)",
    var == "index_0_based_registered_01" ~ "Index Location"
  )) |> 
  mutate(var_clean = factor(var_clean, levels = var_clean[order(pct_inc_MSE)])) # factor needed to order var imp plot

rf_imp_plot <- rf_imp_df |> 
  ggplot(aes(x = pct_inc_MSE, y = var_clean)) +
  geom_point() +
  theme_bw() +
  # labs(title = "Tool Temp, Spindle Torque, and Spindle Speed are top parameters", 
  labs(title = "RF Variable Importance Plot",
       x = "% Increase MSE when parameter excluded", 
       y = "Process Parameter")

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "rf_imp_plot.png"), 
       rf_imp_plot, 
       width = 13.8*.75,
       height = 9.17*.65)

# full names for paper
rf_imp_df_paper <- data.frame(
  var = attributes(rf_imp)$dimnames[[1]], # process params
  pct_inc_MSE = c(rf_imp) # pct inc mse value
) |> 
  mutate(var_clean = case_when( # clean up names
    var == "pp_forge_position_mm" ~ "Forge Position",
    var == "pp_traverse_velocity_mm_min" ~ "Traverse Velocity",
    var == "pp_forge_velocity_mm_min" ~ "Forge Velocity",
    var == "pp_traverse_force_N" ~ "Traverse Force",
    var == "pp_cross_feed_force_N" ~ "Cross Feed Force",
    var == "pp_forge_force_N" ~ "Forge Force",
    var == "pp_spindle_speed_RPM" ~ "Spindle Speed",
    var == "pp_spindle_torque_Nm" ~ "Spindle Torque",
    var == "pp_spindle_power_kW" ~ "Spindle Power",
    var == "pp_traverse_power_kW" ~ "Traverse Power",
    var == "pp_tool_temperature_C" ~ "Tool Temperature",
    var == "index_0_based_registered_01" ~ "Index Location"
  )) |> 
  mutate(var_clean = factor(var_clean, levels = var_clean[order(pct_inc_MSE)])) # factor needed to order var imp plot

# redo for paper
rf_imp_plot_paper <- rf_imp_df_paper |> 
  ggplot(aes(x = pct_inc_MSE, y = var_clean)) +
  geom_point() +
  theme_bw() +
  # labs(title = "Tool Temp, Spindle Torque, and Spindle Speed are top parameters", 
  labs(x = "% Increase MSE when Parameter Excluded", 
       y = "Process Parameter") +
  theme(
    axis.title.y = element_blank()
  )


ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "rf_imp_plot_paper.pdf"), 
       rf_imp_plot_paper, 
       width = 5, 
       height = 3)
       

saveRDS(randomForest_obj, here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "randomForest_obj.rds"))

#- [6] ALE plots ------------------------------------

# specify training data and fitted model
mcpc_train <- training(mcpc_split)


# fitted_mod <- wflows$rf_wflow_best |> 
#   fit(data = mcpc_train)

fitted_mod <- fitted_mods$rf_fitted


# define pred fun
pred_fun <- function(mod, newdata) {
  predict(fitted_mod, newdata)$.pred # numeric vector output (prob of 1 = virus)
}

# define iml predictor
iml_predictor <- Predictor$new(
  model = fitted_mod, 
  data = mcpc_train |> dplyr::select(-mean_voltage), 
  y = pull(mcpc_train, mean_voltage), 
  predict.function = pred_fun, 
  class = "regression"
)

# feature name lookup table for clean plot names
lookup <- data.frame(var = colnames(mcpc_train)[-1]) |> 
  mutate(var_clean = case_when( # clean up names
    var == "pp_forge_position_mm" ~ "Forge Position (mm)",
    var == "pp_traverse_velocity_mm_min" ~ "Traverse Velocity (mm/min)",
    var == "pp_forge_velocity_mm_min" ~ "Forge Velocity (mm/min)",
    var == "pp_traverse_force_N" ~ "Traverse Force (N)",
    var == "pp_cross_feed_force_N" ~ "Cross Feed Force (N)",
    var == "pp_forge_force_N" ~ "Forge Force (N)",
    var == "pp_spindle_speed_RPM" ~ "Spindle Speed (RPM)",
    var == "pp_spindle_torque_Nm" ~ "Spindle Torque (Nm)",
    var == "pp_spindle_power_kW" ~ "Spindle Power (kW)",
    var == "pp_traverse_power_kW" ~ "Traverse Power (kW)",
    var == "pp_tool_temperature_C" ~ "Tool Temperature (C)",
    var == "index_0_based_registered_01" ~ "Index Location"
  ))

# function to take predictor name and create ale plot
ale_plotter <- function(indx) {
  
  feature_name <- lookup[indx, 1]
  feature_name_clean <- lookup[indx, 2]
  
  FE_obj <- FeatureEffect$new(
    predictor = iml_predictor, 
    # feature = "pp_spindle_speed_RPM", 
    feature = feature_name, 
    method = "ale",
    # method = "pdp+ice", 
    grid.size = 20
  )

  # center ICE?
  # var_vec <- data.frame(iml_predictor$data$X)[,"index_0_based_registered_01"] # obtain vector of variable of interest
  # FE_obj$center(min(var_vec))
  
  # plot(FE_obj) + theme_bw() + labs(y = "ALE on mean absolute voltage", x = feature_name_clean)
  plot(FE_obj) + theme_bw() + xlab(feature_name_clean) + scale_y_continuous(name="ALE on mean absolute voltage") # weird way to update ylab https://github.com/christophM/iml/issues/70
  # plot(FE_obj) + theme_bw() + xlab(feature_name_clean) + ylab("ALE on mean absolute voltage")
  
}

# loop over lookup table, create plots and save out

for (i in 1:dim(lookup)[1]) {
  ale_plot <- ale_plotter(i)
  ggsave(paste0(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "ale_plots"), "/", lookup[i, 1], ".png"), 
         ale_plot, 
         width = 13.8*.75,
         height = 9.17*.65)
  
}


#- [7] line plot ------------------------------------

# line plot to identify if test predictions capture local trends

plot_fp <- here("results","01_model_output","02_fit_and_interpret_output","01_eval_interpret_tidymodels_output","line_plots")


# reorder mcpc_number factor by cond for plotting
# need to order MCPC number by condition 
levs <- mcpc_dat_pred %>% 
  group_by(mcpc_number) %>% 
  summarize(cond = unique(cond_label)) %>% # obtain conditions
  arrange(cond) %>% # reorder so first levels of mcpc number correspond to condition 1 and so on
  select(mcpc_number) %>%
  unlist() # unlist into a vector for calling in `factor()`

# bind together data - pivot long into train, test, and test_pred
mcpc_dat_with_row_predictions <- mcpc_dat_pred |> 
  dplyr::mutate(set = case_when(
    train_id == 1 ~ "train", 
    TRUE ~ "test"
  )) |> 
  dplyr::select(mean_voltage, mcpc_number, index_0_based_registered_01, cond_label, rf_pred, set) |>
  pivot_longer(c(mean_voltage, rf_pred), names_to = "obs_type", values_to = "mean_voltage") |> # pivot predictions and observed
  dplyr::mutate(set = paste0(set, "_", obs_type)) |> 
  dplyr::filter(set != "train_rf_pred") |> 
  dplyr::mutate(set = case_when( # update names
    set == "train_mean_voltage" ~ "train",
    set == "test_mean_voltage" ~ "test",
    TRUE ~ "pred"
  )) |> 
  dplyr::select(-obs_type) |> 
  dplyr::mutate(mcpc_number = factor(mcpc_number, levels = levs)) # update mcpc factor orderings for fancy plotting

# without predictions (for plotting)
mcpc_dat_with_row_predictions_no_pred <- mcpc_dat_with_row_predictions |> 
  dplyr::filter(set != "pred")

# wide pred-test (for plotting vertical lines)
mcpc_dat_wide <- mcpc_dat_with_row_predictions |>
  pivot_wider(names_from = set, values_from = mean_voltage) |> 
  dplyr::select(-train) |> 
  na.omit()

##- [7.1] fixed facets ------------------------------------
# overall line plot - fixed facets
lineplot_overall_fixed <- mcpc_dat_with_row_predictions |> 
  ggplot() + 
  geom_point(aes(x = index_0_based_registered_01, y = mean_voltage, shape = set, color = cond_label)) +
  geom_line(data = mcpc_dat_with_row_predictions_no_pred, aes(x = index_0_based_registered_01, y = mean_voltage)) +
  scale_shape_manual(values=c(8, 1, 16))+
  # geom_line(data = mcpc_dat_nopred, aes(x = index_0_based_registered_01, y = mean_voltage))
  theme_bw() +
  geom_segment(data = mcpc_dat_wide, aes(x = index_0_based_registered_01, y = pred, yend = test), 
               color = "red") + # add vertical segments for pred-true
  labs(x = "bounding-box index/''slice''", 
       y = "mean abs voltage", 
       title = "train, test, and predicted test values") +
  facet_wrap(~mcpc_number, scales = "fixed")

# read out static plot
ggsave(paste0(here(plot_fp), "/", "overall_fixed", ".png"),
       lineplot_overall_fixed, 
       height = 7*1.5, width = 8.5*1.5)

##- [7.2] free facets ------------------------------------
# overall line plot - free facets
lineplot_overall_free <- mcpc_dat_with_row_predictions |> 
  ggplot() + 
  geom_point(aes(x = index_0_based_registered_01, y = mean_voltage, shape = set, color = cond_label)) +
  geom_line(data = mcpc_dat_with_row_predictions_no_pred, aes(x = index_0_based_registered_01, y = mean_voltage)) +
  scale_shape_manual(values=c(8, 1, 16))+
  # geom_line(data = mcpc_dat_nopred, aes(x = index_0_based_registered_01, y = mean_voltage))
  theme_bw() +
  geom_segment(data = mcpc_dat_wide, aes(x = index_0_based_registered_01, y = pred, yend = test), 
               color = "red") + # add vertical segments for pred-true
  labs(x = "bounding-box index/''slice''", 
       y = "mean abs voltage", 
       title = "train, test, and predicted test values") +
  facet_wrap(~mcpc_number, scales = "free")


# read out static plot
ggsave(paste0(here(plot_fp), "/", "overall_free", ".png"),
       lineplot_overall_free, 
       height = 7*1.5, width = 8.5*1.5)

##- [7.3] per-mcpc zoom in ------------------------------------
# per-mcpc zoomed in 

# line plots (per mcpc) 
mcpc_numbers <- unique(mcpc_dat_with_row_predictions$mcpc_number)

for (i in 1:length(mcpc_numbers)) {
  
  mcpc_num <- mcpc_numbers[i]
  cond_lab <- mcpc_numbers[i]
  
  # mcpc-specific
  mcpc_dat_with_row_predictions_i <- mcpc_dat_with_row_predictions |> dplyr::filter(mcpc_number == mcpc_num)
  mcpc_dat_with_row_predictions_no_pred_i <- mcpc_dat_with_row_predictions_no_pred |> dplyr::filter(mcpc_number == mcpc_num)
  mcpc_dat_wide_i <- mcpc_dat_wide |> dplyr::filter(mcpc_number == mcpc_num)
  
  cond_lab <- unique(mcpc_dat_with_row_predictions_i$cond_label)
  
  mcpc_plot_i <- mcpc_dat_with_row_predictions_i |> 
    ggplot() + 
    geom_point(aes(x = index_0_based_registered_01, y = mean_voltage, shape = set)) +
    geom_line(data = mcpc_dat_with_row_predictions_no_pred_i, aes(x = index_0_based_registered_01, y = mean_voltage)) +
    scale_shape_manual(values=c(8, 1, 16))+
    # geom_line(data = mcpc_dat_nopred, aes(x = index_0_based_registered_01, y = mean_voltage))
    theme_bw() +
    geom_segment(data = mcpc_dat_wide_i, aes(x = index_0_based_registered_01, y = pred, yend = test), 
                 color = "red") + # add vertical segments for pred-true
    labs(x = "bounding-box index/''slice''", 
         y = "mean abs voltage", 
         title = paste0(mcpc_num, "\n", cond_lab), 
         subtitle = "Train, test, and predicted values")
  
  # read out static plot
  ggsave(paste0(here(plot_fp), "/", mcpc_num, ".png"),
         mcpc_plot_i, 
         height = 7, width = 8.5)
  
}




#- [8] prediction intervals ------------------------------------

##- [8.1] original PI function ------------------------------------
# https://github.com/haozhestat/RFIntervals
RFOOBInterval <- function(x, 
                          y, 
                          x0, 
                          ntree = 1000, 
                          alpha = 0.10, 
                          symmetry = TRUE,
                          mtry = if (!is.null(y) && !is.factor(y))
                            max(floor(ncol(x)/3), 1) else floor(sqrt(ncol(x))), 
                          nodesize = if (!is.null(y) && !is.factor(y)) 5 else 1){
  x <- as.matrix(x)
  x0 <- as.matrix(x0)
  colnames(x) <- 1:ncol(x)
  rownames(x) <- 1:nrow(x)
  colnames(x0) <- 1:ncol(x0)
  rownames(x0) <- 1:nrow(x0)
  
  n = nrow(x)
  ntest = nrow(x0)
  
  rf = randomForest(x=x, y=y, ntree=ntree, mtry = mtry, nodesize = nodesize,
                    keep.forest=TRUE, keep.inbag=TRUE)
  
  test_pred <- predict(rf, x0)
  oob_abs_error = sort(abs(y - rf$predicted))
  oob_error = sort(y - rf$predicted)
  
  upper_pred = rep(NA, ntest)
  lower_pred = rep(NA, ntest)
  
  ## symmetry = TRUE leads to the symmetric OOB Intervals
  ## symmetry = FALSE leads to the standard OOB Intervals
  if(symmetry){
    for (i in 1:ntest){
      upper_pred[i] = test_pred[i] + quantile(oob_abs_error,1-alpha)
      lower_pred[i] = test_pred[i] - quantile(oob_abs_error,1-alpha)
    }
  }
  else{
    for (i in 1:ntest){
      upper_pred[i] = test_pred[i] + quantile(oob_error, 1-alpha/2)
      lower_pred[i] = test_pred[i] + quantile(oob_error, alpha/2)
    }
    
  }
  
  return(list(pred = matrix(test_pred,ntest,1),
              lo = matrix(lower_pred,ntest,1), 
              up = matrix(upper_pred,ntest,1), 
              fit = matrix(predict(rf,x),n,1)))
}



##- [8.2] modified PI  ------------------------------------

# we want to compute upper/lower PIs for alpha = .05 AND alpha = .025^(n_spec)
# choice of 0.025 is for bonferonni with the log-log PI (2 PIs) and choice of n_spec is
# for bonferonni with number of test indices in a given specimen. We want to be 
# 95% sure that we capture the true lower and upper 

mcpc_dat_pred




# randomForest_obj is extract_fit_parsnip(rf_fitted)$fit
# mcpc_test the test data 
# alpha is level of confidence for PIs
# alpha <- .05
# alpha <- (.025)^10

RFOOB_modified <- function(randomForest_obj, mcpc_test, alpha) {
  
  mcpc_test_X <- mcpc_test |> dplyr::select(-mean_voltage)
  ntest <- nrow(mcpc_test_X)
  
  rf_pred <- predict(randomForest_obj, mcpc_test_X)

  # using the symmetric OOB intervals
  oob_abs_error = sort(abs(randomForest_obj$y - randomForest_obj$predicted))
  
  upper_pred <- rep(NA, ntest)
  lower_pred <- rep(NA, ntest)
  
  
  for (i in 1:ntest) {
    upper_pred[i] = rf_pred[i] + quantile(oob_abs_error,1-alpha)
    lower_pred[i] = rf_pred[i] - quantile(oob_abs_error,1-alpha)
  }
  
  mcpc_test_PI <- mcpc_test |> 
    bind_cols(rf_pred = rf_pred, upper_pred = upper_pred, lower_pred = lower_pred, alpha = alpha)
  
  return(mcpc_test_PI)
  
}

mcpc_test_PI <- RFOOB_modified(randomForest_obj, mcpc_test, alpha = .05)


#- [9] pred - exp barplots ------------------------------------


# wrangle data into mean/sd

# experimental train and test data
exp_df <- mcpc_dat_pred |> 
  dplyr::select(mean_voltage, cond_weld_condition, train_id) |> 
  dplyr::mutate(set = case_when(
    train_id == 1 ~ "Experimental Data (train)", 
    TRUE ~ "Experimental Data (test)"
  )) |> 
  dplyr::select(-train_id)

# predicted test data
pred_df <- mcpc_dat_pred |> 
  dplyr::select(rf_pred, cond_weld_condition, train_id) |> 
  dplyr::filter(train_id == 0) |> # test data only
  dplyr::mutate(mean_voltage = rf_pred, 
                set = "Predictions (test)") |> 
  dplyr::select(-c(rf_pred, train_id))


# summarize mean and sd
exp_pred_df <- bind_rows(exp_df, pred_df) |> 
  group_by(cond_weld_condition, set) |> 
  summarize(mean = mean(mean_voltage), sd = sd(mean_voltage)) |> 
  mutate(set = factor(set, levels = c("Experimental Data (train)", "Experimental Data (test)", "Predictions (test)")))

# create barplot
exp_pred_barplot <- exp_pred_df |> 
  ggplot(aes(fill = set, y = mean, x = cond_weld_condition)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("#F8756D", "#02BFC4", "#7F7F7F")) +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd), 
                position = position_dodge(0.9), width = .3) +
  labs(title = "Distribution of Experimental and Predicted data", 
       x = "Condition", 
       y = "Mean +/- SD of MAV per index") +
  theme_bw()

ggsave(filename = here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "exp_pred_dynamite_plot.png"), 
       plot = exp_pred_barplot,
       width = 6,
       height = 3)



# repeat for paper
exp_pred_barplot <- exp_pred_df |> 
  ggplot(aes(fill = set, y = mean, x = cond_weld_condition)) +
  geom_col(position = "dodge") +
  scale_fill_manual(values = c("#F8756D", "#02BFC4", "#7F7F7F")) +
  geom_errorbar(aes(ymin = mean - sd, ymax = mean + sd), 
                position = position_dodge(0.9), width = .3) +
  labs(
       x = "Condition", 
       y = "MAV: Mean +/- SD", 
       fill = "Data Set") +
  theme_bw() +
  theme(
    axis.title = element_text(size = 16), 
    axis.text = element_text(size = 11),
    # text = element_text(size = 14),
    panel.grid = element_blank(),
    legend.position = "inside",
    legend.position.inside = c(.4, .7), 
    legend.title = element_blank(),
    legend.text = element_text(size = 11)
  )

ggsave(filename = here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "exp_pred_dynamite_plot_paper.pdf"), 
       plot = exp_pred_barplot,
       width = 4,
       height = 2.5)

