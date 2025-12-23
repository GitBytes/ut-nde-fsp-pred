#-------------------------------------------------------
#- Filename: 00_refit_rf
#- Author: Luke Durell
#- Date: 12/4/25 refitting rf with different hyperparameter configs and 
#- dropping variables to review the stability of importance rankings
#- use exact same data setup as code/01_model/02_fit_and_interpret/00_fit_tidymodels.R
#-------------------------------------------------------

#- [0] dependencies ------------------------------------

library(tidymodels)
library(tidyverse)
library(here)
library(randomForest)

here::i_am("code/03_sensitivity_analysis/00_refit_rf.R")

# folders to read out
dir.create(here("results", "03_sensitivity_analysis_output"), showWarnings = F)
dir.create(here("results", "03_sensitivity_analysis_output", "00_refit_rf_output"), showWarnings = F)

set.seed(1)

#- [1] prep data ------------------------------------

# reported random forest results in paper

# local object
fitted_rf <- readRDS(here("..", "agile_analysis", "results", "01_model_output", "03_by_index_newtraintest_output", "01_eval_interpret_tidymodels_output", "randomForest_obj.rds"))
fitted_rf$call
# mtry = 3; trees = 500; min_n = 10

rf_imp_reported <- varImpPlot(fitted_rf, type = 1) # obtain % inc MSE

results_reported_df <- data.frame(
  var = attributes(rf_imp_reported)$dimnames[[1]], # process params
  pct_inc_MSE = c(rf_imp_reported[,1]) # pct inc mse value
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

# this object is not reported in fsp-pred for reproducibility (see Supplemental material, "Model Reproducibility Note")
# therefore, we copy the random forest importance values below:

# > results_reported_df
# var pct_inc_MSE         var_clean
# pp_forge_position_mm               pp_forge_position_mm   13.637999    Forge Position
# pp_traverse_velocity_mm_min pp_traverse_velocity_mm_min    7.011649 Traverse Velocity
# pp_forge_velocity_mm_min       pp_forge_velocity_mm_min    3.271976    Forge Velocity
# pp_traverse_force_N                 pp_traverse_force_N   11.768988    Traverse Force
# pp_cross_feed_force_N             pp_cross_feed_force_N    8.791202  Cross Feed Force
# pp_forge_force_N                       pp_forge_force_N    3.672579       Forge Force
# pp_spindle_speed_RPM               pp_spindle_speed_RPM   13.689813     Spindle Speed
# pp_spindle_torque_Nm               pp_spindle_torque_Nm   18.218931    Spindle Torque
# pp_spindle_power_kW                 pp_spindle_power_kW   11.225546     Spindle Power
# pp_traverse_power_kW               pp_traverse_power_kW   11.856133    Traverse Power
# pp_tool_temperature_C             pp_tool_temperature_C   21.563968  Tool Temperature
# index_0_based_registered_01 index_0_based_registered_01    6.612168    Index Location

# recreate in code 
results_reported_df <- data.frame(
  var = c("pp_forge_position_mm",
          "pp_traverse_velocity_mm_min",
          "pp_forge_velocity_mm_min",
          "pp_traverse_force_N",
          "pp_cross_feed_force_N",
          "pp_forge_force_N",
          "pp_spindle_speed_RPM",
          "pp_spindle_torque_Nm",
          "pp_spindle_power_kW",
          "pp_traverse_power_kW",
          "pp_tool_temperature_C",
          "index_0_based_registered_01"), 
  pct_inc_MSE = c(13.637999,
                  7.011649,
                  3.271976,
                  11.768988,
                  8.791202,
                  3.672579,
                  13.689813,
                  18.218931,
                  11.225546,
                  11.856133,
                  21.563968,
                  6.612168), 
  var_clean = c("Forge Position", "Traverse Velocity", "Forge Velocity", "Traverse Force", "Cross Feed Force", "Forge Force", "Spindle Speed",
                "Spindle Torque", "Spindle Power", "Traverse Power", "Tool Temperature", "Index Location")
)

rownames(results_reported_df) <- results_reported_df$var






# data for re-fitting the model
mcpc_dat <- readRDS(here("data", "01_model", "01_mcpc_dat_train_test.rds")) 

# create mcpc_split object
mcpc_split <- mcpc_dat |> 
  dplyr::select(-c(mcpc_number, index_0_based, sd_voltage, cond_weld_condition:cond_sample_validation, train_id)) |> 
  initial_split(prop = .75) # this prop is meaningless as will be updated below - in reality closer to 78%: mean(mcpc_dat$train_id)

# update with train_ids
mcpc_split$in_id <- which(mcpc_dat$train_id == 1)

mcpc_train <- training(mcpc_split) 
mcpc_test <- testing(mcpc_split) 

#- [2] refit over grid of hyperparms ------------------------------------

# 100 times per grid and store out %IncMSE

rf_grid <- grid_regular(dials::mtry(range = c(1, 6)),
                        trees(range = c(50, 500)),
                        min_n(range = c(2, 10)), 
                        levels = 3) 

reps <- 100
results_list <- list()

set.seed(1)

for (i in 1:dim(rf_grid)[1]) {
  
  mtry_i <- rf_grid[i, ]$mtry
  ntree_i <- rf_grid[i, ]$trees
  nodesize_i <- rf_grid[i, ]$min_n
  
  results_list_i <- list()
  
  for (j in 1:reps) {
    
    rf_ij <- randomForest::randomForest(mean_voltage~., data = mcpc_train, mtry = mtry_i, ntree = ntree_i, nodesize = nodesize_i, importance = TRUE)
    
    importance_results_ij <- data.frame(
      var = attributes(rf_ij$importance)$dimnames[[1]], 
      pct_inc_MSE = rf_ij$importance[, 1] /  rf_ij$importanceSD, 
      mtry = mtry_i, 
      ntree = ntree_i, 
      nodesize = nodesize_i, 
      rep_j = j
    )
    
    rownames(importance_results_ij) <- NULL
    
    results_list_i[[j]] <- importance_results_ij
    
  }
  
  print(paste0(i, " of ", dim(rf_grid)[1], " done"))
  results_list[[i]] <- results_list_i
  
}


#- [3] save out and read back in for plotting ------------------------------------

results_df <- results_list |> 
  map_dfr(~ bind_rows(.x))

dir.create(here("results", "03_sensitivity_analysis_output", "00_refit_rf_output"), showWarnings = F)

write.csv(results_df, here("results", "03_sensitivity_analysis_output", "00_refit_rf_output", "refit_rf_100_per_grid.csv"), row.names = F)

results_df <- read.csv(here("results", "03_sensitivity_analysis_output", "00_refit_rf_output", "refit_rf_100_per_grid.csv"))

#- [4] generate importance plot showing reported rankings vs. rankings from sensitivity analysis ------------------------------------


# prepare new results
results_simulated_df <- results_df |> 
  # use hyperparams reported
  dplyr::filter(mtry == 3 & ntree == 500 & nodesize == 10) |> 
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
  # order by reported levels (rev to plot top to bottom)
  mutate(var_clean = factor(var_clean, levels = rev(c(
    "Tool Temperature",
    "Spindle Torque",
    "Spindle Speed",
    "Forge Position",
    "Traverse Power",
    "Traverse Force",
    "Spindle Power",
    "Cross Feed Force",
    "Traverse Velocity",
    "Index Location",
    "Forge Force",
    "Forge Velocity"
  )))) # factor needed to order var imp plot


# plot
rf_imp_plot_sensitivity_paper <- results_simulated_df |>
# results_simulated_df |> 
  ggplot(aes(x = pct_inc_MSE, y = var_clean))  +
  geom_boxplot(outliers = FALSE) +
  geom_point(data = results_reported_df, aes(x = pct_inc_MSE, y = var_clean), color = "red", pch = 8) +
  theme_bw() +
  labs(x = "% Increase MSE when Parameter Excluded",
       y = "Process Parameter") +
  theme(
    axis.title.y = element_blank()
  )
    
    
# save out
ggsave(here("results", "03_sensitivity_analysis_output", "00_refit_rf_output", "rf_imp_plot_sensitivity_paper.pdf"),
       rf_imp_plot_sensitivity_paper,
       width = 5,
       height = 3)

