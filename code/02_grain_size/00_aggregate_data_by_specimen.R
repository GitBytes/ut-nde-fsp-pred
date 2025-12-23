#-------------------------------------------------------
#- Filename: 00_aggregate_data_by_specimen.R
#- Author: Luke
#- Date: 4/16/24 UPDATED for datahub paths 10/1/25
#- Description: aggregate GN (ut data) as mean abs voltage per specimen.
#- aggregate over all data used for modeling, over train/test 
#- splits separately, and predicted index data
#-------------------------------------------------------

# goal is to compute following values:
# MAV_spec_obs: observed mean absolute voltage aggregated from raw to specimen level
# MAV_index_spec_obs: observed mean absolute voltage aggregated from raw to index, then aggregated to specimen level (observations for modeling)
# MAV_index_spec_pred: predicted mean absolute voltage at index level, then predictions aggregated to specimen level (predictions from modeling)
# want to obtain three sub-values for each of these types: train, test, and all (train+test indices)



# prediction bounds: only obtaining test values for these types
# from results/01_model_output/02_fit_and_interpret_output/02_oob_prediction_intervals_output/mcpc_dat_pred_PI_alp.05_bonf.rds
# MAV_index_spec_pred_test_PB_upr: predicted MAV at index level, obtain PB upper bounds, then aggregate to specimen level 
# MAV_index_spec_pred_test_PB_lwr: predicted MAV at index level, obtain PB low bounds, then aggregate to specimen level  

# from results/01_model_output/02_fit_and_interpret_output/03_specimen_level_bootstrap_PBs/spec_boot_PBs_alp.05.rds
# MAV_index_spec_pred_test_PB_boot_upr: bootstrapped predictions at index level, obtained bootstrapped aggregated predictions, then extracted PB upper bounds from error  
# MAV_index_spec_pred_test_PB_boot_lwr: bootstrapped predictions at index level, obtained bootstrapped aggregated predictions, then extracted PB lower bounds from error  

# so we will have columns:
# MAV_spec_obs_all, MAV_spec_obs_train,..., MAV_index_spec_pred_all, MAV_index_spec_pred_train, MAV_index_spec_pred_test,
# MAV_index_spec_pred_test_PB_upr, MAV_index_spec_pred_test_PB_lwr, MAV_index_spec_pred_test_PB_boot_upr, MAV_index_spec_pred_test_PB_boot_lwr

# we also only are looking at specimens that are not NA across all three data sets (raw GN data, modeling data [dropped invalid] and grain data)


#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)

# for tall GN data object (large: 600 MB)
source(here("code", "00_wrangle", "01_filter_wrangle", "03_GN_tall_function.R"))

i_am("code/02_grain_size/00_aggregate_data_by_specimen.R")

# folders to read out
dir.create(here("data", "02_grain_size"), showWarnings = F)

#- [1] read in data ------------------------------------

# GN data paths (raw bounding box data)
GN_bounding_box_folder_fp <- here("data", "00_wrangle", "01_filter_wrangle_output", "00_GN_filter_bounding_box_output")

# stack all GN datasets
GN_tall_dat <- GN_tall(GN_bounding_box_folder_fp)

# modeling data and predictions (some mcpc numbers have been dropped) (index-level aggregations and train-test indices)
mcpc_dat_pred <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "mcpc_dat_pred.rds"))

# test data PBs
mcpc_dat_pred_test_PBs <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "mcpc_dat_pred_PI_alp.05_bonf.rds"))

# test data PBs - specimen level bootstrapped (used in paper)
spec_boot_PBs <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "03_specimen_level_bootstrap_PBs", "spec_boot_PBs_alp.05.rds"))

# grain size data
grain_dat <- read.csv(here("data", "XX_manual", "mcpc_specimens_grain_size_table.csv"))

#- [2] wrangle and join ------------------------------------

# downselect mcpc_dat_pred to relevant columns
mcpc_dat_pred_select <- mcpc_dat_pred |> 
  dplyr::select(mcpc_number, index_0_based, MAV_index_obs = mean_voltage, train_id, cond_label, MAV_index_pred = rf_pred)

# downselect mcpc_dat_pred_test_PBs to relevant columns
mcpc_dat_pred_test_PBs_select <- mcpc_dat_pred_test_PBs |> 
  dplyr::select(mcpc_number, index_0_based, cond_label, MAV_index_obs = mean_voltage, MAV_index_pred = rf_pred, MAV_index_pred_lwr = lwr, MAV_index_pred_upr = upr)



##- [2.1] compute MAV_spec_obs ------------------------------------

# start by joining model data to GN tall data to aggregate by train/test indices 

# combine GN and mcpc model data - dropping mcpcs and indices that dont match model data
GN_tall_dat_joined <- GN_tall_dat |> 
  left_join(mcpc_dat_pred_select)
  
# drop specimens not in modeling - this means we are not including the control specimen for now
GN_tall_dat_joined_nona <- GN_tall_dat_joined |> 
  na.omit()



# compute MAV_spec_obs (ignoring index) for all, train, and test
MAV_spec_obs_aggregated <- GN_tall_dat_joined_nona |> 
  group_by(mcpc_number, cond_label) |> 
  summarize(
    MAV_spec_obs_all = mean(abs(raw_voltage)), 
    MAV_spec_obs_train = mean(abs(raw_voltage[train_id == 1])), # only train id
    MAV_spec_obs_test = mean(abs(raw_voltage[train_id == 0])) # only test id
  )

##- [2.2] compute MAV_index_spec_obs and MAV_index_spec_pred ------------------------------------

# mcpc_dat_pred_select |> 
#   group_by(mcpc_number) |> 
#   dplyr::filter(train_id == 0) |> 
#   summarize(mean(MAV_index_obs))
# 
# mean(mcpc_dat_pred_select$MAV_index_obs)

MAV_index_spec_obs_pred_aggregated <- mcpc_dat_pred_select |> 
  group_by(mcpc_number, cond_label) |> 
  summarize(
    MAV_index_spec_obs_all = mean(MAV_index_obs), 
    MAV_index_spec_obs_train = mean(MAV_index_obs[train_id == 1]), 
    MAV_index_spec_obs_test = mean(MAV_index_obs[train_id == 0]), 
    MAV_index_spec_pred_all = mean(MAV_index_pred), 
    MAV_index_spec_pred_train = mean(MAV_index_pred[train_id == 1]), 
    MAV_index_spec_pred_test = mean(MAV_index_pred[train_id == 0])
  )


#- [2.3] compute MAV_index_spec_pred_test_PB upr and lwr ------------------------------------

# we are 95% confident that the true value is within the minimum (lwr) and maximum (upr) of the 
# prediction band. Here we compute the aggregated MAV based on lwr and upr PBs

MAV_index_spec_pred_PBs <- mcpc_dat_pred_test_PBs_select |> 
  group_by(mcpc_number, cond_label) |> 
  summarize(
    MAV_index_spec_pred_test_PB_lwr = mean(MAV_index_pred_lwr), 
    MAV_index_spec_pred_test_PB_upr = mean(MAV_index_pred_upr)
  )



##- [2.3] join MAV aggregations ------------------------------------

MAV_aggregated <- MAV_spec_obs_aggregated |> 
  left_join(MAV_index_spec_obs_pred_aggregated) |> 
  left_join(MAV_index_spec_pred_PBs) |> 
  left_join(spec_boot_PBs)

# all combinations look pretty good
# pairs(MAV_aggregated[, -c(1,2)])


##- [2.3] join grain size ------------------------------------
MAV_grain <- MAV_aggregated |> 
  left_join(dplyr::select(grain_dat, mcpc_number, grain_size_um_CED, grain_size_um_intercept)) |> # yanming suggests CED - for now keeping both
  ungroup() 



#- [3] read out data ------------------------------------

saveRDS(MAV_grain, here("data", "02_grain_size", "00_aggregated_data.rds"))
write.csv(MAV_grain, here("data", "02_grain_size", "00_aggregated_data.csv"), row.names = F)


