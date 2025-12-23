#-------------------------------------------------------
#- Filename: 03_specimen_level_bootstrap_PBs.R
#- Author: Luke Durell
#- Date: 6/18/2024 UPDATED for datahub paths 10/1/25
#- Description: obtain specimen-level bootstrap PBs
#-------------------------------------------------------

#- [0] dependencies ------------------------------------

library(tidymodels)
library(tidyverse)
library(here)
library(randomForest) # for predict function

here::i_am("code/01_model/02_fit_and_interpret/03_specimen_level_bootstrap_PBs.R")

# set up 
dir.create(here("results", "01_model_output", "02_fit_and_interpret_output", "03_specimen_level_bootstrap_PBs"), showWarnings = F)

set.seed(1)

#- [1] read in fitted objs ------------------------------------

mcpc_dat_pred <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "mcpc_dat_pred.rds"))


# bootstrap will proceed as follows:
# for a given specimen with true and predicted index-level MAV:
# obtain the true specimen-level MAV 
# bootstrap the predictions and obtain N bootstrapped specimen level MAVs
# compute the error and extract the percentiles of this error to add to the final specimen-level MAV prediciton

#- [2] bootstrap fun ------------------------------------

boot <- function(true_vec, pred_vec, nboot = 10000) {
  
  # true specimen level MAV
  true_spec_mean = mean(true_vec)
  
  # fill with nboot specimen level MAV
  boot_spec_mean <- c()
  for (i in 1:nboot) {
    
    boot_vec <- sample(pred_vec, length(pred_vec), replace = TRUE)
    boot_spec_mean[i] <- mean(boot_vec)
    
  }
  
  # output nboot-long error vector
  true_spec_mean - boot_spec_mean
  
}


# # check on a given specimen
# 
# true_vec_i <- mcpc_dat_pred |>
#   dplyr::filter(mcpc_number == "MCPC0088" & train_id == 0) |> # only test MAV
#   dplyr::select(mean_voltage) |>
#   pull()
# 
# pred_vec_i <- mcpc_dat_pred |>
#   dplyr::filter(mcpc_number == "MCPC0088" & train_id == 0) |> # test preds
#   dplyr::select(rf_pred) |>
#   pull()
# 
# # get bootstrapped specimen-level MAV errors
# boot_i <- boot(true_vec_i, pred_vec_i, nboot = 10000)
# boot_i_abs <- abs(boot_i) # absolute
# 
# hist(boot_i)
# hist(boot_i_abs)
# 
# # compare using asymmetric and symmetric
# err1_lower <- quantile(boot_i, .925)
# err2_upper <- quantile(boot_i, .975)
# err3_abs <- quantile(boot_i_abs, .95)
# err3_abs_sort <- quantile(sort(boot_i_abs), .95) # check that sorting doesn't matter
# 
# mean(pred_vec_i) + c(err1_lower)


#- [3] apply bootstrap fun across mcpcs ------------------------------------

# data frame with [ mcpc_number | MAV_index_spec_pred_test | MAV_index_spec_pred_test_PB_upr_boot_95 | MAV_index_spec_pred_test_PB_lwr_boot_95 ]

spec_boot_pis <- data.frame()
unq_specs <- unique(mcpc_dat_pred$mcpc_number)

for (i in 1:length(unq_specs)) {
  
  # get mcpc number, true vec, and pred vec
  mcpc_i <- unq_specs[i]
  
  true_vec_i <- mcpc_dat_pred |> 
    dplyr::filter(mcpc_number == mcpc_i & train_id == 0) |> # only test MAV
    dplyr::select(mean_voltage) |> 
    pull()
  
  pred_vec_i <- mcpc_dat_pred |> 
    dplyr::filter(mcpc_number == mcpc_i & train_id == 0) |> # test preds
    dplyr::select(rf_pred) |> 
    pull()
  
  # get bootstrapped specimen-level MAV errors
  boot_i <- boot(true_vec_i, pred_vec_i, nboot = 10000)
  
  # percentile for two-tailed PI at alpha = .05
  # this is symmetric - by using abs we are 95% sure that the error is lower than err_i,
  # thus we are 95% sure the true value will fall within +/- this err_i
  err_i <- quantile(abs(boot_i), .95)
  
  # 
  spec_boot_pis_i <- tibble(
    mcpc_number = mcpc_i, 
    MAV_index_spec_obs_test = mean(true_vec_i),
    MAV_index_spec_pred_test = mean(pred_vec_i), 
    MAV_index_spec_pred_test_PB_lwr_boot_95 = MAV_index_spec_pred_test - err_i,
    MAV_index_spec_pred_test_PB_upr_boot_95 = MAV_index_spec_pred_test + err_i
  )
  
  spec_boot_pis <- bind_rows(spec_boot_pis, 
                             spec_boot_pis_i)
  
}


#- [4] read out dataframe ------------------------------------

dir.create(here("results", "01_model_output", "02_fit_and_interpret_output", "03_specimen_level_bootstrap_PBs"), showWarnings = F)

write.csv(spec_boot_pis, here("results", "01_model_output", "02_fit_and_interpret_output", "03_specimen_level_bootstrap_PBs", "spec_boot_PBs_alp.05.csv"), row.names = F)
saveRDS(spec_boot_pis, here("results", "01_model_output", "02_fit_and_interpret_output", "03_specimen_level_bootstrap_PBs", "spec_boot_PBs_alp.05.rds"))
