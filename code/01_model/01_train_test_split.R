#-------------------------------------------------------
#- Filename: 01_train_test_split.R
#- Author: Luke Durell
#- Date: 4/17/24 UPDATED for datahub paths 10/1/25
#- Description: train test split for stratifying mcpc data
#-------------------------------------------------------

# tidymodels initial_split doesn't obey stratifying on mcpc number or index
# so here we manually specify train index as 75% of the dataset
# and read out the data with a train_id for further modeling

#- [0] dependencies ------------------------------------

library(tidymodels)
library(iml)
library(here)

here::i_am("code/01_model/01_train_test_split.R")

# folder to read out to
dir.create(here("data", "01_model"), showWarnings = F)

# seed required for sample calls below
set.seed(19)

#- [1] prep data ------------------------------------

mcpc_dat <- read.csv(here("data", "00_wrangle", "01_filter_wrangle_output", "05_GN_ts_meta_join_regularize_by_index_output.csv"))

mcpc_dat_wrangled <- mcpc_dat |> 
  dplyr::filter(cond_sample_validation %in% c("Normal", "Ok: Tool break AFTER sample")) # only keep certain samples

#- [2] loop over mcpc number and stratify by index_0_based ------------------------------------

mcpc_num <- unique(mcpc_dat_wrangled$mcpc_number)
mcpc_dat_final <- data.frame() # final data frame to fill with each stratified dataset

for (i in 1:length(mcpc_num)) {
  
  # dataset for single mcpc number
  mcpc_dat_i <- mcpc_dat_wrangled |> dplyr::filter(mcpc_number == mcpc_num[i])
  
  # group data per index quantile
  mcpc_dat_i_by_quantile <- mcpc_dat_i |> 
    dplyr::mutate(index_quantile = case_when(
      index_0_based_registered_01 <= .25 ~ 1, 
      index_0_based_registered_01 > .25 & index_0_based_registered_01 <= .5 ~ 2, 
      index_0_based_registered_01 > .5 & index_0_based_registered_01 <= .75 ~ 3, 
      index_0_based_registered_01 > .75 & index_0_based_registered_01 <= 1 ~ 4, 
    ))
    
  # for each quantile, get 75% of data (round down)
  mcpc_dat_i_J <- data.frame()
  for (j in 1:4) {
    mcpc_dat_i_j <- mcpc_dat_i_by_quantile |> dplyr::filter(index_quantile == j)
    
    n_row <- nrow(mcpc_dat_i_j)
    n_train <- round(.75*n_row, 0)
    n_test <- n_row-n_train
    
    train_id_unshuffled <- c(rep(0, times = n_test), rep(1, times = n_train))
    train_id_shuffled <- sample(train_id_unshuffled)
    
    mcpc_dat_i_j <- mcpc_dat_i_j |> 
      bind_cols(train_id = train_id_shuffled)
    
    mcpc_dat_i_J <- bind_rows(mcpc_dat_i_J, mcpc_dat_i_j)
  }
  
  mcpc_dat_final <- bind_rows(mcpc_dat_final, mcpc_dat_i_J) |> 
    dplyr::select(-index_quantile)
  
  
}



#- [3] read out results ------------------------------------

saveRDS(mcpc_dat_final, here("data", "01_model", "01_mcpc_dat_train_test.rds"))
write.csv(mcpc_dat_final, here("data", "01_model", "01_mcpc_dat_train_test.csv"), row.names = F)





