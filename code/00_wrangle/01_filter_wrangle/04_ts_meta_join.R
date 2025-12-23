#-------------------------------------------------------
#- Filename: 04_ts_meta_join.R
#- Author: Luke Durell
#- Date: 12/14/23 UPDATED for datahub paths 10/1/25
#- Description: mutate and join time series process parameters
#- and condition metadata
#-------------------------------------------------------

#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)

i_am("code/00_wrangle/01_filter_wrangle/04_ts_meta_join.R")

#- [1] mutate and join data ------------------------------------

# metadata
metadata <- read.csv(here("data", "00_wrangle", "01_filter_wrangle_output", "01_map_GN_ts_output.csv"))

# timeseries process parameters
ts_pp <- read.csv(here("data", "00_wrangle", "01_filter_wrangle_output", "02_ts_summ_by_index_output.csv"))


# mutate and join metadata and ts data
meta_mut <- metadata %>% 
  filter(temp_C != "Control") %>% # drop controls
  select(mcpc_number, weld_condition, temp_C:sample_validation) %>% # select cols of interest
  rename_with(~paste0("cond_", .), -c(mcpc_number)) %>% # prefix "cond" refers to a metadata condition column
  mutate(across(cond_temp_C:cond_force_lbs, as.numeric)) # mutate numeric cols to numeric

ts_mut <- ts_pp %>% 
  dplyr::rename_with(~paste0("pp_", .), -c(mcpc_number, index_0_based)) # prefix "pp" refers to a timeseries process parameter column

# join into one frame
ts_meta_join <- ts_mut %>% 
  left_join(meta_mut)


# read out
write.csv(ts_meta_join, here("data", "00_wrangle", "01_filter_wrangle_output", "04_ts_meta_join_output.csv"), row.names = FALSE)


