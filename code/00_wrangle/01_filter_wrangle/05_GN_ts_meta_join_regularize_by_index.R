#-------------------------------------------------------
#- Filename: 05_GN_ts_meta_join_regularize_by_index.R
#- Author: Luke Durell
#- Date: 1/17/24 UPDATED for datahub paths 10/1/25
#- Description: join GN, ts, and metadata PER INDEX. GN data is
#- aggregated as mean per index. Index is regularized onto 0-1. 
#-------------------------------------------------------

#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)

# for tall GN data object (large: 600 MB)
source(here("code", "00_wrangle", "01_filter_wrangle", "03_GN_tall_function.R"))

here::i_am("code/00_wrangle/01_filter_wrangle/05_GN_ts_meta_join_regularize_by_index.R")

#- [1] read in data ------------------------------------

# GN data
GN_bounding_box_folder_fp <- here("data", "00_wrangle", "01_filter_wrangle_output", "00_GN_filter_bounding_box_output")

# stack all GN datasets
GN_tall_dat <- GN_tall(GN_bounding_box_folder_fp)

# ts pp and metadata
ts_meta_join <- read.csv(here("data", "00_wrangle", "01_filter_wrangle_output", "04_ts_meta_join_output.csv"))


#- [2] join and wrangle ------------------------------------

# GN joined - join GN datasets with ts pp and metadata
GN_tall_dat_joined <- GN_tall_dat %>% 
  left_join(ts_meta_join)


# wrangle data - summarize by aggregating over index, regualarize index onto 0-1 domain 

index_dat <- GN_tall_dat_joined %>% 
  dplyr::select(mcpc_number, raw_voltage, index_0_based, starts_with("pp"), starts_with("cond")) %>% # select values of interest
  group_by(mcpc_number, index_0_based) %>%  # group by mcpc number and average over each index (slice)
  summarize(mean_voltage = mean(abs(raw_voltage)), 
            sd_voltage = sd(abs(raw_voltage)), 
            across(starts_with("pp"), mean), 
            across(starts_with("cond"), unique)) %>% # mean of all pp's
  ungroup() %>% # prepare to standardize index/slice onto 0-1
  group_by(mcpc_number) %>% 
  mutate(index_0_based_registered_01 = (index_0_based - min(index_0_based)) / (max(index_0_based) - min(index_0_based))) %>%  # standardize index onto 0-1
  ungroup()

#- [3] read out data ------------------------------------

write.csv(index_dat, here("data", "00_wrangle", "01_filter_wrangle_output", "05_GN_ts_meta_join_regularize_by_index_output.csv"), row.names = F)


