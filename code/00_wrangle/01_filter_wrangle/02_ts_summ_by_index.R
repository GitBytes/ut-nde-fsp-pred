#-------------------------------------------------------
#- Filename: 02_ts_summ_by_index.R
#- Author: Luke Durell
#- Date: 12/11/23 UPDATED for datahub paths 10/1/25
#- Description: summarize process parameter time series
#- by index
#-------------------------------------------------------

#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)
library(readxl)

i_am("code/00_wrangle/01_filter_wrangle/02_ts_summ_by_index.R")

# create folder 
dir.create(here("data", "00_wrangle", "01_filter_wrangle_output"), showWarnings = F)


#- [1] data ------------------------------------

ts_paths <- read.csv(here("data", "00_wrangle", "00_collect_paths_output", "collect_ts_paths_output", "ts_paths.csv"))


#- [2] for-loop process through each dataset ------------------------------------

# empty data frame
ts_summ <- data.frame()

for (i in 1:dim(ts_paths)[1]) {
  
  # path filename and mcpc num
  ts_path_fn <- ts_paths$ts_path_fn[i]
  mcpc_number <- ts_paths$mcpc_number[i]
  
  # read in dat
  dat <- read_xlsx(here(ts_path_fn), sheet = mcpc_number, skip = 1)
  
  # remove first column and NAs
  dat_filt <- dat %>% 
    dplyr::select(-`Data/Units`) %>% # remove empty column
    na.omit() %>% # remove two rows with NAs (in case of i = 15, no rows removed b/c avg/stdev left in)
    dplyr::select(-c(`Time (min:s)`, `Time (s)`))
  
  # sanity check: should be 2 for all except 0 for MCPC0073 (i = 15)
  # print(paste0("i: ", i, ", mcpc: ", mcpc_number, ", diff dims: ", dim(dat)[1] - dim(dat_filt)[1]))

  # update colnames
  dat_indx <- dat_filt %>% 
    dplyr::select(traverse_position_mm = `Traverse position (mm)`, # rename cols  
                  forge_position_mm = `Forge position (mm)`,
                  traverse_velocity_mm_min = `Traverse velocity (mm/min)`,
                  forge_velocity_mm_min = `Forge velocity (mm/min)`,
                  traverse_force_N = `Traverse force (N)`,
                  cross_feed_force_N = `Cross feed force (N)`,
                  forge_force_N = `Forge force (N)`,
                  spindle_speed_RPM = `Spindle speed (RPM)`,
                  spindle_torque_Nm = `Spindle torque (Nm)`,
                  spindle_power_kW = `Spindle power (kW)`,
                  traverse_power_kW = `Traverse Power (kW)`,
                  tool_temperature_C = `Tool temperature (C)`) %>% 
    dplyr::mutate(index_num = traverse_position_mm - min(traverse_position_mm), # start traverse pos at zero
                  index_floor = floor(traverse_position_mm - min(traverse_position_mm))) %>% # get rows grouped from 0-50
    # dplyr::mutate(index_raw = index_floor + 1) # for base 1: index range from 1 to 51
    dplyr::mutate(index_0_based = case_when(  # if index > 50, then collapse back down to 50
      index_floor < 51 ~ index_floor,
      TRUE ~ 50
    ))
    
  # summarize means across index
  dat_summ <- dat_indx %>% 
    group_by(index_0_based) %>% 
    summarize(across(forge_position_mm:tool_temperature_C, mean)) %>% 
    dplyr::mutate(mcpc_number = mcpc_number) %>%  # add a couple more variables
    dplyr::select(mcpc_number, index_0_based, everything())
  
  ts_summ <- rbind(ts_summ, dat_summ)
  
  
}

# write out 
write.csv(ts_summ, here("data", "00_wrangle", "01_filter_wrangle_output", "02_ts_summ_by_index_output.csv"), row.names = F)


