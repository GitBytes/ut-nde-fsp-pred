#-------------------------------------------------------
#- Filename: 06_lookup_tables.R
#- Author: Luke Durell
#- Date: 3/19/24 UPDATED for datahub paths 10/1/25
#- Description: lookup tables for specimens, conditions, and process params
#-------------------------------------------------------

#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)

# folder to read out to
dir.create(here("data", "00_wrangle", "01_filter_wrangle_output", "06_lookup_tables_output"), showWarnings = F)

# get data
mcpc_dat <- read.csv(here("data", "00_wrangle", "01_filter_wrangle_output", "05_GN_ts_meta_join_regularize_by_index_output.csv"))


#- [1] specimen lookup ------------------------------------
spec_lookup <- mcpc_dat |> 
  dplyr::group_by(mcpc_number) |> 
  dplyr::summarize(cond_weld_condition = unique(cond_weld_condition), 
                   cond_temp_C = unique(cond_temp_C), 
                   cond_traverse_velocity_ipm = unique(cond_traverse_velocity_ipm), 
                   cond_force_lbs = unique(cond_force_lbs), 
                   cond_sample_validation = unique(cond_sample_validation)) |> 
  dplyr::mutate(cond_label = paste0(cond_weld_condition, ", ", cond_temp_C, "\u00B0C, ", cond_traverse_velocity_ipm, "ipm, ", cond_force_lbs, "lbs")) |> 
  mutate(cond_label = case_when( # rename NA as control
    str_detect(cond_label, "NA") ~ "control",
    TRUE ~ cond_label)
  ) |> 
  mutate(cond_weld_condition = paste0(cond_weld_condition)) |> # paste to turn NA->"NA"
  mutate(cond_weld_condition = case_when( # rename NA as control
    str_detect(cond_weld_condition, "NA") ~ "control",
    TRUE ~ cond_weld_condition)
  ) |> 
  mutate(cond_temp_C = paste0(cond_temp_C)) |> # paste to turn NA->"NA"
  mutate(cond_temp_C = case_when( # rename NA as control
    str_detect(cond_temp_C, "NA") ~ "control",
    TRUE ~ cond_temp_C)
  ) |> 
  mutate(cond_traverse_velocity_ipm = paste0(cond_traverse_velocity_ipm)) |> # paste to turn NA->"NA"
  mutate(cond_traverse_velocity_ipm = case_when( # rename NA as control
    str_detect(cond_traverse_velocity_ipm, "NA") ~ "control",
    TRUE ~ as.character(cond_traverse_velocity_ipm))
  ) |> 
  mutate(cond_force_lbs = paste0(cond_force_lbs)) |> # paste to turn NA->"NA"
  mutate(cond_force_lbs = case_when( # rename NA as control
    str_detect(cond_force_lbs, "NA") ~ "control",
    TRUE ~ as.character(cond_force_lbs))
  ) |> 
  mutate(cond_sample_validation = paste0(cond_sample_validation)) |> # paste to turn NA->"NA"
  mutate(cond_sample_validation = case_when( # rename NA as control
    str_detect(cond_sample_validation, "NA") ~ "control",
    TRUE ~ as.character(cond_sample_validation))
  )


#- [2] condition lookup ------------------------------------
cond_lookup <- spec_lookup |> 
  group_by(cond_weld_condition) |> 
  dplyr::summarize(cond_weld_condition = unique(cond_weld_condition), 
                   cond_temp_C = unique(cond_temp_C), 
                   cond_traverse_velocity_ipm = unique(cond_traverse_velocity_ipm), 
                   cond_force_lbs = unique(cond_force_lbs), 
                   # cond_sample_validation = unique(cond_sample_validation), 
                   cond_label = unique(cond_label))


#- [3] variable lookup ------------------------------------
var_lookup <- mcpc_dat |> 
  dplyr::select(-c(mean_voltage, mcpc_number, index_0_based, sd_voltage, cond_weld_condition:cond_sample_validation)) |> 
  colnames() |> 
  data.frame() |> 
  rename("var" = 1) |> 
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


#- [4] save out lookup tables ------------------------------------

saveRDS(spec_lookup, here("data", "00_wrangle", "01_filter_wrangle_output", "06_lookup_tables_output", "spec_lookup.rds"))
write.csv(spec_lookup, here("data", "00_wrangle", "01_filter_wrangle_output", "06_lookup_tables_output", "spec_lookup.csv"), row.names = F)
saveRDS(cond_lookup, here("data", "00_wrangle", "01_filter_wrangle_output", "06_lookup_tables_output", "cond_lookup.rds"))
write.csv(cond_lookup, here("data", "00_wrangle", "01_filter_wrangle_output", "06_lookup_tables_output", "cond_lookup.csv"), row.names = F)
saveRDS(var_lookup, here("data", "00_wrangle", "01_filter_wrangle_output", "06_lookup_tables_output", "var_lookup.rds"))
write.csv(var_lookup, here("data", "00_wrangle", "01_filter_wrangle_output", "06_lookup_tables_output", "var_lookup.csv"), row.names = F)

