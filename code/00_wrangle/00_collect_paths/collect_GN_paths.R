#-------------------------------------------------------
#- Filename: collect_GN_paths.R
#- Author: Luke Durell
#- Date: 11/16/23 UPDATED for datahub paths 10/1/25
#- Description: obtain paths to GN (specimen) data
#-------------------------------------------------------

#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)

# FIRST DOWNLOAD ALL DATA FROM 
# https://data.pnnl.gov/group/nodes/dataset/34283
# https://data.pnnl.gov/group/nodes/dataset/34281
# https://data.pnl.gov/group/65/nodes/dataset/36380
# https://data.pnl.gov/group/65/nodes/dataset/36575

# UPDATE WITH RELEVANT PATHS TO MCPC_round_<x>.tar

#- [1] data ------------------------------------

# paths to downloaded data
MCPC_round_1_path <- here("/Volumes/LaCie/MCPC_downloads/MCPC_round_1.tar")
MCPC_round_2_path <- here("/Volumes/LaCie/MCPC_downloads/MCPC_round_2.tar")
MCPC_round_3_path <- here("/Volumes/LaCie/MCPC_downloads/MCPC_round_3.tar")

# collect all subfolders and extract GN files
round_1_df <-  data.frame(
  relative_path = list.files(MCPC_round_1_path, recursive = TRUE), 
  root = "MCPC_round_1"
) 
  
round_1_df_filt <- round_1_df |> 
  dplyr::filter(stringr::str_detect(relative_path, "^SS")) |> # duplicate in the round 1 data
  dplyr::filter(stringr::str_detect(relative_path, "GN.csv")) |>
  dplyr::filter(!str_detect(relative_path, ".dvc")) |>  # drop .dvc
  dplyr::mutate(dataset_id = str_extract(relative_path, "(?<=_)[:digit:]*(?=_)"),
                mcpc_number = str_extract(relative_path, "MCPC[:digit:]*"),
                sample_id = str_extract(relative_path, "SS[:digit:]*"), 
                scan_id = paste0("GN", dataset_id), # for connecting to bounding box data
                GN_path_fn = paste0(MCPC_round_1_path, "/", relative_path)) # full pathname

round_2_df <-  data.frame(
  relative_path = list.files(MCPC_round_2_path, recursive = TRUE), 
  root = "MCPC_round_2"
) 
  
round_2_df_filt <- round_2_df |> 
  dplyr::filter(stringr::str_detect(relative_path, "GN.csv")) |> 
  dplyr::filter(!str_detect(relative_path, ".dvc")) |>  # drop .dvc
  dplyr::mutate(dataset_id = str_extract(relative_path, "(?<=_)[:digit:]*(?=_)"),
                mcpc_number = str_extract(relative_path, "MCPC[:digit:]*"),
                sample_id = str_extract(relative_path, "SS[:digit:]*"), 
                scan_id = paste0("GN", dataset_id), # for connecting to bounding box data
                GN_path_fn = paste0(MCPC_round_2_path, "/", relative_path)) # full pathname

round_3_df <-  data.frame(
  relative_path = list.files(MCPC_round_3_path, recursive = TRUE), 
  root = "MCPC_round_3"
) 

round_3_df_filt <- round_3_df |> 
  dplyr::filter(stringr::str_detect(relative_path, "GN.csv")) |> 
  dplyr::filter(!str_detect(relative_path, ".dvc")) |>  # drop .dvc
  dplyr::mutate(dataset_id = str_extract(relative_path, "(?<=_)[:digit:]*(?=_)"),
                mcpc_number = str_extract(relative_path, "MCPC[:digit:]*"),
                sample_id = str_extract(relative_path, "SS[:digit:]*"), 
                scan_id = paste0("GN", dataset_id), # for connecting to bounding box data
                GN_path_fn = paste0(MCPC_round_3_path, "/", relative_path)) # full pathname


#- [2] write out ------------------------------------

dir.create(here("data"), showWarnings = F)
dir.create(here("data", "00_wrangle"), showWarnings = F)
dir.create(here("data", "00_wrangle", "00_collect_paths_output"), showWarnings = F)
dir.create(here("data", "00_wrangle", "00_collect_paths_output", "collect_GN_paths_output"), showWarnings = F)

write.csv(round_1_df_filt, here("data", "00_wrangle", "00_collect_paths_output", "collect_GN_paths_output", "round_1_specimen_paths.csv"), row.names = F)
write.csv(round_2_df_filt, here("data", "00_wrangle", "00_collect_paths_output", "collect_GN_paths_output", "round_2_specimen_paths.csv"), row.names = F)
write.csv(round_3_df_filt, here("data", "00_wrangle", "00_collect_paths_output", "collect_GN_paths_output", "round_3_specimen_paths.csv"), row.names = F)
write.csv(bind_rows(round_1_df_filt, round_2_df_filt, round_3_df_filt), here("data", "00_wrangle", "00_collect_paths_output", "collect_GN_paths_output", "both_specimen_paths.csv"), row.names = F)

