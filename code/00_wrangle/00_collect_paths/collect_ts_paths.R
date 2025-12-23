#-------------------------------------------------------
#- Filename: collect_ts_paths.R
#- Author: Luke Durell
#- Date: 11/16/23 UPDATED for datahub paths 10/1/25
#- Description: obtain paths to ts (process param) data
#-------------------------------------------------------

#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)
library(openxlsx) # for sheet names

#- [1] data ------------------------------------

# FIRST DOWNLOAD ALL DATA FROM 
# https://data.pnnl.gov/group/nodes/dataset/34283
# https://data.pnnl.gov/group/nodes/dataset/34281
# https://data.pnl.gov/group/65/nodes/dataset/36380
# https://data.pnl.gov/group/65/nodes/dataset/36575

# UPDATE WITH RELEVANT PATH TO FSW_process_data.tar/DATA/Timeseries_Datalogs/NDE Timeseries Data

ts_path <- "/Volumes/LaCie/MCPC_downloads/FSW_process_data.tar/DATA/Timeseries_Datalogs/NDE Timeseries Data"

# create data frame with raw paths and root = review/results

results_df <- data.frame(
  filename = list.files(here(ts_path), recursive = TRUE)) |> 
  dplyr::filter(str_detect(filename, "2022")) |> # drop the metadata file
  dplyr::filter(!str_detect(filename, ".dvc")) |> # drop file with .dvc
  dplyr::mutate(plate_id = str_extract(filename, ".*(?=_NDE)")) |> 
  dplyr::mutate(ts_path_fn = paste0(ts_path, "/", filename)) |> 
  dplyr::mutate(mcpc_number = map(ts_path_fn, function(x) {getSheetNames(here(x))})) |> 
  # dplyr::mutate(mcpc_number = map(fn_raw, function(x) {getSheetNames(paste0(ts_path, "/", x))}))  # get MCPC nums
  tidyr::unnest(mcpc_number) # unnest into new rows

#- [2] write out ------------------------------------

dir.create(here("data"), showWarnings = F)
dir.create(here("data", "00_wrangle"), showWarnings = F)
dir.create(here("data", "00_wrangle", "00_collect_paths_output"), showWarnings = F)
dir.create(here("data", "00_wrangle", "00_collect_paths_output", "collect_ts_paths_output"), showWarnings = F)

write.csv(results_df, here("data", "00_wrangle", "00_collect_paths_output", "collect_ts_paths_output", "ts_paths.csv"), row.names = F)

