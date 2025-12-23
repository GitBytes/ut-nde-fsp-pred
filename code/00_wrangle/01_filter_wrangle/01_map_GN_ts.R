#-------------------------------------------------------
#- Filename: 01_map_GN_ts.R
#- Author: Luke Durell
#- Date: 12/5/23 UPDATED for datahub paths 10/1/25
#- Description: map GN bounding box, ts, and metadata files 
#-------------------------------------------------------

#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)
library(readxl)

i_am("code/00_wrangle/01_filter_wrangle/01_map_GN_ts.R")

# create folder
dir.create(here("data", "00_wrangle", "01_filter_wrangle_output"), showWarnings = F)


#- [1] data ------------------------------------

# paths to review GN files
GN_bounding_box <- read.csv(here("data", "00_wrangle", "01_filter_wrangle_output", "00_GN_filter_bounding_box_output", "joined_GN_paths_bounding_box.csv"))

ts_paths <- read.csv(here("data", "00_wrangle", "00_collect_paths_output", "collect_ts_paths_output", "ts_paths.csv"))

METADATA_LISTING_manual <- read_xlsx(here("data", "XX_manual", "METADATA_LISTING_manual.xlsx"), 
                                     sheet = "manual_map")

#- [2] review which mcpc numbers present across datasets ------------------------------------

# GN not in ts: MCPC0178
GN_bounding_box$mcpc_number[!GN_bounding_box$mcpc_number %in% ts_paths$mcpc_number]

# GN not in metadata: none
GN_bounding_box$mcpc_number[!GN_bounding_box$mcpc_number %in% METADATA_LISTING_manual$mcpc_number]

# ts not in GN: "MCPC0123" "MCPC0128" "MCPC0133" "MCPC0143" "MCPC0148" "MCPC0173"
ts_paths$mcpc_number[!ts_paths$mcpc_number %in% GN_bounding_box$mcpc_number]

# ts not in metadata: none
ts_paths$mcpc_number[!ts_paths$mcpc_number %in% METADATA_LISTING_manual$mcpc_number]

# metadata not in GN: "MCPC0123" "MCPC0128" "MCPC0133" "MCPC0143" "MCPC0148" "MCPC0173" "MCPC0183" "MCPC0188"
METADATA_LISTING_manual$mcpc_number[!METADATA_LISTING_manual$mcpc_number %in% GN_bounding_box$mcpc_number]

# metadata not in ts: "MCPC0178" "MCPC0183" "MCPC0188"
METADATA_LISTING_manual$mcpc_number[!METADATA_LISTING_manual$mcpc_number %in% ts_paths$mcpc_number]


# also check plate ids
ts_paths$plate_id[!ts_paths$plate_id %in% METADATA_LISTING_manual$Plate]
METADATA_LISTING_manual$Plate[!METADATA_LISTING_manual$Plate %in% ts_paths$plate_id] # just controls missing


#- [3] create a metadata file ------------------------------------


##- [3.1] clean up each file first ------------------------------------

GN_meta <- GN_bounding_box |> 
  dplyr::select(mcpc_number, sample_id, scan_id, GN_path_fn, round, index_min_0_based:sample_range)

ts_meta <- ts_paths |> 
  dplyr::select(plate_id, mcpc_number, ts_path_fn)

meta_meta <- METADATA_LISTING_manual |> 
  dplyr::select(plate_id = Plate, 
                sample_id, 
                mcpc_number, 
                temp_C = "Temperature (°C)",
                traverse_velocity_ipm = "Traverse Velocity (ipm)",
                force_lbs = "Force (lbs)",
                weld_condition = "Weld Condition",
                sample_validation = "Sample Validation",
                notes = "Notes",
                luke_notes = "Luke_notes")

##- [3.2] join dfs ------------------------------------

# temp_C:force_lbs is metadata from METADATA_LISTING_manual, while index_min_0_based:sample_max_0_based is bounding box data
mapped_meta <- meta_meta %>% 
  left_join(GN_meta) %>% 
  left_join(ts_meta) %>% 
  dplyr::select(plate_id, sample_id, mcpc_number, weld_condition, scan_id, round, GN_path_fn, ts_path_fn, temp_C:force_lbs, sample_validation:luke_notes, index_min_0_based:sample_max_0_based)
                

#- [4] write out df ------------------------------------

write.csv(mapped_meta, here("data","00_wrangle","01_filter_wrangle_output","01_map_GN_ts_output.csv"), row.names = F)



  