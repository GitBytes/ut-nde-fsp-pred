#-------------------------------------------------------
#- Filename: 03_GN_tall_function.R
#- Author: Luke Durell
#- Date: 12/13/23
#- Description: function to take pathname to GN data csvs and 
#- stack into a tall df
#-------------------------------------------------------

#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)
library(readxl)


#- [1] function ------------------------------------


# path to bounding box folder
GN_bounding_box_folder_fp <- here("data", "00_wrangle", "01_filter_wrangle_output", "00_GN_filter_bounding_box_output")


GN_tall <- function(GN_bounding_box_folder_fp) {
  
  # get fps of all GN data sets
  GN_bounding_box_fps <- list.files(GN_bounding_box_folder_fp)
  GN_bounding_box_fps <- GN_bounding_box_fps[str_detect(GN_bounding_box_fps, "MCPC")] # only keep files with MCPC
  
  # empty list
  dat_tall_list <- list()
  
  # iterate over each MCPC csv
  for (i in 1:length(GN_bounding_box_fps)) {
    
    # read in dataset
    filename <- GN_bounding_box_fps[i]
    filepath <- paste0(GN_bounding_box_folder_fp, "/", filename)
    dat <- read.csv(filepath)
    
    mcpc_number <- str_extract(filename, "MCPC[:digit:]*")
    
    # pivot longer
    dat_tall <- dat %>% 
      pivot_longer(-c(scan_0_based, index_0_based), names_prefix = "sample_0_based_", names_to = "sample_0_based", values_to = "raw_voltage") %>% 
      mutate(sample_0_based = as.numeric(sample_0_based))
    
    # add mcpc_number
    dat_tall$mcpc_number <- mcpc_number
    
    # load into list 
    dat_tall_list[[i]] <- dat_tall
    
    # print(i)
    print(paste0(i, " of ", length(GN_bounding_box_fps), " csv files processed"))
  }
  
  # bind the list 
  bind_rows(dat_tall_list)
  
}


