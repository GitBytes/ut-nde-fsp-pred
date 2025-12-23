#-------------------------------------------------------
#- Filename: 00_GN_filter_bounding_box.R
#- Author: Luke Durell
#- Date: 11/21/23 UPDATED for datahub paths 10/1/25
#- Description: read GN files and filter based on 
#- bounding box parameters, then summarize data and 
#- plot with the bounding box overlaid
#- read out both bounding box data and plots
#-------------------------------------------------------

#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)
library(plotly)
library(viridis)

i_am("code/00_wrangle/01_filter_wrangle/00_GN_filter_bounding_box.R")

# create directories to read to 

# read out bounding box data
dir.create(here("data", "00_wrangle", "01_filter_wrangle_output"), showWarnings = F)
dir.create(here("data", "00_wrangle", "01_filter_wrangle_output", "00_GN_filter_bounding_box_output"), showWarnings = F)

# read out various plots for EDA, slides, and paper
dir.create(here("results"), showWarnings = F)
dir.create(here("results", "00_wrangle_output"), showWarnings = F)
dir.create(here("results", "00_wrangle_output", "01_filter_wrangle_output"), showWarnings = F)
# dir.create(here("results", "00_wrangle_output", "01_filter_wrangle_output", "00_GN_filter_bounding_box_plots"), showWarnings = F)
# dir.create(here("results", "00_wrangle_output", "01_filter_wrangle_output", "slides"), showWarnings = F)

#- [1] data ------------------------------------

# paths to review GN files
GN_paths <- read.csv(here("data", "00_wrangle", "00_collect_paths_output", "collect_GN_paths_output", "both_specimen_paths.csv"))

# bounding box info
bounding_box <- read.csv(here("data", "XX_manual", "00_bounding_box", "mcpc_ut_bounding_box_parameters.csv"))

#- [2] join path/bounding box ------------------------------------

# this will provide bounding box statistics for filtering
bounding_box_mut <- bounding_box |> 
  dplyr::mutate(scan_id = str_extract(scan_identifier, ".*(?=/)")) |>  # drop the /FS0000 to match GN_paths
  dplyr::rename(mcpc_number = sample_tested) |>  # rename for joining
  dplyr::filter(round != "e2e") # only want rounds 1-3

# dupe MCPCs in bounding box data
bounding_box_mut$mcpc_number[duplicated(bounding_box_mut$mcpc_number)] # duplicated "MCPC0038" and "MCPC0073"

GN_paths_mut <- GN_paths  

# dupe MCPCs in GN data
GN_paths_mut$mcpc_number[duplicated(GN_paths_mut$mcpc_number)] # duplicated "MCPC0033", "MCPC0158", and  "MCPC0158"


joined_GN_paths_bounding_box <- GN_paths_mut |> 
  inner_join(bounding_box_mut) |> 
  dplyr::mutate(scan_range = scan_max_0_based - scan_min_0_based, # obtain range of scan/sample [width/depth]
                sample_range = sample_max_0_based - sample_min_0_based)

# reorder to match earlier work ensure paper results are consistent
joined_GN_paths_bounding_box <- joined_GN_paths_bounding_box[c(12, 1:11, 13:30),]
  

#- [3] filtering and plotting data based on bounding box stats ------------------------------------

# filter by bounding box
# summarize the data and plot with bounding box overlaid

# set up index (for function or for loop)
# i <- 2

for (i in 1:dim(joined_GN_paths_bounding_box)[1]) { # for each specimen/mcpc number...

##- [3.1] read in data and organize metadata ------------------------------------

# read in ith data
data <- read.csv(here(joined_GN_paths_bounding_box$GN_path_fn[i]), skip = 10)

# obtain 1-based bounding box indices
min_index <- joined_GN_paths_bounding_box$index_min_0_based[i] 
max_index <- joined_GN_paths_bounding_box$index_max_0_based[i] 
min_scan <- joined_GN_paths_bounding_box$scan_min_0_based[i] 
max_scan <- joined_GN_paths_bounding_box$scan_max_0_based[i] 
min_sample <- joined_GN_paths_bounding_box$sample_min_0_based[i] 
max_sample <- joined_GN_paths_bounding_box$sample_max_0_based[i] 
# min_index <- joined_GN_paths_bounding_box$index_min_0_based[i] + 1
# max_index <- joined_GN_paths_bounding_box$index_max_0_based[i] + 1
# min_scan <- joined_GN_paths_bounding_box$scan_min_0_based[i] + 1
# max_scan <- joined_GN_paths_bounding_box$scan_max_0_based[i] + 1
# min_sample <- joined_GN_paths_bounding_box$sample_min_0_based[i] + 1
# max_sample <- joined_GN_paths_bounding_box$sample_max_0_based[i] + 1

##- [3.2] mutate data and make tall ------------------------------------

# (easier for filtering and subsequent summarizing)
data_tall <- data |> 
  dplyr::select(-c(1, 2, 6003)) |> # drop first two columns and the last column with NAs
  bind_cols(data.frame(scan_0_based = rep(0:249, times = 51), # add scan (0 - 249) (width - x axis)
                       index_0_based = rep(0:50, each = 250))) |> # add index (0 - 50) (slice - z axis - multiple plots)
  # bind_cols(data.frame(scan = rep(1:250, times = 51), # add scan (1 - 250) (width - x axis)
  #                      index = rep(1:51, each = 250))) %>% # add index (1 - 51) (slice - z axis - multiple plots)
  pivot_longer(-c(scan_0_based, index_0_based), names_to = "sample_0_based", values_to = "voltage") |> # pivot tall
  dplyr::select(-sample_0_based) %>% # drop original sample name
  bind_cols(data.frame(sample_0_based = rep(0:5999, times = 51 * 250))) |>  # add sample number (1 - 6000) (depth/time - y axis)
  # bind_cols(data.frame(sample = rep(1:6000, times = 51 * 250))) %>%  # add sample number (1 - 6000) (depth/time - y axis)
  dplyr::mutate(bounding_box = case_when( # mutate for if belongs in bounding box. 1 = belongs in bounding box
    scan_0_based >= min_scan & scan_0_based <= max_scan & index_0_based >= min_index & index_0_based <= max_index & sample_0_based >= min_sample & sample_0_based <= max_sample ~ 1,
    TRUE ~ 0
  ))

##- [3.3] filter by bounding box and reformat into wide  ------------------------------------
# for smaller file size for reading out
# notice we don't aggregate/round any of the values for this data that is used for future modeling - only happens in the next step for ease of plotting
data_wide_bounding_box <- data_tall %>% 
  dplyr::filter(bounding_box == 1) %>% 
  dplyr::select(-bounding_box) %>% 
  pivot_wider(names_from = sample_0_based, values_from = voltage, names_prefix = "sample_0_based_")

##- [3.4] summarize tall data  ------------------------------------
# for plotting
data_tall_summarized <- data_tall %>% 
  dplyr::mutate(voltage = abs(voltage)) %>% # make voltage abs
  # dplyr::mutate(scan_width = plyr::round_any(scan, 10)) %>% # round scan length to 5's
  # dplyr::mutate(depth = plyr::round_any(sample, 240)) %>%  # round sample "depth" length to 60's
  dplyr::mutate(scan = plyr::round_any(scan_0_based, 5)) %>% # round scan length to 5's
  # dplyr::mutate(depth = .002*plyr::round_any(sample_0_based, 60)) %>%  # round sample "depth" length to 60's
  dplyr::mutate(sample = plyr::round_any(sample_0_based, 60)) %>%  # round sample "depth" length to 60's
  group_by(index_0_based, scan, sample) %>% # group by rounded vals
  dplyr::summarize(voltage = mean(voltage)) %>% 
  ungroup()






##- [3.5] read out data and plots ------------------------------------

# read out wide data to data/00_wrangle - need some metadata for csv name
mcpc_number <- joined_GN_paths_bounding_box$mcpc_number[i]
# spec_id <- joined_GN_paths_bounding_box$specimen_id[i] # unneeded
dataset_id <- joined_GN_paths_bounding_box$dataset_id[i]

write.csv(data_wide_bounding_box,
          here("data", "00_wrangle", "01_filter_wrangle_output", "00_GN_filter_bounding_box_output", paste0(mcpc_number, "_00", dataset_id, "_GN_boundingbox.csv")), 
          row.names = F)





##- [3.6] alert where we are in process.. ------------------------------------

print(i)

}

#- [4] save out joined data ------------------------------------
# after for loop runs, save out the joined_GN_paths_bounding_box
write.csv(joined_GN_paths_bounding_box, 
          here("data", "00_wrangle", "01_filter_wrangle_output",  "00_GN_filter_bounding_box_output", "joined_GN_paths_bounding_box.csv"), 
          row.names = F)






#- [5] plot for paper ------------------------------------
# plot single specimen: MCPC0003_0019_GN
# match the viridis color scale
# also create one zoomed in heatmap

i <- 15

data <- read.csv(here(joined_GN_paths_bounding_box$GN_path_fn[i]), skip = 10)

# obtain 1-based bounding box indices
min_index <- joined_GN_paths_bounding_box$index_min_0_based[i] 
max_index <- joined_GN_paths_bounding_box$index_max_0_based[i] 
min_scan <- joined_GN_paths_bounding_box$scan_min_0_based[i] 
max_scan <- joined_GN_paths_bounding_box$scan_max_0_based[i] 
min_sample <- joined_GN_paths_bounding_box$sample_min_0_based[i] 
max_sample <- joined_GN_paths_bounding_box$sample_max_0_based[i] 

##- [5.1] mutate data and make tall ------------------------------------
# (easier for filtering and subsequent summarizing)
data_tall <- data %>% 
  dplyr::select(-c(1, 2, 6003)) %>% # drop first two columns and the last column with NAs
  bind_cols(data.frame(scan_0_based = rep(0:249, times = 51), # add scan (0 - 249) (width - x axis)
                       index_0_based = rep(0:50, each = 250))) %>% # add index (0 - 50) (slice - z axis - multiple plots)
  # bind_cols(data.frame(scan = rep(1:250, times = 51), # add scan (1 - 250) (width - x axis)
  #                      index = rep(1:51, each = 250))) %>% # add index (1 - 51) (slice - z axis - multiple plots)
  pivot_longer(-c(scan_0_based, index_0_based), names_to = "sample_0_based", values_to = "voltage") %>% # pivot tall
  dplyr::select(-sample_0_based) %>% # drop original sample name
  bind_cols(data.frame(sample_0_based = rep(0:5999, times = 51 * 250))) %>%  # add sample number (1 - 6000) (depth/time - y axis)
  # bind_cols(data.frame(sample = rep(1:6000, times = 51 * 250))) %>%  # add sample number (1 - 6000) (depth/time - y axis)
  dplyr::mutate(bounding_box = case_when( # mutate for if belongs in bounding box. 1 = belongs in bounding box
    scan_0_based >= min_scan & scan_0_based <= max_scan & index_0_based >= min_index & index_0_based <= max_index & sample_0_based >= min_sample & sample_0_based <= max_sample ~ 1,
    TRUE ~ 0
  ))






##- [5.2] summarize tall data  ------------------------------------
# for plotting

# less granularity for faceted
data_tall_summarized_all <- data_tall %>% 
  dplyr::mutate(voltage = abs(voltage)) %>% # make voltage abs
  # dplyr::mutate(scan_width = plyr::round_any(scan, 10)) %>% # round scan length to 5's
  # dplyr::mutate(depth = plyr::round_any(sample, 240)) %>%  # round sample "depth" length to 60's
  dplyr::mutate(scan = plyr::round_any(scan_0_based, 5)) %>% # round scan length to 5's
  # dplyr::mutate(depth = .002*plyr::round_any(sample_0_based, 60)) %>%  # round sample "depth" length to 60's
  dplyr::mutate(sample = plyr::round_any(sample_0_based, 60)) %>%  # round sample "depth" length to 60's
  group_by(index_0_based, scan, sample) %>% # group by rounded vals
  dplyr::summarize(voltage = mean(voltage)) %>% 
  ungroup()

# more granularity for zoom-in
data_tall_summarized_single <- data_tall %>% 
  dplyr::filter(index_0_based == 14) |> # only use one specimen
  dplyr::mutate(voltage = abs(voltage)) %>% # make voltage abs
  # dplyr::mutate(scan_width = plyr::round_any(scan, 10)) %>% # round scan length to 5's
  # dplyr::mutate(depth = plyr::round_any(sample, 240)) %>%  # round sample "depth" length to 60's
  # dplyr::mutate(scan = plyr::round_any(scan_0_based, 1)) %>% # round scan length to 5's
  dplyr::mutate(scan = scan_0_based) %>% # round scan length to 5's
  # dplyr::mutate(depth = .002*plyr::round_any(sample_0_based, 60)) %>%  # round sample "depth" length to 60's
  dplyr::mutate(sample = plyr::round_any(sample_0_based, 15)) %>%  # round sample "depth" length to 60's
  group_by(index_0_based, scan, sample) %>% # group by rounded vals
  dplyr::summarize(voltage = mean(voltage)) %>% 
  ungroup()


# redo for paper
p_all_paper <- data_tall_summarized_all |> 
  # dplyr::filter(index %in% 1:4) %>% 
  ggplot(aes(x = scan, y = sample, fill = voltage)) +
  geom_tile() +
  scale_fill_viridis() +
  facet_wrap(~index_0_based) +
  geom_segment(aes(x = min_scan, xend = min_scan, y = min_sample, yend = max_sample), color = "red", linewidth = .175) + # bounding box
  geom_segment(aes(x = max_scan, xend = max_scan, y = min_sample, yend = max_sample), color = "red", linewidth = .175) + # bounding box
  geom_segment(aes(x = min_scan, xend = max_scan, y = min_sample, yend = min_sample), color = "red", linewidth = .175) + # bounding box
  geom_segment(aes(x = min_scan, xend = max_scan, y = max_sample, yend = max_sample), color = "red", linewidth = .175) + # bounding box
  scale_y_reverse() + 
  theme_bw() + 
  theme(
    text = element_text(size = 14),
    axis.title.x = element_text(size = 19),
    axis.title.y = element_text(size = 19),
    strip.background = element_blank(),
    axis.text.x = element_blank(), # remove axis texts
    axis.text.y = element_blank(),
    legend.title = element_text(family = "serif", size = 19)
  ) +
  labs(x = "Scan", y = "Depth", fill = "|V|")


p_single_paper <- data_tall_summarized_single |> 
  ggplot(aes(x = scan, y = sample, fill = voltage)) +
  geom_tile() +
  scale_fill_viridis() +
  geom_segment(aes(x = min_scan, xend = min_scan, y = min_sample, yend = max_sample), color = "red", linewidth = .5) + # bounding box
  geom_segment(aes(x = max_scan, xend = max_scan, y = min_sample, yend = max_sample), color = "red", linewidth = .5) + # bounding box
  geom_segment(aes(x = min_scan, xend = max_scan, y = min_sample, yend = min_sample), color = "red", linewidth = .5) + # bounding box
  geom_segment(aes(x = min_scan, xend = max_scan, y = max_sample, yend = max_sample), color = "red", linewidth = .5) + # bounding box
  scale_y_reverse() +
  theme_bw() + 
  theme(
    strip.background = element_blank(),
    axis.title.x = element_text(size = 26),
    axis.title.y = element_text(size = 26),
    axis.text.x = element_blank(), # remove axis texts
    axis.text.y = element_blank(), 
    legend.title = element_text(family = "serif", size = 26),
    legend.text = element_text(size = 16)
  ) +
  labs(x = "Scan", y = "Depth", fill = "|V|") 

# read out plots to results/00_wrangle_output/01_filter_wrangle_output/slides
root <- here("results", "00_wrangle_output", "01_filter_wrangle_output")

# this is one used in paper
ggsave(here(root, "MCPC0053_0025_GN_plot_paper.pdf"),
       p_all_paper, 
       width = 9, 
       height = 9, 
       units = "in")

# this is one used in paper
ggsave(here(root, "MCPC0053_0025_GN_plot_index14_paper.pdf"),
       p_single_paper, 
       width = 6, 
       height = 6, 
       units = "in")
