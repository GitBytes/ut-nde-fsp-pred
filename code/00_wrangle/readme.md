## 00_wrangle README 
#### Luke Durell
#### updated Oct 16, 2025

***throughout, base zero is used for 250 scans (width, 0-249), 6000 samples (depth, 0-5999) and 51 indices (slice, 0-50)***

#### Overview
The 00_wrangle folder contains scripts for preprocessing the MCPC data

#### Root folders

- 00_collect_paths
  - collect_GN_paths.R: script to collect all paths of GN datasets
  - collect_ts_paths.R: script to collect all paths (and sheets) of the time series/process parameter datasets
- 01_filter_wrangle
  - 00_GN_filter_bounding_box.R: filter data with bounding box overlaid - save out joined bounding box and GN path data to `data`, filtered GN tables to `data`, and plots for paper with overlaid bounding boxes to `results`.
  - 01_map_GN_ts.R: join metadata for GN and ts data (plate, mcpc_numbers, conditions, etc.) and file paths to have a unified sheet controlling data location for each observation. 
  - 02_ts_summ_by_index.R: average process parameter time series per "slice"/index 
  - 03_GN_tall_function.R: function to read in GN csvs from `data/00_wrangle/01_filter_wrangle_output/00_GN_filter_bounding_box_output` and output a large stacked/pivoted data frame for further summarizing/plotting. Chose not to permanently keep the stacked frame to reduce storing lots of data (600+MB).
  - 04_ts_meta_join.R: mutate and join time series process parameters and condition metadata
  - 05_GN_ts_meta_join_regularize_by_index.R: join GN voltage data, time series process parameters, and condition metadata. Aggregate into mean voltage/pp per index. Regularize index onto 0-1 domain. outputs to data/00_wrangle/01_filter_wrangle_output/05_GN_ts_meta_join_regularize_by_index_output.csv
  - 06_lookup_tables.R: lookup tables for specimens, conditions, and pp variables for mapping specimens to conditions and fancy plotting. outputs to data/00_wrangle/01_filter_wrangle_output/06_lookup_tables_output





