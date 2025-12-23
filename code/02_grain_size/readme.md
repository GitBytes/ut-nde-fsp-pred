## 02_grain_size README 
#### Luke Durell
#### updated Oct 16, 2025

***throughout, base zero is used for 250 scans (width, 0-249), 6000 samples (depth, 0-5999) and 51 indices (slice, 0-50)***

#### Overview
The 02_grain_size folder contains scripts for extending modeling to grain size prediction

#### Root folders

- 00_aggregate_data_by_specimen.R: script to summarize GN voltage data by specimen (both from raw and from index) to compare with grain size. Outputs data to `data/02_grain_size`
- 02_fit_eval_loglog_model.R: script to fit, evaluate diagnostics, and generate plots (including bonferroni adjusted PB-PB plots). The contents of `results/02_grain_size_output/02_fit_eval_loglog_model_output` are described below:
  - `boot_PBs` folder: contains results and plots based on the bootstrap approach for PBs (in paper)
    - `pbpb_plots` folder: contains pbpb plots with bonferroni adjusted PBs for MAV and GS for each MCPC
    - test_preds.csv, test_preds.rds: test MAV, lwr, and upr PBs and their corresponding loglog fit, lwr, and upr PBs. 
  - `compare_all_train` folder: contains plot and csv comparing fitting log-log model with all data aggregated from raw vs. train data aggregated from pre-aggregated indices.
  - `diagnostic_plots` folder: contains diagnostic plots of log-log model, establishing good performance
  - loglog_train_plot_with_pb.png: loglog plot with 95% PB and train points
  - `mean_interval_PBs` folder: contains results and plots based on the mean-interval approach for PBs (original)
    - `pbpb_plots` folder: contains pbpb plots with bonferroni adjusted PBs for MAV and GS for each MCPC
    - test_preds.csv, test_preds.rds: test MAV, lwr, and upr PBs and their corresponding loglog fit, lwr, and upr PBs. 
