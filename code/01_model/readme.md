## 01_model README 
#### Luke Durell
#### updated Oct 16, 2025

***throughout, base zero is used for 250 scans (width, 0-249), 6000 samples (depth, 0-5999) and 51 indices (slice, 0-50)***

#### Overview
The 01_model folder contains scripts for modeling the MCPC data

#### Root folders
- 01_train_test_split.R: split data into train/test
- 02_fit_and_interpret: fit models and prediction bands, produce various plots
  - 00_fit_tidymodels.R:  script to filter data by valid specimens and fit a suite of methods and recipes (w/ grid search over hyperparams). Outputs relevant workflows, prediction metric evaluation, and split data to results/01_model_output
  - 01_eval_interpret_tidymodels.R: script to generate various plots evaluating the fitted models, outputting images to results/01_model_output, including test/train predictions from RF and xgboost (01_model_output/02_fit_and_interpret_output/01_eval_interpret_tidymodels_output/mcpc_dat_pred.rds)
  - 02_oob_prediction_intervals.R: generate prediction intervals based on out of bag prediction errors. outputs mcpc_dat_pred with PI columns (01_model_output/02_fit_and_interpret_output/02_oob_prediction_intervals_output/mcpc_dat_pred_PI_alp.1.rds), PI plots, and coverage tables for 90% PIs and bonferroni-adjusted PIs in preparation for specimen-level aggregation. 
  - 03_specimen_level_bootstrap_PBs.R: generate bootstrapped prediction intervals for the specimen-level MAV by bootstrapping the test set index MAV and recomputing specimen-level MAV. Obtain the distribution of absolute error by subtracting the bootstrapped averages from the test set specimen MAV. Extract the 1-alpha/2 quantile for 1-alpha confidence 2-sided PI and add/subtract to the predicted test-index specimen-level MAV. 
