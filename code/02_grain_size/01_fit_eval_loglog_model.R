#-------------------------------------------------------
#- Filename: 01_fit_eval_loglog_model.R
#- Author: Luke Durell
#- Date: 5/7/24 UPDATED for datahub paths 10/1/25
#- Description: fit loglog model to grain size
#-------------------------------------------------------

# explored the loglog linear model and it worked well
# now we formally fit the model, evaluate, and generate plots


#- [0] dependencies ------------------------------------
library(tidyverse)
library(here)
library(ggpubr)

i_am("code/02_grain_size/01_fit_eval_loglog_model.R")

set.seed(1) # shouldn't be necessary, but just in case

# folders to read out
dir.create(here("results", "02_grain_size_output"), showWarnings = F)
dir.create(here("results", "02_grain_size_output", "01_fit_eval_loglog_model_output"), showWarnings = F)
dir.create(here("results", "02_grain_size_output", "01_fit_eval_loglog_model_output", "compare_all_train"), showWarnings = F)
dir.create(here("results", "02_grain_size_output", "01_fit_eval_loglog_model_output", "diagnostic_plots"), showWarnings = F)
dir.create(here("results", "02_grain_size_output", "01_fit_eval_loglog_model_output", "mean_interval_PBs"), showWarnings = F)
dir.create(here("results", "02_grain_size_output", "01_fit_eval_loglog_model_output", "boot_PBs"), showWarnings = F)
dir.create(here("results", "02_grain_size_output", "01_fit_eval_loglog_model_output", "combined_paper_plots"), showWarnings = F)


# root for saving out
root <- here("results", "02_grain_size_output", "01_fit_eval_loglog_model_output")

#- [1] read in data ------------------------------------
MAV_grain <- readRDS(here("data", "02_grain_size", "00_aggregated_data.rds"))
colnames(MAV_grain)


df_all <- MAV_grain |> 
  dplyr::select(MAV = MAV_spec_obs_all, 
                GS = grain_size_um_CED)

df_train <- MAV_grain |> 
  dplyr::select(MAV = MAV_index_spec_obs_train, 
                GS = grain_size_um_CED)


#- [2] fit models ------------------------------------

# log log model with MAV computed by aggregating across entire specimen, without train-test or aggregating to index first
loglogmod_all <- lm(log(GS) ~ log(MAV), data = df_all)
coef_all <- coef(loglogmod_all)

# coef -> exponentiate
# log(gs) = c1 + c2 log(MAV)
# gs = exp(c1) * MAV^c2

# gridx <- seq(0, .2, length.out = 100)
# gridy <- exp(coefs_all[1]) * gridx^(coefs_all[2])
# plot(gridx, gridy)

# log log model with MAV computed by aggregating across pre-aggregated train indices (train heatmap aggregations are averaged)
# this is the model we want to use to tie test predictions to GS
loglogmod_train <- lm(log(GS) ~ log(MAV), data = df_train)

coef_train <- coef(loglogmod_train)

#- [3] test model similarities ------------------------------------

# check coef similarities
compare_all_train_coef <- data.frame(
  model = c("spec_obs_all", "spec_obs_all", "index_spec_obs_train", "index_spec_obs_train"), 
  coef = rep(c("intercept", "B1"), times = 2) ,
  value = c(coef(loglogmod_all), coef(loglogmod_train))
)
# these coefficients are the coefficients of LOG LOG model - intercept need to be exponentiated for use...
write.csv(compare_all_train_coef, here(root, "compare_all_train",  "compare_all_train_coef.csv"), row.names = F)

# plot both models
basic_plotter <- function(df, mod, xlab = "", ylab = "", title = "") {
  
  # x axis and predictions
  grid_x <- data.frame(MAV = seq(from = min(df$MAV), to = max(df$MAV), length = 100))
  grid_y <- data.frame(GS = exp(predict(mod, grid_x, type = "response")))
  grid_df <- bind_cols(grid_x, grid_y)
  grid_df |> 
    ggplot(aes(x = MAV, y = GS)) + 
    geom_line() +
    geom_point(aes(x = MAV, y = GS), data = df) +
    theme_bw() +
    labs(title = title, x = xlab, y = ylab)
}

# coefs
round(exp(coef_all[1]), 4)
round(coef_all[2], 4)

# all mod
basic_plot_all <- basic_plotter(df_all, loglogmod_all, 
        xlab = "MAV over raw data, all indices", y = "Grain Size (um CED)", 
        title = expression("y = 9.2496 * "*MAV^{0.5544}))



# coefs
round(exp(coef_train[1]), 4)
round(coef_train[2], 4)

# train mod
basic_plot_train <- basic_plotter(df_train, loglogmod_train, 
        xlab = "MAV over index-level means, training indices", y = "Grain Size (um CED)", 
        title = expression("y = 9.2631 * "*MAV^{0.5549}))


# paste these plots together
compare_all_train_basic_plots <- ggarrange(plotlist = list(basic_plot_all, basic_plot_train))

# all indices, average over raw specimen level
ggsave(here(root, "compare_all_train", "loglog_all_data.png"), 
       basic_plot_all, 
       width = 4, height = 4)

# training only, average over aggregated index level
ggsave(here(root, "compare_all_train", "loglog_train_data.png"), 
       basic_plot_train, 
       width = 4, height = 4)

ggsave(here(root, "compare_all_train", "compare_all_train_basic_plots.png"), 
       compare_all_train_basic_plots, 
       width = 8, height = 5)


# redo for paper
# all mod
basic_plot_all_paper <- basic_plotter(df_all, loglogmod_all, 
                                      xlab = "MAV: All Raw Data", y = "Grain Size (um CED)", 
                                      title = expression("Grain Size = 9.2496 * "*MAV^{0.5544}))

# train mod
basic_plot_train_paper <- basic_plotter(df_train, loglogmod_train, 
                                        xlab = "MAV: Training Index Means", y = "Grain Size (um CED)", 
                                        title = expression("Grain Size = 9.2631 * "*MAV^{0.5549}))


# paste these plots together
compare_all_train_basic_plots_paper <- ggarrange(plotlist = list(basic_plot_all_paper, basic_plot_train_paper))


ggsave(here(root, "compare_all_train", "compare_all_train_basic_plots_paper.png"), 
       compare_all_train_basic_plots_paper, 
       width = 8, height = 5)

#- [4] model diagnostics ------------------------------------

# matrix of plots
png(here(root, "diagnostic_plots", "diagnostic_plots_matrix.png"), width=6, height=6, units='in', res=300)
layout(matrix(1:4, ncol = 2))
plot(loglogmod_train)
# layout(1)
dev.off()

# single plots
png(here(root, "diagnostic_plots", "diagnostic_plots%01d.png"), width=6, height=6, units='in', res=300)
plot(loglogmod_train, ask = FALSE)
# layout(1)
dev.off()

# all diagnostics look like a good fit https://library.virginia.edu/data/articles/diagnostic-plots

#- [5] plot fitted model with PBs ------------------------------------

pb_plotter <- function(df, mod, xlab = "", ylab = "", title = "", subtitle = "") {
  
  # x axis and predictions
  grid_x <- data.frame(MAV = seq(from = min(df$MAV), to = max(df$MAV), length = 100))
  grid_y <- data.frame(GS = exp(predict(mod, grid_x, type = "response", interval = "prediction", level = .95)))
  grid_df <- bind_cols(grid_x, grid_y)
  ggplot() + 
    geom_line(aes(x = MAV, y = GS.fit), data = grid_df) +
    geom_line(aes(x = MAV, y = GS.lwr), data = grid_df, linetype = 2) +
    geom_line(aes(x = MAV, y = GS.upr), data = grid_df, linetype = 2) +
    geom_point(aes(x = MAV, y = GS), data = df) +
    theme_bw() +
    labs(title = title, x = xlab, y = ylab, subtitle = subtitle)
}

# train mod
loglog_train_plot_with_pb <- pb_plotter(df_train, loglogmod_train, 
                            xlab = "MAV over index-level means, training indices", y = "Grain Size (um CED)", 
                            subtitle = expression("y = 9.2631 * "*MAV^{0.5549}),
                            title = "Fitted log-log model with 95% prediction interval")

# no title for paper
loglog_train_plot_with_pb_notitle <- pb_plotter(df_train, loglogmod_train, 
                                                xlab = "MAV", y = "Grain Size (um CED)", 
                                                subtitle = expression("gs = 9.2631 * "*MAV^{0.5549}))

ggsave(here(root, "loglog_train_plot_with_pb.png"), 
       loglog_train_plot_with_pb, 
       width = 6, height = 4)
ggsave(here(root, "loglog_train_plot_with_pb_paper.png"), 
       loglog_train_plot_with_pb_notitle, 
       width = 6, height = 4)



#- [6] mean-interval PB-PB  ------------------------------------

dir.create(here(root, "mean_interval_PBs"), showWarnings = F)

# we are getting the test aggregated MAV and the aggregated MAV based on means of test upper and lower pbs (conservative estimates of MAV)
df_test <- MAV_grain |> 
  dplyr::select(mcpc_number, 
                cond_label,
                MAV_index_spec_pred_test, 
                MAV_index_spec_pred_test_PB_lwr, 
                MAV_index_spec_pred_test_PB_upr, 
                GS = grain_size_um_CED)

# pivot longer to obtain different categories for MAV
df_test_long <- df_test |>
  tidyr::pivot_longer(starts_with("MAV"), names_to = "category", values_to = "MAV") |> 
  dplyr::mutate(category = case_when(
    category == "MAV_index_spec_pred_test" ~ "point", 
    category == "MAV_index_spec_pred_test_PB_lwr" ~ "lwr", 
    category == "MAV_index_spec_pred_test_PB_upr" ~ "upr"
    ))

# now, obtain fitted and upper/lower prediction intervals at 95% for the point, lower, and upper MAV estimates
# because we have 95% PBs for the MAV and GS loglog, bonferroni results in 90% prediction confidence for these

test_preds <- exp(predict(loglogmod_train, df_test_long, type = "response", interval = "prediction", level = .95))
df_test_long_preds <- df_test_long |> 
  dplyr::bind_cols(test_preds)

write.csv(df_test_long_preds, here(root, "mean_interval_PBs", "test_preds.csv"), row.names = F)
saveRDS(df_test_long_preds, here(root, "mean_interval_PBs", "test_preds.rds"))


#- [7] mean-interval plots of test PB-PB ------------------------------------

# obtain pbpb plot for a given mcpc

pbpb_plotter <- function(mcpc_number) {
  
  # only rows for specified mcpc
  mcpc_df <- df_test_long_preds |> 
    dplyr::filter(mcpc_number == !!mcpc_number) |> # only get data for specified mcpc number
    dplyr::select(category:upr) |> 
    tidyr::pivot_longer(fit:upr, names_to = "category_y", values_to = "GS") |> # want to drop irrelevant data
    dplyr::filter((category == "point" & category_y == "fit") | (category == "lwr" & category_y == "lwr") | (category == "upr" & category_y == "upr"))
                  

  # get segments for connecting lines (x1, x2, y1, y2) - each row defines a line
  seg_df <- data.frame(
    x1 = c(mcpc_df$MAV[1], 0, mcpc_df$MAV[2], 0, mcpc_df$MAV[3], 0), # x vals are MAV: range from 
    x2 = rep(mcpc_df$MAV, each = 2),
    y1 = c(0, mcpc_df$GS[1], 0, mcpc_df$GS[2], 0, mcpc_df$GS[3]),
    y2 = rep(mcpc_df$GS, each = 2)
  )
  
  # get intervals for plotting on the axes
  int_df <- data.frame(
    x1 = c(mcpc_df$MAV[2], 0),
    x2 = c(mcpc_df$MAV[3], 0),
    y1 = c(0, mcpc_df$GS[2]), 
    y2 = c(0, mcpc_df$GS[3])
  )

  # base plot (from = 0.001 as example of very close to 0, but cannot be zero as log(0) is -Infty)
  grid_x <- data.frame(MAV = seq(from = 0.001, to = max(df_test_long_preds$MAV), length = 100))
  grid_y <- data.frame(GS = exp(predict(loglogmod_train, grid_x, type = "response", interval = "prediction", level = .95)))
  grid_df <- bind_cols(grid_x, grid_y)
  
  ggplot() + 
    geom_line(aes(x = MAV, y = GS.fit), data = grid_df) +
    geom_line(aes(x = MAV, y = GS.lwr), data = grid_df, linetype = 2) +
    geom_line(aes(x = MAV, y = GS.upr), data = grid_df, linetype = 2) +
    geom_segment(aes(x = x1, xend = x2, y = y1, yend = y2), data = seg_df, linetype = 3) +
    geom_segment(aes(x = x1, xend = x2, y = y1, yend = y2), data = int_df, linetype = 1, size = 3) +
    theme_classic() +
    ylim(c(0, max(grid_y$GS.upr))) +
    xlim(c(0, max(grid_x$MAV))) +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0)) +
    labs(title = paste0(mcpc_number, ": Prediction of grain size based on predicted MAV"), x = "MAV", y = "Grain Size (um CED)", subtitle = "Overall 90% prediction intervals")
}

# read out
unique_mcpc <- unique(df_test_long_preds$mcpc_number)

dir.create(here(root, "mean_interval_PBs", "pbpb_plots"), showWarnings = F)

for (i in unique_mcpc) {
  
  pbpb_plot <- pbpb_plotter(i)
  
  ggsave(here(root, "mean_interval_PBs", "pbpb_plots", paste0(i, ".png")), 
         pbpb_plot, 
         width = 6, height = 4)
  
  
}



#- [8] bootstrap PB-PB  ------------------------------------

dir.create(here(root, "boot_PBs"), showWarnings = F)

# we are getting the test aggregated MAV and the aggregated MAV based on means of test upper and lower pbs (conservative estimates of MAV)
df_test <- MAV_grain |> 
  dplyr::select(mcpc_number, 
                cond_label,
                MAV_index_spec_pred_test, 
                MAV_index_spec_pred_test_PB_lwr = MAV_index_spec_pred_test_PB_lwr_boot_95,  # use the bootstrap PBs
                MAV_index_spec_pred_test_PB_upr = MAV_index_spec_pred_test_PB_upr_boot_95, 
                GS = grain_size_um_CED)

# pivot longer to obtain different categories for MAV
df_test_long <- df_test |>
  tidyr::pivot_longer(starts_with("MAV"), names_to = "category", values_to = "MAV") |> 
  dplyr::mutate(category = case_when(
    category == "MAV_index_spec_pred_test" ~ "point", 
    category == "MAV_index_spec_pred_test_PB_lwr" ~ "lwr", 
    category == "MAV_index_spec_pred_test_PB_upr" ~ "upr"
  ))

# now, obtain fitted and upper/lower prediction intervals at 95% for the point, lower, and upper MAV estimates
# because we have 95% PBs for the MAV and GS loglog, bonferroni results in 90% prediction confidence for these

test_preds <- exp(predict(loglogmod_train, df_test_long, type = "response", interval = "prediction", level = .95))
df_test_long_preds <- df_test_long |> 
  dplyr::bind_cols(test_preds)

write.csv(df_test_long_preds, here(root, "boot_PBs", "test_preds.csv"), row.names = F)
saveRDS(df_test_long_preds, here(root, "boot_PBs", "test_preds.rds"))


#- [9] bootstrap plots of test PB-PB ------------------------------------

# obtain pbpb plot for a given mcpc

pbpb_plotter <- function(mcpc_number, include_title = TRUE) {
  
  # only rows for specified mcpc
  mcpc_df <- df_test_long_preds |> 
    dplyr::filter(mcpc_number == !!mcpc_number) |> # only get data for specified mcpc number
    dplyr::select(category:upr) |> 
    tidyr::pivot_longer(fit:upr, names_to = "category_y", values_to = "GS") |> # want to drop irrelevant data
    dplyr::filter((category == "point" & category_y == "fit") | (category == "lwr" & category_y == "lwr") | (category == "upr" & category_y == "upr"))
  
  
  # get segments for connecting lines (x1, x2, y1, y2) - each row defines a line
  seg_df <- data.frame(
    x1 = c(mcpc_df$MAV[1], 0, mcpc_df$MAV[2], 0, mcpc_df$MAV[3], 0), # x vals are MAV: range from 
    x2 = rep(mcpc_df$MAV, each = 2),
    y1 = c(0, mcpc_df$GS[1], 0, mcpc_df$GS[2], 0, mcpc_df$GS[3]),
    y2 = rep(mcpc_df$GS, each = 2)
  )
  
  # get intervals for plotting on the axes
  int_df <- data.frame(
    x1 = c(mcpc_df$MAV[2], 0),
    x2 = c(mcpc_df$MAV[3], 0),
    y1 = c(0, mcpc_df$GS[2]), 
    y2 = c(0, mcpc_df$GS[3])
  )
  
  # base plot (from = 0.001 as example of very close to 0, but cannot be zero as log(0) is -Infty)
  grid_x <- data.frame(MAV = seq(from = 0.001, to = max(df_test_long_preds$MAV), length = 100))
  grid_y <- data.frame(GS = exp(predict(loglogmod_train, grid_x, type = "response", interval = "prediction", level = .95)))
  grid_df <- bind_cols(grid_x, grid_y)
  
  plt <- ggplot() + 
    geom_line(aes(x = MAV, y = GS.fit), data = grid_df) +
    geom_line(aes(x = MAV, y = GS.lwr), data = grid_df, linetype = 2) +
    geom_line(aes(x = MAV, y = GS.upr), data = grid_df, linetype = 2) +
    geom_segment(aes(x = x1, xend = x2, y = y1, yend = y2), data = seg_df, linetype = 3) +
    geom_segment(aes(x = x1, xend = x2, y = y1, yend = y2), data = int_df, linetype = 1, size = 3) +
    theme_classic() +
    ylim(c(0, max(grid_y$GS.upr))) +
    xlim(c(0, max(grid_x$MAV))) +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0))
  
  if (include_title) {
    plt +
      labs(title = paste0(mcpc_number, ": Prediction of grain size based on predicted MAV"), x = "MAV", y = "Grain Size (um CED)", subtitle = "Overall 90% prediction intervals")
  } else {
    plt +
      labs(x = "MAV", y = "Grain Size (um CED)")
  }
}

# read out
unique_mcpc <- unique(df_test_long_preds$mcpc_number)

dir.create(here(root, "boot_PBs", "pbpb_plots"), showWarnings = F)

for (i in unique_mcpc) {
  
  pbpb_plot <- pbpb_plotter(i)
  
  ggsave(here(root, "boot_PBs", "pbpb_plots", paste0(i, ".png")), 
         pbpb_plot, 
         width = 6, height = 4)
  
  
}

# repeat for paper (without title or subtitle
unique_mcpc <- unique(df_test_long_preds$mcpc_number)

dir.create(here(root, "boot_PBs", "pbpb_plots_paper"), showWarnings = F)

for (i in unique_mcpc) {
  
  pbpb_plot <- pbpb_plotter(i, include_title = FALSE)
  
  ggsave(here(root, "boot_PBs", "pbpb_plots_paper", paste0(i, ".png")), 
         pbpb_plot, 
         width = 6, height = 4)
  
  
}




#- [10] COMBINED PLOTS (a-d) FOR PAPER ------------------------------------

# interested in four plots - we go ahead and update them for the paper:

text_size <- 14
title_size <- 16.5



# these two plots make up compare_all_train_basic_plots_paper with ggarrange(plotlist = list(basic_plot_all_paper, basic_plot_train_paper))
p1 <- basic_plot_all_paper + 
  theme(    
    text = element_text(size = text_size),
    axis.title.x = element_text(size = title_size),
    axis.title.y = element_text(size = title_size) 
  )
p2 <- basic_plot_train_paper +
  theme(    
    text = element_text(size = text_size),
    axis.title.x = element_text(size = title_size),
    axis.title.y = element_text(size = title_size) 
  )

# this is a modified version of loglog_train_plot_with_pb_notitle

# no subtitle
pb_plotter_paper_modified <- function(df, mod, xlab = "", ylab = "", title = "") {
  
  # x axis and predictions
  grid_x <- data.frame(MAV = seq(from = min(df$MAV), to = max(df$MAV), length = 100))
  grid_y <- data.frame(GS = exp(predict(mod, grid_x, type = "response", interval = "prediction", level = .95)))
  grid_df <- bind_cols(grid_x, grid_y)
  ggplot() + 
    geom_line(aes(x = MAV, y = GS.fit), data = grid_df) +
    geom_line(aes(x = MAV, y = GS.lwr), data = grid_df, linetype = 2) +
    geom_line(aes(x = MAV, y = GS.upr), data = grid_df, linetype = 2) +
    geom_point(aes(x = MAV, y = GS), data = df) +
    theme_bw() +
    labs(title = title, x = xlab, y = ylab)
}



p3 <- pb_plotter_paper_modified(df_train, loglogmod_train, 
                 xlab = "MAV: Training Index Means", y = "Grain Size (um CED)", 
                 title = expression("Grain Size = 9.2631 * "*MAV^{0.5549})) +
  theme(    
    text = element_text(size = text_size),
    axis.title.x = element_text(size = title_size),
    axis.title.y = element_text(size = title_size) 
  )

# this is an unmodified version of MCPC0028 (the pbpb plot used in the paper)
p4 <- pbpb_plotter("MCPC0028", FALSE) +
  theme(    
    text = element_text(size = text_size),
    axis.title.x = element_text(size = title_size),
    axis.title.y = element_text(size = title_size) 
  )

dir.create(here(root, "combined_paper_plots"), showWarnings = F)

ggsave(here(root, "combined_paper_plots", "p1_compare_all_train_basic_plots_paper.png"),
       p1, 
       width = 4,
       height = 4
       )

ggsave(here(root, "combined_paper_plots", "p2_compare_all_train_basic_plots_paper.png"),
       p2, 
       width = 4,
       height = 4
       )

ggsave(here(root, "combined_paper_plots", "p3_loglog_train_plot_with_pb.png"),
       p3, 
       width = 4,
       height = 4
       )

ggsave(here(root, "combined_paper_plots", "p4_MCPC0028.png"),
       p4, 
       width = 4,
       height = 4
       )
