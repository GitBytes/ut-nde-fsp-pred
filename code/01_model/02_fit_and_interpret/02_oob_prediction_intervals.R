#-------------------------------------------------------
#- Filename: 02_oob_prediction_intervals.R
#- Author: Luke Durell
#- Date: 4/30/2024 UPDATED for datahub paths 10/1/25
#- Description: obtain oob prediction intervals
#-------------------------------------------------------

#- [0] dependencies ------------------------------------

library(tidymodels)
library(here)
library(randomForest) # for predict function

here::i_am("code/01_model/02_fit_and_interpret/02_oob_prediction_intervals.R")

# set up 
dir.create(here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output"), showWarnings = F)
dir.create(here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "tables"), showWarnings = F)
dir.create(here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "plots"), showWarnings = F)


set.seed(1)

#- [1] read in fitted objs ------------------------------------

mcpc_dat_pred <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "mcpc_dat_pred.rds"))
randomForest_obj <- readRDS(here("results", "01_model_output", "02_fit_and_interpret_output", "01_eval_interpret_tidymodels_output", "randomForest_obj.rds"))


#- [2] RFOOB function ------------------------------------

alp <- .1 # suppose we want to target 90% PIs

# in practice, we want to have PIs for two alphas:
# .1 (90% PIs) and 0.05/#num_test_in_spec
# the first is for individual PIs, and the second is for bonferonni correction

# we target an overall 90% for the grain-size step
# we will have two final PIs (log-log and specimen prediction)
# if we want to achieve 90% PIs, we will need to set alpha = alpha/2 = .1/2 = 0.05
# thus, we need to construct the two PIs (log-log and specimen prediction) as 1-0.05 = 95% PIs

# thus, we need to target a 95% PI for this RFOOB interval, thus the 0.05/#num_test_in_spec
# so we need to set alp = .1 for the first approach and alp = .05 for second


RFOOB <- function(randomForest_obj, mcpc_dat_pred, alp, bonf = FALSE) {
  
  # compute the out of bag error
  oob_error <- randomForest_obj$y - randomForest_obj$predicted
  
  # using the symmetric OOB intervals (hence, abs())
  # this vector will be used for quantiles based on specified alpha
  oob_abs_error <- sort(abs(oob_error))
  
  # obtain test data and predictions
  
  # extract test data
  mcpc_test <- mcpc_dat_pred |> 
    dplyr::filter(train_id == 0)
  
  # bind a column with alpha - if bonf = FALSE, we just use the specified alp for all obs
  # otherwise, we want to compute a bonferonni alpha corresponding to the number of test indices per mcpc number
  
  if (bonf) { # if we use bonferonni...
    
    # obtain bonferonni correction
    mcpc_test_alp_lookup <- mcpc_test |> 
      dplyr::group_by(mcpc_number) |> # group by specimen
      dplyr::summarize(num_test_in_mcpc = n()) |> 
      dplyr::ungroup() |> 
      dplyr::mutate(alpha = alp/num_test_in_mcpc) # bonferonni alpha
    
    mcpc_test_alp <- mcpc_test |> 
      left_join(mcpc_test_alp_lookup |> dplyr::select(mcpc_number, alpha))

  } else {
    mcpc_test_alp <- mcpc_test |> 
      dplyr::bind_cols(data.frame(alpha = alp)) # otherwise just specify the same alp for all observations
  }
  
  # number of test obs
  ntest <- nrow(mcpc_test_alp)
  
  # predictions
  rf_pred <- mcpc_test_alp$rf_pred
  
  # specify alpha: use a vector equal to mcpc_test 
  alp_vec <- mcpc_test_alp$alpha

  # vectors to fill with upper and lower PI for regular alpha and bonferonni 
  upr <- rep(NA, ntest)
  lwr <- rep(NA, ntest)
  
  # this is the OOB PI step from RFOOBInterval
  for (i in 1:ntest) {
    upr[i] <- rf_pred[i] + quantile(oob_abs_error, 1-alp_vec[i])
    lwr[i] <- rf_pred[i] - quantile(oob_abs_error, 1-alp_vec[i])
  }
  
  # read it out
  mcpc_test_alp |> 
    bind_cols(data.frame(
      lwr = lwr, 
      upr = upr
    ))
  
}



#- [3] compute RFOOB ------------------------------------

mcpc_test_PI_alp <- RFOOB(randomForest_obj, mcpc_dat_pred, alp = .1) # 90% CIs for plots and "terminal" analysis of the per-index preds
mcpc_test_PI_bonf <- RFOOB(randomForest_obj, mcpc_dat_pred, alp = .05, bonf = TRUE) # 95% CIs for comparing with aggregated grain size pred

saveRDS(mcpc_test_PI_alp, here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "mcpc_dat_pred_PI_alp.1.rds"))
write.csv(mcpc_test_PI_alp, here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "mcpc_dat_pred_PI_alp.1.csv"), row.names = F)
saveRDS(mcpc_test_PI_bonf, here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "mcpc_dat_pred_PI_alp.05_bonf.rds"))
write.csv(mcpc_test_PI_bonf, here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "mcpc_dat_pred_PI_alp.05_bonf.csv"), row.names = F)

#- [4] plots and tables ------------------------------------

#- [4.1] overall plot ------------------------------------

mcpc_test_PI_dat <- mcpc_test_PI_alp

overall_plot <- function(mcpc_test_PI_dat, ttl = "Test set predicted MAV with 90% PIs") {
  
  dat <- mcpc_test_PI_dat |> 
    dplyr::select(cond_label, mcpc_number, index_0_based, mean_voltage, rf_pred, lwr, upr) |> 
    dplyr::arrange(cond_label, mcpc_number, index_0_based) |> 
    dplyr::mutate(row_num = row_number()) # add row number to correspond to a specific index
  
  dat |> 
    ggplot(aes(x = row_num, y = rf_pred, color = cond_label)) +
    geom_pointrange(aes(ymin = lwr, ymax = upr), size = .2) +
    geom_point(aes(x = row_num, y = mean_voltage), color = "black", shape = 8, size = .5) +
    theme_bw() +
    theme(axis.text.x = element_blank(), 
          axis.ticks.x = element_blank()) +
    labs(x = "Test set observations, arranged by index location, condition, and MCPC", y = "index-level MAV", 
         title = ttl, subtitle = "black stars are observed MAV")
  
}


overall_alp <- overall_plot(mcpc_test_PI_alp)

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "plots", "overall_PI_plot_alp.1.png"),
       overall_alp, 
       height = 7, width = 10)



overall_bonf <- overall_plot(mcpc_test_PI_bonf, ttl = "Test set predicted MAV with Bonferroni-corrected PIs")

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "plots", "overall_PI_plot_alp.05_bonf.png"),
       overall_bonf, 
       height = 7, width = 10)





# redo for paper

overall_plot_paper <- function(mcpc_test_PI_dat) {
  
  dat <- mcpc_test_PI_dat |> 
    dplyr::select(cond_label, mcpc_number, index_0_based, mean_voltage, rf_pred, lwr, upr) |> 
    dplyr::arrange(cond_label, mcpc_number, index_0_based) |> 
    dplyr::mutate(row_num = row_number()) |>  # add row number to correspond to a specific index
    dplyr::mutate(cond_label_short = str_sub(cond_label, 1, 3)) # shorten cond label 
  
  dat |> 
    ggplot(aes(x = row_num, y = rf_pred, color = cond_label_short)) +
    geom_pointrange(aes(ymin = lwr, ymax = upr), size = .2) +
    geom_point(aes(x = row_num, y = mean_voltage), color = "black", shape = 8, size = .5) +
    theme_bw() +
    theme(
      text = element_text(size = 12),
      axis.title.x = element_text(size = 14),
      axis.title.y = element_text(size = 14),
      axis.text.x = element_blank(), 
      axis.ticks.x = element_blank()
      ) +
    labs(x = "Test Set Observations", 
         y = "MAV",
         color = "Condition")
  
}

overall_alp_paper <- overall_plot_paper(mcpc_test_PI_alp)

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "plots", "overall_PI_plot_alp.1_paper.pdf"),
       overall_alp_paper, 
       height = 4, width = 8)

#- [4.2] faceted plot ------------------------------------

facet_plot <- function(mcpc_test_PI_dat, ttl = "Test set predicted MAV with 90% PIs") {
  
  # reorder mcpc_number factor by cond for plotting
  # need to order MCPC number by condition 
  levs <- mcpc_test_PI_dat %>% 
    group_by(mcpc_number) %>% 
    summarize(cond = unique(cond_label)) %>% # obtain conditions
    arrange(cond) %>% # reorder so first levels of mcpc number correspond to condition 1 and so on
    dplyr::select(mcpc_number) %>%
    unlist() # unlist into a vector for calling in `factor()`
  
  mcpc_test_PI_dat <- mcpc_test_PI_dat |> 
    dplyr::mutate(mcpc_number = factor(mcpc_number, levels = levs)) # update mcpc factor orderings for fancy plotting
  
  dat <- mcpc_test_PI_dat |> 
    dplyr::select(cond_label, mcpc_number, index_0_based, mean_voltage, rf_pred, lwr, upr) |> 
    dplyr::arrange(cond_label, mcpc_number, index_0_based) |> 
    dplyr::mutate(row_num = row_number()) # add row number to correspond to a specific index
  
  dat |> 
    ggplot(aes(x = row_num, y = rf_pred, color = cond_label)) +
    geom_pointrange(aes(ymin = lwr, ymax = upr), size = .2) +
    geom_point(aes(x = row_num, y = mean_voltage), color = "black", shape = 8, size = .5) +
    theme_bw() +
    facet_wrap(~mcpc_number, scales = "free") + 
    theme(axis.text.x = element_blank(), 
          axis.ticks.x = element_blank()) +
    labs(x = "Test set observations, arranged by index location", y = "index-level MAV", 
         title = ttl, subtitle = "black stars are observed MAV")
  
  
}


faceted_alp <- facet_plot(mcpc_test_PI_alp)

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "plots", "faceted_PI_plot_alp.1.pdf"),
       faceted_alp, 
       height = 7, width = 10)

faceted_bonf <- facet_plot(mcpc_test_PI_bonf, ttl = "Test set predicted MAV with Bonferroni-corrected PIs")

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "plots", "faceted_PI_plot_alp.05_bonf.png"),
       faceted_bonf, 
       height = 7, width = 10)



# repeat for paper
facet_plot_paper <- function(mcpc_test_PI_dat) {
  
  # reorder mcpc_number factor by cond for plotting
  # need to order MCPC number by condition 
  levs <- mcpc_test_PI_dat %>% 
    dplyr::mutate(mcpc_number = str_sub(mcpc_number, 5, 8)) |>
    group_by(mcpc_number) %>% 
    summarize(cond = unique(cond_label)) %>% # obtain conditions
    arrange(cond) %>% # reorder so first levels of mcpc number correspond to condition 1 and so on
    dplyr::select(mcpc_number) %>%
    unlist() # unlist into a vector for calling in `factor()`
  
  mcpc_test_PI_dat <- mcpc_test_PI_dat |> 
    dplyr::mutate(mcpc_number = str_sub(mcpc_number, 5, 8)) |>
    dplyr::mutate(mcpc_number = factor(mcpc_number, levels = levs)) # update mcpc factor orderings for fancy plotting
  
  dat <- mcpc_test_PI_dat |> 
    dplyr::select(cond_label, mcpc_number, index_0_based, mean_voltage, rf_pred, lwr, upr) |> 
    dplyr::arrange(cond_label, mcpc_number, index_0_based) |> 
    dplyr::mutate(row_num = row_number()) |> # add row number to correspond to a specific index
    dplyr::mutate(cond_label_short = str_sub(cond_label, 1, 3)) # shorten cond label 
  
  dat |> 
    ggplot(aes(x = row_num, y = rf_pred, color = cond_label_short)) +
    geom_pointrange(aes(ymin = lwr, ymax = upr), size = .2) +
    geom_point(aes(x = row_num, y = mean_voltage), color = "black", shape = 8, size = .5) +
    theme_bw() +
    facet_wrap(~mcpc_number, scales = "free") + 
    theme(axis.text.x = element_blank(), 
          text = element_text(size = 13),
          axis.title.x = element_text(size = 15),
          axis.title.y = element_text(size = 15),
          strip.background = element_blank(),
          axis.ticks.x = element_blank()) +
    labs(x = "Test Set Observations", 
         y = "MAV",
         color = "Condition")
  
}


faceted_alp_paper <- facet_plot_paper(mcpc_test_PI_alp)

ggsave(here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "plots", "faceted_PI_plot_alp.1_paper.pdf"),
       faceted_alp_paper, 
       height = 5.6, width = 8)


#- [4.3] empirical coverage table ------------------------------------

tab_fun <- function(mcpc_test_PI_dat) {
  mcpc_test_PI_dat |> 
    dplyr::mutate(in_PI = mean_voltage < upr & mean_voltage > lwr) |> 
    group_by(cond_label, mcpc_number) |> 
    summarize(coverage = mean(in_PI))
}

coverage_alp <- tab_fun(mcpc_test_PI_alp)

saveRDS(coverage_alp, here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "tables", "coverage_PI_table_alp.1.rds"))
write.csv(coverage_alp, here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "tables", "coverage_PI_table_alp.1.csv"), row.names = F)

coverage_bonf <- tab_fun(mcpc_test_PI_bonf)

saveRDS(coverage_bonf, here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "tables", "coverage_PI_table_alp.05_bonf.rds"))
write.csv(coverage_bonf, here("results", "01_model_output", "02_fit_and_interpret_output", "02_oob_prediction_intervals_output", "tables", "coverage_PI_table_alp.05_bonf.csv"), row.names = F)





#- [X] original PI function for reference ------------------------------------
# https://github.com/haozhestat/RFIntervals
# RFOOBInterval <- function(x, 
#                           y, 
#                           x0, 
#                           ntree = 1000, 
#                           alpha = 0.10, 
#                           symmetry = TRUE,
#                           mtry = if (!is.null(y) && !is.factor(y))
#                             max(floor(ncol(x)/3), 1) else floor(sqrt(ncol(x))), 
#                           nodesize = if (!is.null(y) && !is.factor(y)) 5 else 1){
#   x <- as.matrix(x)
#   x0 <- as.matrix(x0)
#   colnames(x) <- 1:ncol(x)
#   rownames(x) <- 1:nrow(x)
#   colnames(x0) <- 1:ncol(x0)
#   rownames(x0) <- 1:nrow(x0)
#   
#   n = nrow(x)
#   ntest = nrow(x0)
#   
#   rf = randomForest(x=x, y=y, ntree=ntree, mtry = mtry, nodesize = nodesize,
#                     keep.forest=TRUE, keep.inbag=TRUE)
#   
#   test_pred <- predict(rf, x0)
#   oob_abs_error = sort(abs(y - rf$predicted))
#   oob_error = sort(y - rf$predicted)
#   
#   upper_pred = rep(NA, ntest)
#   lower_pred = rep(NA, ntest)
#   
#   ## symmetry = TRUE leads to the symmetric OOB Intervals
#   ## symmetry = FALSE leads to the standard OOB Intervals
#   if(symmetry){
#     for (i in 1:ntest){
#       upper_pred[i] = test_pred[i] + quantile(oob_abs_error,1-alpha)
#       lower_pred[i] = test_pred[i] - quantile(oob_abs_error,1-alpha)
#     }
#   }
#   else{
#     for (i in 1:ntest){
#       upper_pred[i] = test_pred[i] + quantile(oob_error, 1-alpha/2)
#       lower_pred[i] = test_pred[i] + quantile(oob_error, alpha/2)
#     }
#     
#   }
#   
#   return(list(pred = matrix(test_pred,ntest,1),
#               lo = matrix(lower_pred,ntest,1), 
#               up = matrix(upper_pred,ntest,1), 
#               fit = matrix(predict(rf,x),n,1)))
# }


#- [X] ensure keep.inbag not needed ------------------------------------
# 
# n <- nrow(mtcars)
# 
# in_train <- sample(1:n, .8*n)
# 
# 
# train <- mtcars[in_train, ]
# test <- mtcars[-in_train, ]
# 
# train_X <- train[, -1]
# train_y <- train[, 1]
# test_X <- test[, -1]
# test_y <- test[, 1]
# 
# set.seed(1)
# rfkeep <- randomForest(train_X, train_y, ntree = 200, keep.forest = TRUE, keep.inbag = TRUE)
# pred1 <- predict(rfkeep, test_X)
# errs1 <- abs(train_y - rfkeep$predicted)
# errs11 <- abs(rfkeep$y - rfkeep$predicted)
# 
# set.seed(1)
# rfnokeep <- randomForest(train_X, train_y, ntree = 200, keep.forest = TRUE, keep.inbag = FALSE)
# pred2 <- predict(rfnokeep, test_X)
# errs2 <- abs(train_y - rfnokeep$predicted)
# errs22 <- abs(rfnokeep$y - rfnokeep$predicted)
# 
# 
# # should all be zero
# sum(pred1 != pred2)
# sum(errs1 - errs2)
# sum(errs1 - errs11)
# sum(errs2 - errs22)
