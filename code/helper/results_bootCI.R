library(boot)
library(Metrics)
library(pROC)
library(DescTools)
library(scoringRules)
library(verification)

# define metrics ---------------------------------------------------------------

acc_range <- function(pred, true, points){
  diff <- abs(true - pred)
  mean(diff <= points)*100
}

acc <- function(pred, true){
  mean(pred == true)*100
}

sens <- function(pred, true, positive = 1) {
  conf_mat <- table(true, pred)
  
  TP <- conf_mat[as.character(positive), as.character(positive)]
  FN <- sum(conf_mat[as.character(positive), ]) - TP
  
  sens <- TP / (TP + FN)
  sens * 100
}

# sens <- function(pred, true){
#   conf_mat <- table(true, pred)
#   sens <- conf_mat[2,2]/sum(conf_mat[2,])
#   round(sens*100, 2)
# }

spec <- function(pred, true, positive = 1) {
  conf_mat <- table(true, pred)
  
  # negative = every class except positive
  negative <- setdiff(rownames(conf_mat), as.character(positive))
  
  TN <- conf_mat[negative, negative]
  FP <- sum(conf_mat[negative, ]) - TN
  
  spec <- TN / (TN + FP)
  spec * 100
}

# spec <- function(pred, true){
#   conf_mat <- table(true, pred)
#   spec <- conf_mat[1,1]/sum(conf_mat[1,])
#   round(spec*100,2)
# }


# Define wrapper ---------------------------------------------------------------

acc_range_wrapper <- function(dat, i, points, ...){
  s <- dat[i, ]
  acc_range(s$pred, s$true, points)
}

acc_wrapper <- function(dat, i, ...){
  s <- dat[i, ]
  acc(s$pred, s$true)
}

sens_wrapper <- function(dat, i, ...){
  s <- dat[i, ]
  sens(s$pred, s$true)
}

spec_wrapper <- function(dat, i, ...){
  s <- dat[i, ]
  spec(s$pred, s$true)
}

qwk_wrapper <- function(dat, i, ...){
  s <- dat[i, ]
  ScoreQuadraticWeightedKappa(s$pred, s$true)
}

rmse_wrapper <- function(dat, i, ...){
  s <- dat[i, ]
  rmse(s$true, s$pred)
}

auc_wrapper <- function(dat, i, ...){
  s <- dat[i, ]
  auc(roc(s$true, s$pred, levels = c(0,1)))
}

brier_wrapper <- function(dat, i, ...){
  s <- dat[i, ]
  BrierScore(s$true, s$pred)
}

rps_wrapper <- function(dat, i, name_pred, ...){
  s <- dat[i, ]
  mean(rps(s$true, as.matrix(s[ ,paste0(name_pred, c(0:6))]))$rps)
}
  

# Bootstrapping ----------------------------------------------------------------

results_boot <- function(data, name_true, name_pred, 
                         fun = c("qwk", "acc", "acc_range", "sens", "spec", "rmse", "auc", "brier", "rps"), 
                         points = 1, to_numeric = TRUE) {
  
  if(fun != "rps"){
    data$pred <- data[, name_pred]
  }
  data$true <- data[, name_true]
  
  if(to_numeric) {
    data$pred <- as.numeric(as.character(data$pred))
    data$true <- as.numeric(as.character(data$true))
  }
  
  if(fun == "qwk"){
    bootstrap <- boot(data, qwk_wrapper, R = 1000)
    results <- boot.ci(boot.out = bootstrap, type = c("norm", "basic", "perc", "bca"))
  }
  if(fun == "acc_range"){
    bootstrap <- boot(data, acc_range_wrapper, R = 1000, points = points)
    results <- boot.ci(boot.out = bootstrap, type = c("norm", "basic", "perc", "bca"))
  }
  if(fun == "acc"){
    bootstrap <- boot(data, acc_wrapper, R = 1000)
    results <- boot.ci(boot.out = bootstrap, type = c("norm", "basic", "perc", "bca"))
  }
  if(fun == "sens"){
    bootstrap <- boot(data, sens_wrapper, R = 1000)
    results <- boot.ci(boot.out = bootstrap, type = c("norm", "basic", "perc", "bca"))
  }
  if(fun == "spec"){
    bootstrap <- boot(data, spec_wrapper, R = 1000)
    results <- boot.ci(boot.out = bootstrap, type = c("norm", "basic", "perc", "bca"))
  }
  if(fun == "rmse"){
    bootstrap <- boot(data, rmse_wrapper, R = 1000)
    results <- boot.ci(boot.out = bootstrap, type = c("norm", "basic", "perc", "bca"))
  }
  if(fun == "auc"){
    bootstrap <- boot(data, auc_wrapper, R = 1000)
    results <- boot.ci(boot.out = bootstrap, type = c("norm", "basic", "perc", "bca"))
  }
  if(fun == "brier"){
    bootstrap <- boot(data, brier_wrapper, R = 1000)
    results <- boot.ci(boot.out = bootstrap, type = c("norm", "basic", "perc", "bca"))
  }
  if(fun == "rps"){
    bootstrap <- boot(data, rps_wrapper, R = 1000, name_pred=name_pred)
    results <- boot.ci(boot.out = bootstrap, type = c("norm", "basic", "perc", "bca"))
  }
  return(c("Estimate" = results$t0, "LowerCI" = results$bca[4], "UpperCI" = results$bca[5]))
}

# results_boot(dat, "mrs_90d_part1", "mrs_90d_true", "qwk")
# results_boot(dat, "mrs_90d_bin_part1", "mrs_90d_bin_true", "sens")
# results_boot(dat, "mrs_90d_bin_part1", "mrs_90d_bin_true", "spec")
# results_boot(dat, "mrs_90d_bin_part1", "mrs_90d_bin_true", "acc", points = 0)
# results_boot(dat, "mrs_90d_part1", "mrs_90d_true", "acc", points = 1)
