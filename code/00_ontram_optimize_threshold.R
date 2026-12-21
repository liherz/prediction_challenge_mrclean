# ------------------------------------------------------------------------------
# Dependencies & Data Loading
# ------------------------------------------------------------------------------

library(dplyr)
library(ggplot2)
library(pROC)

# Adjust path variable if needed
dat <- read.csv("data/swinunetr_ontram/test_results_si_lsx_csb_cta.csv")

# ------------------------------------------------------------------------------
# Check distribution of probabilities
# ------------------------------------------------------------------------------

ggplot(dat, aes(x = proba, fill = as.factor(y_bin))) +
  geom_histogram(alpha = 0.5, position = "identity", bins = 30) +
  scale_fill_manual(values = c("skyblue", "red"), name = "Actual Class") +
  labs(title = "Probability Distribution by Class",
       x = "Predicted Probability",
       y = "Count") +
  theme_minimal()


# ------------------------------------------------------------------------------
# Optimization Function
# ------------------------------------------------------------------------------

# Initialize performance dataframe tracking both threshold types
fold_performance <- data.frame(fold = 0:4,
                               learned_cutoff = NA,
                               test_auc = NA,
                               # Metrics at default 0.50 cutoff
                               accuracy_default = NA,
                               sensitivity_default = NA,
                               specificity_default = NA,
                               # Metrics at optimized Youden cutoff
                               accuracy_learned = NA,
                               sensitivity_learned = NA,
                               specificity_learned = NA)
  
test_predictions_list <- list()

# Metrics  
calculate_metrics <- function(pred, actual) {
  
    cm <- table(factor(pred, levels = c(0, 1)), factor(actual, levels = c(0, 1)))
    TN <- cm[1, 1]
    FP <- cm[2, 1]
    FN <- cm[1, 2]
    TP <- cm[2, 2]
    
    list(acc = (TP + TN) / sum(cm),
         sens = if((TP + FN) == 0) 0 else TP / (TP + FN),
         spec = if((TN + FP) == 0) 0 else TN / (TN + FP))
}

  
for (f in 0:4) {
  
  # Load the fold mapping
  fold <- read.csv(paste0("data/swinunetr_ontram/tabular_data_fold", f, ".csv"))
    
  # Separate IDs into Optimization (Train+Val) vs. Evaluation (Test)
  optimize_ids <- fold$p_id[fold$split %in% c("train", "val")]
  test_ids <- fold$p_id[fold$split == "test"]
    
  # Filter prediction data
  dat_optimize <- dat[dat$p_id %in% optimize_ids, ]
  dat_test <- dat[dat$p_id %in% test_ids, ]
    
  # 1. cut-off
  roc_optimize <- roc(dat_optimize$y_bin, dat_optimize$proba, quiet = TRUE)
  best_thresh <- as.numeric(coords(roc_optimize, "best", ret = "threshold", best.method = "youden")[1]) #best.method = "closest.topleft")[1])
    
  fold_performance$learned_cutoff[fold_performance$fold == f] <- best_thresh
    
  # 2. evaluate on test 
  roc_test <- roc(dat_test$y_bin, dat_test$proba, quiet = TRUE)
  fold_performance$test_auc[fold_performance$fold == f] <- as.numeric(roc_test$auc)
    
  # Generate hard classifications for BOTH conditions
  dat_test$pred_class_default <- ifelse(dat_test$proba >= 0.50, 1, 0)
  dat_test$pred_class_learned <- ifelse(dat_test$proba >= best_thresh, 1, 0)
    
  # Calculate Before (Default) vs After (Learned) performance
  metrics_def <- calculate_metrics(dat_test$pred_class_default, dat_test$y_bin)
  metrics_opt <- calculate_metrics(dat_test$pred_class_learned, dat_test$y_bin)
    
  # Assign to tracking frame
  fold_performance$accuracy_default[fold_performance$fold == f] <- metrics_def$acc
  fold_performance$sensitivity_default[fold_performance$fold == f] <- metrics_def$sens
  fold_performance$specificity_default[fold_performance$fold == f] <- metrics_def$spec
    
  fold_performance$accuracy_learned[fold_performance$fold == f] <- metrics_opt$acc
  fold_performance$sensitivity_learned[fold_performance$fold == f] <- metrics_opt$sens
  fold_performance$specificity_learned[fold_performance$fold == f] <- metrics_opt$spec
    
  # Save key identifier columns and tracking variables
  dat_test$test_fold <- f
  test_predictions_list[[f + 1]] <- dat_test %>% 
    dplyr::select(p_id, pred_class_default, pred_class_learned, test_fold)
}

# Check performance
cat("\nPrediction performance before and after thresholding: \n")
print(fold_performance)
  
# Merge test predictions back onto original input dataset
all_test_predictions <- bind_rows(test_predictions_list)
dat_new <- dat %>%
  left_join(all_test_predictions, by = "p_id")

# Save output
saveRDS(dat_new, file = ("output/data_dl_model.rds"))
