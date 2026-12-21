# ------------------------------------------------------------------------------
# Dependencies
# ------------------------------------------------------------------------------

library(dplyr)
library(tidyr)
library(ggplot2)
library(pROC)
library(openxlsx)
library(scoringRules)
library(Metrics)
library(DescTools)

source("code/utils/nested_bootstrapping.R")
source("code/utils/mrpredicts.R")

# ------------------------------------------------------------------------------
# MR PREDICTS + ONTRAM (Full Cohort Analysis: n = 404)
# ------------------------------------------------------------------------------

# Load the already existing processed multi-center cohort model data
dat_dl_mrclean <- readRDS("output/data_dl_mrclean.rds")

set.seed(304)

# Generate baseline MR PREDICTS metrics for full cohort
# If time onsetiat is missing -> take time_onset_to_door and add the delay (median time bewteen onset iat and door)
delay <- median(dat_dl_mrclean$dur_onsetiat - dat_dl_mrclean$dur_onsetdoor, na.rm = TRUE)
dat_dl_mrclean$groin_approx <- ifelse(!is.na(dat_dl_mrclean$dur_onsetiat),
                                      dat_dl_mrclean$dur_onsetiat, dat_dl_mrclean$dur_onsetdoor + delay)

res_mrpredCC <- calculate_mrpred(dat_dl_mrclean, "p_id", "aspects", "loc_cta_bl", "collat_score", "glucose_bl", "groin_approx",
                                 intercepts = "hermes")

dat_dl_mrclean <- merge(dat_dl_mrclean, res_mrpredCC, by.x = "p_id", by.y = "id")

# Evaluate MR PREDICTS on the full cohort
tab_mrpred_full <- data.frame(
  rbind(results_boot(dat_dl_mrclean, "y", "mrpred_pred", "qwk"),
        results_boot(dat_dl_mrclean, "y", "mrpred_pred", "acc_range", points = 1),
        results_boot(dat_dl_mrclean, "y_bin", "mrpred_pred_bin", "acc"),
        results_boot(dat_dl_mrclean, "y_bin", "mrpred_pred_bin", "bacc"),
        results_boot(dat_dl_mrclean, "y_bin", "mrpred_pred_bin", "sens"),
        results_boot(dat_dl_mrclean, "y_bin", "mrpred_pred_bin", "spec"),
        results_boot(dat_dl_mrclean, "y_bin", "mrpred_prob_fav", "auc"),
        results_boot(dat_dl_mrclean, "y_bin", "mrpred_prob_fav", "brier")), 
  Metric = c("QWK", "Accuracy (ordinal)", "Accuracy", "Balanced Accuracy", "Sensitivity", "Specificity", "AUC", "Brier"))

print("\n--- MR PREDICTS: Full Cohort Results ---\n")
print(tab_mrpred_full)

# Evaluate ONTRAM Deep Learning baseline performance on the full cohort
tab_ontram_full <- data.frame(
  rbind(results_boot(dat_dl_mrclean, "y", "pred_ordinal", "qwk"),
        results_boot(dat_dl_mrclean, "y", "pred_ordinal", "acc_range", points = 1),
        results_boot(dat_dl_mrclean, "y_bin", "pred_class_learned", "acc"),
        results_boot(dat_dl_mrclean, "y_bin", "pred_class_learned", "bacc"),
        results_boot(dat_dl_mrclean, "y_bin", "pred_class_learned", "sens"),
        results_boot(dat_dl_mrclean, "y_bin", "pred_class_learned", "spec"),
        results_boot(dat_dl_mrclean, "y_bin", "proba", "auc"),
        results_boot(dat_dl_mrclean, "y_bin", "proba", "brier")), 
  Metric = c("QWK", "Accuracy (ordinal)", "Accuracy", "Balanced Accuracy", "Sensitivity", "Specificity", "AUC", "Brier"))

print("\n--- ONTRAM: Full Cohort Results ---\n")
print(tab_ontram_full)


# ------------------------------------------------------------------------------
# MR PREDICTS + ONTRAM (Comparison Cohort Analysis: n = 40)
# ------------------------------------------------------------------------------

# Load the previously prepared comprehensive prediction challenge rds file
dat_comp <- readRDS("output/data_prediction_challenge.rds")
dat_comp$p_id <- dat_comp$id_mrclean

set.seed(304)

# --- Scenario A: Confirmed Imaging Features ---
res_mrpred_confirmed <- calculate_mrpred(
  dat = dat_comp, 
  id = "p_id",
  aspect_col = "aspect", 
  loc_col = "location_occlusion", 
  collat_col = "collateralscore", 
  glucose_col = "glucose_bl_imp", 
  groin_col = "dur_onsetiat_imp"
)

# Append tracking metrics safely without binding nested column conflicts
dat_comp_conf <- cbind(dat_comp, res_mrpred_confirmed)

tab_mrpred_conf <- data.frame(rbind(
  results_boot(dat_comp_conf, "mrs_90d_true", "mrpred_pred", "qwk"),
  results_boot(dat_comp_conf, "mrs_90d_true", "mrpred_pred", "acc_range", points = 1),
  results_boot(dat_comp_conf, "mrs_90d_bin_true", "mrpred_pred_bin", "acc"),
  results_boot(dat_comp_conf, "mrs_90d_bin_true", "mrpred_pred_bin", "bacc"),
  results_boot(dat_comp_conf, "mrs_90d_bin_true", "mrpred_pred_bin", "sens"),
  results_boot(dat_comp_conf, "mrs_90d_bin_true", "mrpred_pred_bin", "spec"),
  results_boot(dat_comp_conf, "mrs_90d_bin_true", "mrpred_prob_fav", "auc"),
  results_boot(dat_comp_conf, "mrs_90d_bin_true", "mrpred_prob_fav", "brier")), 
  Metric = c("QWK", "Accuracy (ordinal)", "Accuracy", "Balanced Accuracy", "Sensitivity", "Specificity", "AUC", "Brier"))


print("--- MR PREDICTS: Confirmed Imaging Results (n=40) ---")
print(tab_mrpred_conf)

# save results
saveRDS(dat_comp_conf, file = "output/data_prediction_challenge_plus_mrpred.rds")


# --- Scenario B: Neurologists' Estimated Imaging Features ---
# we have one NA in aspects entered as "?"
res_mrpred_estimated <- calculate_mrpred(
  dat = dat_comp[!is.na(dat_comp$aspect_part2),], 
  id = "p_id",
  aspect_col = "aspect_part2", 
  loc_col = "location_occlusion_part2", 
  collat_col = "collateralscore_part2", 
  glucose_col = "glucose_bl_imp", 
  groin_col = "dur_onsetiat_imp"
)

# Rename internal matching columns to avoid collision with Confirmed frame flags
colnames(res_mrpred_estimated) <- paste0(colnames(res_mrpred_estimated), "2")
dat_comp_est <- cbind(dat_comp[!is.na(dat_comp$aspect_part2),], res_mrpred_estimated)

tab_mrpred_est <- data.frame(rbind(
  results_boot(dat_comp_est, "mrs_90d_true", "mrpred_pred2", "qwk"),
  results_boot(dat_comp_est, "mrs_90d_true", "mrpred_pred2", "acc_range", points = 1),
  results_boot(dat_comp_est, "mrs_90d_bin_true", "mrpred_pred_bin2", "acc"),
  results_boot(dat_comp_est, "mrs_90d_bin_true", "mrpred_pred_bin2", "bacc"),
  results_boot(dat_comp_est, "mrs_90d_bin_true", "mrpred_pred_bin2", "sens"),
  results_boot(dat_comp_est, "mrs_90d_bin_true", "mrpred_pred_bin2", "spec"),
  results_boot(dat_comp_est, "mrs_90d_bin_true", "mrpred_prob_fav2", "auc"),
  results_boot(dat_comp_est, "mrs_90d_bin_true", "mrpred_prob_fav2", "brier")), 
  Metric = c("QWK", "Accuracy (ordinal)", "Accuracy", "Balanced Accuracy", "Sensitivity", "Specificity", "AUC", "Brier"))


print("--- MR PREDICTS: Estimated Imaging Results (n=40) ---")
print(tab_mrpred_est)


# --- Scenario C: ONTRAM Deep Learning Output Tracking ---
dat_dl <- readRDS("output/data_dl_model.rds")
dat_dl <- dat_dl[dat_dl$p_id %in% unique(dat_comp$p_id), ]

res_tab_cta <- data.frame(rbind(
  results_boot(dat_dl, "y", "pred_ordinal", "qwk"),
  results_boot(dat_dl, "y", "pred_ordinal", "acc_range", points = 1),
  results_boot(dat_dl, "y_bin", "pred_class_learned", "acc"),
  results_boot(dat_dl, "y_bin", "pred_class_learned", "bacc"),
  results_boot(dat_dl, "y_bin", "pred_class_learned", "sens"),
  results_boot(dat_dl, "y_bin", "pred_class_learned", "spec"),
  results_boot(dat_dl, "y_bin", "proba", "auc"),
  results_boot(dat_dl, "y_bin", "proba", "brier")), 
  Metric = c("QWK", "Accuracy (ordinal)", "Accuracy", "Balanced Accuracy", "Sensitivity", "Specificity", "AUC", "Brier"))

print("--- ONTRAM: Deep Learning Image Results (n=40) ---")
print(res_tab_cta)



# ------------------------------------------------------------------------------
# Save results in a table
# ------------------------------------------------------------------------------

# Add identifiers
tab_mrpred_full$Model <- "MR PREDICTS (Full Cohort, n=404)"
tab_ontram_full$Model  <- "ONTRAM (Full Cohort, n=404)"
tab_mrpred_conf$Model  <- "MR PREDICTS Confirmed (n=40)"
tab_mrpred_est$Model   <- "MR PREDICTS Estimated (n=40)"
res_tab_cta$Model      <- "ONTRAM DL Image (n=40)"

# Combine and Standardize Data
metric_order <- data.frame(
  Metric_Raw = c("QWK", "Accuracy (ordinal)", "AUC", "Brier", "Accuracy", "Balanced Accuracy", "Sensitivity", "Specificity"),
  Metric_Clean = c("QWK", "Accuracy ordinal", "AUC", "Brier", "Accuracy", "Balanced Accuracy", "Sensitivity", "Specificity"),
  Order = 1:8
)

combined_results <- rbind(
  tab_mrpred_full, 
  tab_ontram_full, 
  tab_mrpred_conf, 
  tab_mrpred_est, 
  res_tab_cta
)

# format
final_table <- combined_results %>%
  # Join with the ordering rules
  inner_join(metric_order, by = c("Metric" = "Metric_Raw")) %>%
  # Create the requested Estimate [CI] formatting (rounded to 2 decimal places)
  mutate(
    Formatted_Value = sprintf(
      "%.2f [%.2f, %.2f]", 
      as.numeric(Estimate), 
      as.numeric(LowerCI), 
      as.numeric(UpperCI)
    )
  ) %>%
  # Arrange metrics in the requested layout sequence
  arrange(Order) %>%
  # Select columns needed for reshaping
  dplyr::select(Metric_Clean, Model, Formatted_Value) %>%
  # Reshape: Models as columns, Metrics as rows
  pivot_wider(
    names_from = Model, 
    values_from = Formatted_Value
  ) %>%
  rename(Metric = Metric_Clean)

# Save
saveRDS(combined_results, file = "output/results_prediction_challenge_models.rds")
write.xlsx(final_table, file = "output/results_prediction_challenge_models_formatted.xlsx")

cat("\n Reformatted and saved results in output folder \n")
