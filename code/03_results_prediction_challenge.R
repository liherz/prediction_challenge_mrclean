# ------------------------------------------------------------------------------
# Dependencies
# ------------------------------------------------------------------------------

library(dplyr)
library(tidyr)
library(openxlsx)

source("code/utils/nested_bootstrapping.R")

dat <- readRDS("output/data_prediction_challenge.rds")
# bootrapping function expects p_id as id
dat$p_id <- dat$id_mrclean

# ------------------------------------------------------------------------------
# Data Setup
# ------------------------------------------------------------------------------

set.seed(3004)

res_raters <- data.frame()
raters_list <- unique(dat$rater)

# ------------------------------------------------------------------------------
# Per-Rater Performance Evaluation Loop
# ------------------------------------------------------------------------------

for (r in raters_list) {
  datr <- dat[dat$rater == r, ]
  
  # Evaluate binary outcomes for the individual rater
  res_mrs_bin <- data.frame(
    rbind(results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part1", "acc"),
          results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part1", "bacc"),
          results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part1", "sens"),
          results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part1", "spec"),
          results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part2", "acc"),
          results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part2", "bacc"),
          results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part2", "sens"),
          results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part2", "spec")),
    Part = rep(c("Neuro.", "Neuro. + MR PRED."), each = 4),
    Outcome = "mRS 90d binary",
    Metric = rep(c("Accuracy", "Balanced Accuracy", "Sensitivity", "Specificity"), 2),
    Rater = r)
  
  # Evaluate ordinal outcomes for the individual rater
  res_mrs_ord <- data.frame(
    rbind(
      results_boot(datr, "mrs_90d_true", "mrs_90d_part1", "acc_range", points = 1),
      results_boot(datr, "mrs_90d_true", "mrs_90d_part1", "qwk"),
      results_boot(datr, "mrs_90d_true", "mrs_90d_part2", "acc_range", points = 1),
      results_boot(datr, "mrs_90d_true", "mrs_90d_part2", "qwk")),
    Part = rep(c("Neuro.", "Neuro. + MR PRED."), each = 2),
    Outcome = "mRS 90d",
    Metric = rep(c("Accuracy (+/-1)", "QWK"), 2),
    Rater = r)
  
  # Combine individual rater metrics into master tracking frame
  res_raters <- rbind(res_raters, res_mrs_bin, res_mrs_ord)
}

cat("\n Successfully performed evaluation per rater \n")

# ------------------------------------------------------------------------------
# Overall Pooled Performance (Clustered Across All Raters)
# ------------------------------------------------------------------------------

# Evaluate binary outcomes across all raters using clustered patient rows
res_mrs_bin_all <- data.frame(
  rbind(results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part1", "acc"),
        results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part1", "bacc"),
        results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part1", "sens"),
        results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part1", "spec"),
        results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part2", "acc"),
        results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part2", "bacc"),
        results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part2", "sens"),
        results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part2", "spec")),
  Part = rep(c("Neuro.", "Neuro. + MR PRED."), each = 4),
  Outcome = "mRS 90d binary",
  Metric = rep(c("Accuracy", "Balanced Accuracy", "Sensitivity", "Specificity"), 2),
  Rater = "All")

# Evaluate ordinal outcomes across all raters using clustered patient rows
res_mrs_ord_all <- data.frame(
  rbind(results_boot(dat, "mrs_90d_true", "mrs_90d_part1", "acc_range", points = 1),
        results_boot(dat, "mrs_90d_true", "mrs_90d_part1", "qwk"),
        results_boot(dat, "mrs_90d_true", "mrs_90d_part2", "acc_range", points = 1),
        results_boot(dat, "mrs_90d_true", "mrs_90d_part2", "qwk")),
  Part = rep(c("Neuro.", "Neuro. + MR PRED."), each = 2),
  Outcome = "mRS 90d",
  Metric = rep(c("Accuracy (+/-1)", "QWK"), 2),
  Rater = "All")

cat("\n Successfully performed overall rater analysis \n")

# ------------------------------------------------------------------------------
# Reshape & Format
# ------------------------------------------------------------------------------

# Combine all stacked raw results
res_raw <- rbind(res_raters, res_mrs_bin_all, res_mrs_ord_all)
res_raw$Rater <- factor(res_raw$Rater, 
                        levels = c("rater1", "rater2", "rater3", "rater4", "rater5", "rater6", "All"),
                        labels = c("Rater 1", "Rater 2", "Rater 3", "Rater 4", "Rater 5", "Rater 6", "All"))


# Create the publication-ready data frame
res_formatted <- res_raw %>%
  # Handle string formatting with exactly 2 decimal places
  mutate(
    est_fmt = sprintf("%.2f", Estimate),
    low_fmt = sprintf("%.2f", LowerCI),
    upp_fmt = sprintf("%.2f", UpperCI),
    # Combine everything into: Estimate [Lower, Upper]
    pub_string = paste0(est_fmt, " [", low_fmt, ", ", upp_fmt, "]")
  ) %>%
  # Drop raw numeric values and intermediate string parts
  dplyr::select(Rater, Outcome, Metric, Part, pub_string) %>%
  # Pivot columns out so "Neuro." and "Neuro. + MR PRED." sit side by side
  pivot_wider(
    names_from = Part, 
    values_from = pub_string
  )


# ------------------------------------------------------------------------------
# Export Results
# ------------------------------------------------------------------------------

saveRDS(res_raw, file = "output/results_prediction_challenge.rds")
write.xlsx(res_formatted, file = "output/results_prediction_challenge_formatted.xlsx")

cat("\n Reformatted and saved results in output folder \n")
