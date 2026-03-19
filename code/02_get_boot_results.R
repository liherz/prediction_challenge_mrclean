# ------------------------------------------------------------------------------
# Dependencies
# ------------------------------------------------------------------------------

library(dplyr)
library(tidyr)

source("code/helper/read_data_prediction_challenge.R")
source("code/helper/results_bootCI.R")


# ------------------------------------------------------------------------------
# Read data
# ------------------------------------------------------------------------------

dat <- read_data_all()


# ------------------------------------------------------------------------------
# Get performance
# ------------------------------------------------------------------------------

n_raters <- length(unique(dat$rater))
res_raters <- data.frame()


# -------------------------------------
# Per rater
# -------------------------------------

# Get performance for each rater
for (i in 1:n_raters) {
  print(i)
  
  datr <- dat[dat$rater == paste0("rater", i), ]
  
  res_mrs_bin <- data.frame(rbind(results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part1", "acc"),
                                  results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part1", "sens"),
                                  results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part1", "spec"),
                                  results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part2", "acc"),
                                  results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part2", "sens"),
                                  results_boot(datr, "mrs_90d_bin_true", "mrs_90d_bin_part2", "spec")),
                            Part = rep(c("Neuro.", "Neuro. + MR PRED."), each = 3),
                            Outcome = "mRS 90d binary",
                            Metric = rep(c("Accuracy", "Sensitivity", "Specificity"), 2),
                            Rater = paste0("Rater ", i))
  
  res_mrs_ord <- data.frame(rbind(results_boot(datr, "mrs_90d_true", "mrs_90d_part1", "acc_range", points = 1),
                                  results_boot(datr, "mrs_90d_true", "mrs_90d_part1", "qwk"),
                                  results_boot(datr, "mrs_90d_true", "mrs_90d_part2", "acc_range", points = 1),
                                  results_boot(datr, "mrs_90d_true", "mrs_90d_part2", "qwk")),
                            Part = rep(c("Neuro.", "Neuro. + MR PRED."), each = 2),
                            Outcome = "mRS 90d",
                            Metric = rep(c("Accuracy (+/-1)", "QWK"), 2),
                            Rater = paste0("Rater ", i))

  res_raters <- rbind(res_raters, res_mrs_bin, res_mrs_ord, res_nihss)
}


# -------------------------------------
# Overall
# -------------------------------------

res_mrs_bin <- data.frame(rbind(results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part1", "acc"),
                                results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part1", "sens"),
                                results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part1", "spec"),
                                results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part2", "acc"),
                                results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part2", "sens"),
                                results_boot(dat, "mrs_90d_bin_true", "mrs_90d_bin_part2", "spec")),
                          Part = rep(c("Neuro.", "Neuro. + MR PRED."), each = 3),
                          Outcome = "mRS 90d binary",
                          Metric = rep(c("Accuracy", "Sensitivity", "Specificity"), 2),
                          Rater = "All")

res_mrs_ord <- data.frame(rbind(results_boot(dat, "mrs_90d_true", "mrs_90d_part1", "acc_range", points = 1),
                                results_boot(dat, "mrs_90d_true", "mrs_90d_part1", "qwk"),
                                results_boot(dat, "mrs_90d_true", "mrs_90d_part2", "acc_range", points = 1),
                                results_boot(dat, "mrs_90d_true", "mrs_90d_part2", "qwk")),
                          Part = rep(c("Neuro.", "Neuro. + MR PRED."), each = 2),
                          Outcome = "mRS 90d",
                          Metric = rep(c("Accuracy (+/-1)", "QWK"), 2),
                          Rater = "All")

res_all <- rbind(res_raters, res_mrs_bin, res_mrs_ord)
res_all <- data.frame(res_all)

write.xlsx(res_all, file = "data/performance_results.xlsx")
