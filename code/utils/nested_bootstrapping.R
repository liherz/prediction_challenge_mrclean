# ------------------------------------------------------------------------------
# nested_bootstrapping.R  (REVISED)
# Changes vs. original:
#   (1) metric dispatcher metric_value() shared by all functions (no duplication)
#   (2) new metrics: "bacc" (balanced accuracy), "mean_diff" (mean signed error)
#   (3) results_boot()  -> unchanged interface, now accepts n_boot
#   (4) NEW results_boot_diff(): PAIRED patient-level cluster bootstrap of the
#       difference metric(pred_a) - metric(pred_b) on the SAME resampled patients
# ------------------------------------------------------------------------------

library(boot)
library(Metrics)
library(pROC)
library(DescTools)
library(scoringRules)
library(verification)

# ------------------------------------------------------------------------------
# Core Metric Functions
# ------------------------------------------------------------------------------

acc_range <- function(pred, true, points) mean(abs(true - pred) <= points) * 100
acc       <- function(pred, true) mean(pred == true) * 100

sens <- function(pred, true, positive = 1) {
  cm <- table(factor(pred, levels = c(0, 1)), factor(true, levels = c(0, 1)))
  if ((cm["1", "1"] + cm["0", "1"]) == 0) return(NA)
  cm["1", "1"] / (cm["1", "1"] + cm["0", "1"]) * 100
}

spec <- function(pred, true, positive = 1) {
  cm <- table(factor(pred, levels = c(0, 1)), factor(true, levels = c(0, 1)))
  if ((cm["0", "0"] + cm["1", "0"]) == 0) return(NA)
  cm["0", "0"] / (cm["0", "0"] + cm["1", "0"]) * 100
}

# NEW: balanced accuracy = (sensitivity + specificity) / 2
bacc <- function(pred, true) (sens(pred, true) + spec(pred, true)) / 2

# NEW: mean signed error (pred - true); negative = optimism for mRS
mean_diff <- function(pred, true) mean(pred - true)

# Single dispatcher used by all bootstrap functions
metric_value <- function(fun, pred, true, points = 1) {
  switch(fun,
         "acc"       = acc(pred, true),
         "acc_range" = acc_range(pred, true, points),
         "sens"      = sens(pred, true),
         "spec"      = spec(pred, true),
         "bacc"      = bacc(pred, true),
         "mean_diff" = mean_diff(pred, true),
         "qwk"       = ScoreQuadraticWeightedKappa(pred, true),
         "rmse"      = rmse(true, pred),
         "auc"       = as.numeric(pROC::auc(pROC::roc(true, pred, levels = c(0, 1), quiet = TRUE))),
         "brier"     = BrierScore(true, pred),
         "rps"       = mean(rps(y = true, dat = pred)),
         stop("Unknown metric: ", fun))
}

get_pred <- function(data_subset, name_pred, fun) {
  if (fun == "rps") as.matrix(data_subset[, paste0(name_pred, 0:6)])
  else as.numeric(as.character(data_subset[[name_pred]]))
}

subset_pred <- function(pred, rows) if (is.matrix(pred)) pred[rows, , drop = FALSE] else pred[rows]

# ------------------------------------------------------------------------------
# Cluster bootstrap of a single metric (same behaviour as before)
# ------------------------------------------------------------------------------
results_boot <- function(data_subset, name_true, name_pred, fun, points = 1,
                         n_boot = 1000, id = "p_id") {
  true_val <- as.numeric(as.character(data_subset[[name_true]]))
  pred_val <- get_pred(data_subset, name_pred, fun)
  t0 <- metric_value(fun, pred_val, true_val, points)

  patient_indices <- split(seq_len(nrow(data_subset)), data_subset[[id]])
  ids <- names(patient_indices)

  boot_values <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    rows <- unlist(patient_indices[sample(ids, length(ids), replace = TRUE)], use.names = FALSE)
    boot_values[b] <- metric_value(fun, subset_pred(pred_val, rows), true_val[rows], points)
  }
  ci <- quantile(boot_values, probs = c(0.025, 0.975), na.rm = TRUE)
  c("Estimate" = t0, "LowerCI" = ci[[1]], "UpperCI" = ci[[2]])
}

# ------------------------------------------------------------------------------
# NEW: PAIRED cluster bootstrap of a difference  metric(A) - metric(B)
#  - both predictions must be columns of the SAME data frame (same rows/patients)
#  - in every resample, both metrics are computed on identical patients
#  - name_true_b allows a different reference column for B (normally identical)
# ------------------------------------------------------------------------------
results_boot_diff <- function(data_subset, name_true, name_pred_a, name_pred_b, fun,
                              points = 1, n_boot = 1000, id = "p_id",
                              name_true_b = name_true) {
  true_a <- as.numeric(as.character(data_subset[[name_true]]))
  true_b <- as.numeric(as.character(data_subset[[name_true_b]]))
  pred_a <- get_pred(data_subset, name_pred_a, fun)
  pred_b <- get_pred(data_subset, name_pred_b, fun)

  t_a <- metric_value(fun, pred_a, true_a, points)
  t_b <- metric_value(fun, pred_b, true_b, points)

  patient_indices <- split(seq_len(nrow(data_subset)), data_subset[[id]])
  ids <- names(patient_indices)

  d <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    rows <- unlist(patient_indices[sample(ids, length(ids), replace = TRUE)], use.names = FALSE)
    d[b] <- metric_value(fun, subset_pred(pred_a, rows), true_a[rows], points) -
            metric_value(fun, subset_pred(pred_b, rows), true_b[rows], points)
  }
  ci <- quantile(d, probs = c(0.025, 0.975), na.rm = TRUE)
  c("A" = t_a, "B" = t_b, "Difference" = t_a - t_b,
    "LowerCI" = ci[[1]], "UpperCI" = ci[[2]],
    "p_boot" = min(1, 2 * min(mean(d <= 0, na.rm = TRUE), mean(d >= 0, na.rm = TRUE))))
}
