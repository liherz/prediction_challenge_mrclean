# ------------------------------------------------------------------------------
# 08_revision_analyses.R   (NEW)
# Additional analyses requested in the revision. Run after 00-07.
#   Section 1  Paired bootstrap differences            -> R3 Claim 1 (inference), Table S6
#   Section 2  No-information baselines + bal. accuracy -> R3 Claim 1 (metrics), Table 2
#   Section 3  Calibration + Brier explanation          -> R3 Claim 1 (metrics), Figure S5
#   Section 4  Rater-level signed errors, w/o rater 5   -> R3 optional, Table S7
#   Section 5  Integration of model outputs (WoA)       -> supports "limited adoption"
#   Section 6  Imaging covariates / feature-error link  -> R3 Claim 4, Table S2
#   Section 7  Table S5 regenerated (DL at 0.5)         -> R1.4, fixes Table S5
#   Section 8  Consistency checks                       -> R3 internal consistency
# NOTE: written without access to the data - run section by section and check.
# ------------------------------------------------------------------------------

library(dplyr)
library(tidyr)
library(ggplot2)
library(lme4)
library(openxlsx)

source("code/utils/nested_bootstrapping.R")   # revised version
source("code/utils/mrpredicts.R")             # calculate_mrpred() moved here

num <- function(x) as.numeric(as.character(x))
fmt <- function(e, l, u, d = 2) sprintf(paste0("%.", d, "f [%.", d, "f, %.", d, "f]"), e, l, u)
fb  <- function(x, d = 2) fmt(x[[1]], x[[2]], x[[3]], d)   # format a results_boot() output
set.seed(2026)

# ------------------------------------------------------------------------------
# 0. Data: reader study (240 rows = 6 raters x 40 patients) + both MR PREDICTS
#    versions + DL predictions in ONE data frame -> enables paired comparisons
# ------------------------------------------------------------------------------

dat <- readRDS("output/data_prediction_challenge.rds")
# remove the one prediction with missing aspect
dat <- dat[!is.na(dat$aspect_part2),]
dat$p_id <- dat$id_mrclean

conf <- calculate_mrpred(dat, "p_id", "aspect", "location_occlusion", "collateralscore",
                         "glucose_bl_imp", "dur_onsetiat_imp")
est  <- calculate_mrpred(dat, "p_id", "aspect_part2", "location_occlusion_part2",
                         "collateralscore_part2", "glucose_bl_imp", "dur_onsetiat_imp")
names(conf) <- paste0(names(conf), "_conf")
names(est)  <- paste0(names(est), "_est")
dat <- cbind(dat, conf[, -1], est[, -1])

dat <- dat %>% mutate(
  y_ord   = num(mrs_90d_true),
  y_bin   = num(mrs_90d_bin_true),            # 1 = favourable (mRS 0-2)
  neuro1  = num(mrs_90d_part1),
  neuro2  = num(mrs_90d_part2),
  neuro1_bin = num(mrs_90d_bin_part1),
  neuro2_bin = num(mrs_90d_bin_part2))

dl <- readRDS("output/data_dl_model.rds") %>%
  dplyr::select(p_id, y_dl = y, y_bin_dl = y_bin, pred_ordinal, proba,
                pred_class_learned, pred_class_default)
dat38 <- merge(dat, dl, by = "p_id")          # 38 patients x 6 raters

# sanity checks (outcome coding identical in both sources)
stopifnot(all(dat38$y_dl == dat38$y_ord), all(dat38$y_bin_dl == dat38$y_bin))
cat("Patients with DL prediction:", length(unique(dat38$p_id)), "\n")   # expect 38

# Model predictions are repeated for each rater row. This does not change the
# model's metrics (QWK and accuracy are invariant to replicating every patient
# 6 times) and makes model and rater predictions directly pairable.


# ------------------------------------------------------------------------------
# 1. PAIRED BOOTSTRAP DIFFERENCES  (Reviewer 3, Claim 1 - inference)  -> Table S6
# ------------------------------------------------------------------------------

contrasts <- list(
  # ordinal + binary column names for A and B, data set, label
  list(d = dat,   a = "mrpred_pred_conf", b = "neuro1", ab = "mrpred_pred_bin_conf", bb = "neuro1_bin",
       lab = "MR PREDICTS (confirmed features) vs. unaided neurologists"),
  list(d = dat,   a = "neuro2",           b = "neuro1", ab = "neuro2_bin",           bb = "neuro1_bin",
       lab = "Assisted vs. unaided neurologists"),
  list(d = dat,   a = "mrpred_pred_est",  b = "neuro2", ab = "mrpred_pred_bin_est",  bb = "neuro2_bin",
       lab = "MR PREDICTS (rater features) vs. assisted neurologists  [integration loss]"),
  list(d = dat,   a = "mrpred_pred_est",  b = "mrpred_pred_conf", ab = "mrpred_pred_bin_est", bb = "mrpred_pred_bin_conf",
       lab = "MR PREDICTS rater vs. confirmed features  [feature-extraction loss]"),
  list(d = dat38, a = "pred_ordinal",     b = "neuro1", ab = "pred_class_learned",   bb = "neuro1_bin",
       lab = "DL model vs. unaided neurologists (n=38)"),
  list(d = dat38, a = "pred_ordinal",     b = "mrpred_pred_conf", ab = "pred_class_learned", bb = "mrpred_pred_bin_conf",
       lab = "DL model vs. MR PREDICTS (n=38; descriptive only)")
)

tab_diff <- bind_rows(lapply(contrasts, function(cn) {
  r <- rbind(
    QWK              = results_boot_diff(cn$d, "y_ord", cn$a,  cn$b,  "qwk"),
    `Accuracy (+/-1)`= results_boot_diff(cn$d, "y_ord", cn$a,  cn$b,  "acc_range", points = 1),
    `Balanced acc.`  = results_boot_diff(cn$d, "y_bin", cn$ab, cn$bb, "bacc"))
  data.frame(Contrast = cn$lab, Metric = rownames(r), r, row.names = NULL)
}))

tab_diff$Formatted <- ifelse(tab_diff$Metric == "QWK",
  fmt(tab_diff$Difference, tab_diff$LowerCI, tab_diff$UpperCI, 2),
  fmt(tab_diff$Difference, tab_diff$LowerCI, tab_diff$UpperCI, 1))
print(tab_diff[, c("Contrast", "Metric", "A", "B", "Formatted", "p_boot")])
write.xlsx(tab_diff, "output/paired_differences.xlsx")


# ------------------------------------------------------------------------------
# 2. NO-INFORMATION BASELINES + BALANCED ACCURACY  (R3 Claim 1 - metrics)
# ------------------------------------------------------------------------------

baseline_table <- function(y_ord, y_bin, cohort) {
  maj    <- as.numeric(names(which.max(table(y_bin))))
  acc1_k <- sapply(0:6, function(k) mean(abs(y_ord - k) <= 1) * 100)
  p      <- mean(y_bin)
  data.frame(Cohort = cohort, n = length(y_ord),
             Acc_binary_majority = mean(y_bin == maj) * 100,
             BalAcc_constant = 50,
             Best_constant_mRS = which.max(acc1_k) - 1,
             Acc_pm1_best_constant = max(acc1_k),
             QWK_constant = 0,                       # kappa of a constant rater = 0
             Brier_prevalence = mean((p - y_bin)^2))
}

pat40 <- dat[!duplicated(dat$p_id), ]
dat_cc <- readRDS("output/data_dl_mrclean.rds")               # n = 404 (y, y_bin)
tab_baseline <- rbind(baseline_table(pat40$y_ord, pat40$y_bin, "Comparison subset"),
                      baseline_table(dat_cc$y, dat_cc$y_bin, "Complete cases"))
print(tab_baseline)
# expected from Table 1: subset 75.0 / 60.0 (mRS 3) / 0.1875; complete 73.8 / 61.6 (mRS 3) / 0.194

# Balanced accuracy for every prediction source (new row in Table 2)
tab_bacc <- rbind(
  `Neuro. unaided`          = results_boot(dat,   "y_bin", "neuro1_bin",           "bacc"),
  `Neuro. assisted`         = results_boot(dat,   "y_bin", "neuro2_bin",           "bacc"),
  `MR PRED confirmed (n=40)`= results_boot(dat,   "y_bin", "mrpred_pred_bin_conf", "bacc"),
  `MR PRED estimated (n=40)`= results_boot(dat,   "y_bin", "mrpred_pred_bin_est",  "bacc"),
  `DL (n=38)`               = results_boot(dat38, "y_bin", "pred_class_learned",   "bacc"))
print(round(tab_bacc, 1))
# complete cohort: add the same line to 04_results_mrpred_dl_model.R (see patch notes)


# ------------------------------------------------------------------------------
# 3. CALIBRATION (n=404) + BRIER EXPLANATION  (R3 Claim 1 - metrics) -> Figure S5
# ------------------------------------------------------------------------------

cal_stats <- function(y, p) {
  lp <- qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))
  c(mean_predicted = mean(p), observed = mean(y),
    cal_intercept = unname(coef(glm(y ~ offset(lp), family = binomial))[1]),  # ideal 0
    cal_slope     = unname(coef(glm(y ~ lp, family = binomial))[2]),          # ideal 1
    brier = mean((p - y)^2), brier_prevalence = mean((mean(y) - y)^2))
}

# MR PREDICTS as currently computed in 04 (groin time = onset-to-door !) -> see patch notes
mrp_cc_current <- calculate_mrpred(dat_cc, "p_id", "aspects", "loc_cta_bl", "collat_score",
                                   "glucose_bl", "dur_onsetdoor")
# Sensitivity: plausible onset-to-groin time (observed if available, else door + median delay)
delay <- median(dat_cc$dur_onsetiat - dat_cc$dur_onsetdoor, na.rm = TRUE)
dat_cc$groin_approx <- ifelse(!is.na(dat_cc$dur_onsetiat), dat_cc$dur_onsetiat,
                              dat_cc$dur_onsetdoor + delay)
mrp_cc_groin <- calculate_mrpred(dat_cc, "p_id", "aspects", "loc_cta_bl", "collat_score",
                                 "glucose_bl", "groin_approx")
mrp_cc_reg   <- calculate_mrpred(dat_cc, "p_id", "aspects", "loc_cta_bl", "collat_score",
                                 "glucose_bl", "groin_approx", intercepts = "registry")

tab_cal <- rbind(
  `MR PREDICTS (current: door time, HERMES int.)` = cal_stats(dat_cc$y_bin, mrp_cc_current$mrpred_prob_fav),
  `MR PREDICTS (groin time, HERMES int.)`         = cal_stats(dat_cc$y_bin, mrp_cc_groin$mrpred_prob_fav),
  `MR PREDICTS (groin time, registry int.)`       = cal_stats(dat_cc$y_bin, mrp_cc_reg$mrpred_prob_fav),
  `DL model`                                      = cal_stats(dat_cc$y_bin, dat_cc$proba))
print(round(tab_cal, 3))
cat("Median onset-door -> onset-groin delay used:", delay, "min\n")

# Figure S5: calibration plot (deciles + loess)
cal_df <- bind_rows(
  data.frame(Model = "MR PREDICTS", p = mrp_cc_groin$mrpred_prob_fav, y = dat_cc$y_bin),  # use the version you report
  data.frame(Model = "DL model",    p = dat_cc$proba,                  y = dat_cc$y_bin))
cal_bins <- cal_df %>% group_by(Model) %>%
  mutate(bin = ntile(p, 10)) %>% group_by(Model, bin) %>%
  summarise(p_mean = mean(p), obs = mean(y), n = n(),
            lo = binom.test(sum(y), n())$conf.int[1], hi = binom.test(sum(y), n())$conf.int[2],
            .groups = "drop")

p_cal <- ggplot(cal_df, aes(p, y)) +
  geom_abline(linetype = "dashed", colour = "grey50") +
  geom_smooth(method = "loess", se = TRUE, colour = "black", linewidth = 0.8) +
  geom_pointrange(data = cal_bins, aes(p_mean, obs, ymin = lo, ymax = hi), inherit.aes = FALSE,
                  size = 0.3) +
  facet_wrap(~ Model) + coord_cartesian(xlim = c(0, 1), ylim = c(0, 1)) +
  labs(x = "Predicted probability of mRS 0-2", y = "Observed proportion of mRS 0-2") +
  theme_bw()
ggsave("figures/calibration.png", p_cal, width = 8, height = 4, dpi = 300)


# ------------------------------------------------------------------------------
# 4. RATER-LEVEL SIGNED ERRORS + EXCLUDING RATER 5  (R3 optional) -> Table S7
# ------------------------------------------------------------------------------

raters <- sort(unique(as.character(dat$rater)))
tab_rater <- bind_rows(lapply(raters, function(r) {
  d <- dat[dat$rater == r, ]
  data.frame(Rater = r,
    `mRS signed error unaided`  = fb(results_boot(d, "y_ord", "neuro1", "mean_diff")),
    `mRS signed error assisted` = fb(results_boot(d, "y_ord", "neuro2", "mean_diff")),
    `ASPECTS signed error`      = fb(results_boot(d, "aspect", "aspect_part2", "mean_diff")),
    `ASPECTS RMSE`              = fb(results_boot(d, "aspect", "aspect_part2", "rmse")),
    check.names = FALSE)
}))
print(tab_rater)
# -> if rater 5 ASPECTS signed error is about -6: systematic (e.g. inverted scoring
#    or "?" coded as 0, see patch for 01_prepare_data.R)
write.xlsx(tab_rater, "output/rater_signed_error.xlsx")


dat_wo5 <- dat[dat$rater != "rater5", ]
wo5 <- rbind(
  `ASPECTS RMSE (all)`              = results_boot(dat,     "aspect", "aspect_part2", "rmse"),
  `ASPECTS RMSE (without rater 5)`  = results_boot(dat_wo5, "aspect", "aspect_part2", "rmse"),
  `MR PRED est. QWK (all)`          = results_boot(dat,     "y_ord", "mrpred_pred_est", "qwk"),
  `MR PRED est. QWK (w/o rater 5)`  = results_boot(dat_wo5, "y_ord", "mrpred_pred_est", "qwk"),
  `Neuro unaided QWK (w/o rater 5)` = results_boot(dat_wo5, "y_ord", "neuro1", "qwk"),
  `Neuro assisted QWK (w/o rater 5)`= results_boot(dat_wo5, "y_ord", "neuro2", "qwk"))
print(round(wo5, 2))
# expected from Table S1: pooled RMSE without rater 5 approx. 2.4 (manuscript currently says 2.9)

# Estimate LowerCI UpperCI
# ASPECTS RMSE (all)                   3.35    3.08    3.61
# ASPECTS RMSE (without rater 5)       2.37    2.16    2.59
# MR PRED est. QWK (all)               0.51    0.31    0.67
# MR PRED est. QWK (w/o rater 5)       0.53    0.31    0.68
# Neuro unaided QWK (w/o rater 5)      0.27    0.09    0.43
# Neuro assisted QWK (w/o rater 5)     0.40    0.21    0.54
# Optimism model without rater 5 (same specification as Table S2; see Section 6)

f_bias <- function(outcome) as.formula(paste(outcome,
  "~ iat + ivt + age + sex + nihss_bl + mh_hypertension + mh_diabetes + sbp10 +",
  "glucose_bl_imp + door60 + mrs_90d_true + (1 | rater) + (1 | p_id)"))
dat <- dat %>% mutate(err1 = neuro1 - y_ord, err2 = neuro2 - y_ord,
                      sbp10 = sbp_bl / 10, door60 = dur_onsetdoor_imp / 60)
dat_wo5 <- dat[dat$rater != "rater5", ]
m_all <- lmer(f_bias("err1"), data = dat)
m_wo5 <- lmer(f_bias("err1"), data = dat_wo5)
cmp <- c("iatyes", "age", "nihss_bl")
print(cbind(all = fixef(m_all)[cmp], without_rater5 = fixef(m_wo5)[cmp]))
print(confint(m_wo5, parm = cmp, method = "Wald"))


# ------------------------------------------------------------------------------
# 5. INTEGRATION OF MODEL OUTPUTS: WEIGHT OF ADVICE  (supports "limited adoption")
#    model advice = MR PREDICTS prediction computed from the rater's OWN features
# ------------------------------------------------------------------------------

dat <- dat %>% mutate(
  advice = mrpred_pred_est,
  woa = ifelse(advice != neuro1, (neuro2 - neuro1) / (advice - neuro1), NA))
# WoA = 0: kept own judgment; 1: adopted model; 0-1: partial; <0: moved away

woa_summary <- dat %>% filter(!is.na(woa)) %>% summarise(
  n_cases_model_differed = n(),
  median_woa = median(woa),
  pct_kept_own = mean(woa == 0) * 100,
  pct_partial  = mean(woa > 0 & woa < 1) * 100,
  pct_adopted  = mean(woa == 1) * 100,
  pct_beyond   = mean(woa > 1) * 100,
  pct_away     = mean(woa < 0) * 100)

print(woa_summary)
cat("Assisted prediction identical to model prediction:", round(mean(dat$neuro2 == dat$advice) * 100, 1), "%\n")
# Assisted prediction identical to model prediction: 32.2 %

# Direction of residual deviation from the model (negative = more optimistic than model)
print(results_boot(dat, "advice", "neuro2", "mean_diff"))
# Estimate    LowerCI    UpperCI 
# -0.6108787 -0.8326534 -0.3781117

# Relative weights of own unaided judgment vs. model in the assisted prediction
m_woa <- lmer(neuro2 ~ neuro1 + advice + (1 | rater) + (1 | p_id), data = dat)
print(cbind(Estimate = fixef(m_woa), confint(m_woa, parm = "beta_", method = "Wald")))
# Estimate       2.5 %    97.5 %
#   (Intercept) 0.3560235 -0.05201855 0.7640656
# neuro1      0.4384129  0.33129041 0.5455353
# advice      0.3958594  0.30544493 0.4862739
# Per rater (heterogeneity of adoption)

print(dat %>% filter(!is.na(woa)) %>% group_by(rater) %>%
        summarise(median_woa = median(woa), pct_kept_own = mean(woa == 0) * 100))
# rater  median_woa pct_kept_own
# rater1      0.5           18.2
# rater2      0.417         30  
# rater3      0             38.7
# rater4      0.667         32  
# rater5      0.5           39.4
# rater6      0.5           36.4

# ------------------------------------------------------------------------------
# 6. IMAGING COVARIATES IN TABLE S2 + LINK FEATURE ERROR -> PREDICTION ERROR (R3 Claim 4)
# ------------------------------------------------------------------------------

dat <- dat %>% mutate(
  loc_icat = factor(location_occlusion == "ICA-T", labels = c("M1/M2", "ICA-T")),
  collat   = num(collateralscore),
  aspects_abs_err = abs(aspect_part2 - aspect),
  loc_wrong       = as.numeric(as.character(location_occlusion_part2) != as.character(location_occlusion)),
  collat_abs_err  = abs(num(collateralscore_part2) - num(collateralscore)))

f_img <- function(outcome) as.formula(paste(outcome,
  "~ iat + ivt + age + sex + nihss_bl + mh_hypertension + mh_diabetes + sbp10 +",
  "glucose_bl_imp + door60 + aspect + loc_icat + collat + mrs_90d_true + (1 | rater) + (1 | p_id)"))
m_img1 <- lmer(f_img("err1"), data = dat)
m_img2 <- lmer(f_img("err2"), data = dat)
tabS2_new <- data.frame(
  Term = names(fixef(m_img1)),
  Unaided  = fmt(fixef(m_img1), confint(m_img1, parm = "beta_", method = "Wald")[, 1],
                 confint(m_img1, parm = "beta_", method = "Wald")[, 2]),
  Assisted = fmt(fixef(m_img2), confint(m_img2, parm = "beta_", method = "Wald")[, 1],
                 confint(m_img2, parm = "beta_", method = "Wald")[, 2]))
print(tabS2_new)
write.xlsx(tabS2_new, "output/Error_regression_with_imaging.xlsx")
# NOTE: 40 patients and ~20 fixed effects -> check for singular fits (isSingular(m_img1));
#       report as exploratory or use mRS as numeric covariate to save 5 df.

# Does the rater's own feature-extraction error explain their assisted prediction error?
m_feat <- lmer(abs(err2) ~ aspects_abs_err + loc_wrong + collat_abs_err + mrs_90d_true +
                 (1 | rater) + (1 | p_id), data = dat)
print(cbind(Estimate = fixef(m_feat), confint(m_feat, parm = "beta_", method = "Wald")))
# Same for the model fed with these features
dat$mrp_est_abs_err <- abs(dat$mrpred_pred_est - dat$y_ord)
m_feat_model <- lmer(mrp_est_abs_err ~ aspects_abs_err + loc_wrong + collat_abs_err + mrs_90d_true +
                       (1 | rater) + (1 | p_id), data = dat)
print(cbind(Estimate = fixef(m_feat_model), confint(m_feat_model, parm = "beta_", method = "Wald")))
