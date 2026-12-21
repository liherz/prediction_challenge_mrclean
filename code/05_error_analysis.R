# ------------------------------------------------------------------------------
# Dependencies
# ------------------------------------------------------------------------------

library(dplyr)
library(tableone)
library(ggplot2)
library(Hmisc)
library(lme4)
library(irr)
library(ggpubr)

library(tidyr)
library(forcats)

source("code/utils/nested_bootstrapping.R")

# ------------------------------------------------------------------------------
# Read data
# ------------------------------------------------------------------------------

dat <- readRDS("output/data_prediction_challenge.rds")
dat$p_id <- dat$id_mrclean

dat$mrs_bin_diff_part1 <- ifelse(dat$mrs_90d_diff_part1 %in% seq(-6,-2,1), -1,
                                 ifelse(dat$mrs_90d_diff_part1 %in% c(-1,0,1), 0,
                                        1))
dat$mrs_bin_diff_part2 <- ifelse(dat$mrs_90d_diff_part2 %in% seq(-6,-2,1), -1,
                                 ifelse(dat$mrs_90d_diff_part2 %in% c(-1,0,1), 0,
                                        1))


# ------------------------------------------------------------------------------
# Within/Between rater agreement
# ------------------------------------------------------------------------------

# ------------------------------
# Ordinal mRS
# ------------------------------

# Within rater agreement (Quadratic weighted Kappa):
kappa_by_rater <- dat %>%
  group_by(rater) %>%
  summarise(qwk = kappa2(
    data.frame(mrs_90d_part1, mrs_90d_part2),
    weight = "squared")$value)

kappa_by_rater
# rater    qwk
# rater1 0.705
# rater2 0.695
# rater3 0.665
# rater4 0.599
# rater5 0.621
# rater6 0.492


# between rater agreement (fleiss kappa):
dat_irr <- reshape2::dcast(dat, 
                           id_mrclean ~ rater, 
                           value.var = "mrs_90d_part1")[,-1]
kappam.fleiss(dat_irr)
# 0.108

dat_irr <- reshape2::dcast(dat, 
                           id_mrclean ~ rater, 
                           value.var = "mrs_90d_part2")[,-1]
kappam.fleiss(dat_irr)
# 0.11


# ------------------------------
# Binary mRS
# ------------------------------

# Within rater agreement (Cohen's Kappa)
kappa_by_rater <- dat %>%
  group_by(rater) %>%
  summarise(qwk = kappa2(
    data.frame(mrs_90d_bin_part1, mrs_90d_bin_part2),
    weight = "unweighted")$value)

kappa_by_rater
# rater    qwk
# rater1 0.552
# rater2 0.583
# rater3 0.385
# rater4 0.592
# rater5 0.426
# rater6 0.479


# between rater agreement (fleiss kappa):
dat_irr <- reshape2::dcast(dat, 
                           id_mrclean ~ rater, 
                           value.var = "mrs_90d_bin_part1")[,-1]
kappam.fleiss(dat_irr)
# 0.246

dat_irr <- reshape2::dcast(dat, 
                           id_mrclean ~ rater, 
                           value.var = "mrs_90d_bin_part2")[,-1]
kappam.fleiss(dat_irr)
# 0.404



# ------------------------------------------------------------------------------
# Neurologists estimated imaging features
# ------------------------------------------------------------------------------

set.seed(304)

# ------------------------------
# Location
# ------------------------------

# Overall
dat <- dat %>%
  mutate(location_occlusion = recode(location_occlusion, 
                                     "ICA-T" = 1, 
                                     "M1" = 2, 
                                     "M2"   = 3),
         location_occlusion_part2 = recode(location_occlusion_part2, 
                                           "ICA-T" = 1, 
                                           "M1" = 2, 
                                           "M2" = 3))
results_boot(dat, "location_occlusion_part2", "location_occlusion", "acc")
# Estimate  LowerCI  UpperCI 
# 65.83333 57.08333 74.58333

# per rater
for(i in 1:6) {
  print(results_boot(dat[dat$rater == paste0("rater",i),], 
                     "location_occlusion_part2", "location_occlusion", 
                     "acc"))
}
# 55       40       70 
# Estimate  LowerCI  UpperCI 
# 92.5     85.0    100.0 
# Estimate  LowerCI  UpperCI 
# 50       35       65 
# Estimate  LowerCI  UpperCI 
# 50.0000  34.9375  65.0000 
# Estimate  LowerCI  UpperCI 
# 77.5     62.5     90.0 
# Estimate  LowerCI  UpperCI 
# 70.0     55.0     82.5 

tab <- table(dat$location_occlusion, dat$location_occlusion_part2)
round(prop.table(tab, 1)*100, digits = 2)

#     1     2     3
# 1 70.37 28.70  0.93
# 2 13.49 64.29 22.22
# 3 83.33  0.00 16.67


# ------------------------------
# ASPECTS
# ------------------------------

# Overall
dat_asp <- dat[!is.na(dat$aspect_part2),]
# -1 for each hyperdense sign in a specific area
results_boot(dat_asp, "aspect_part2", "aspect", fun="rmse")
# Estimate  LowerCI  UpperCI 
# 3.346140 3.077111 3.588201 
results_boot(dat_asp[dat_asp$rater!="rater5",], "aspect_part2", "aspect", fun="rmse")
# Estimate  LowerCI  UpperCI 
# 2.369191 2.142594 2.602926 

# Per rater
for(i in 1:6) {
  print(results_boot(dat_asp[dat_asp$rater == paste0("rater",i),], "aspect_part2", "aspect", fun="rmse"))
}
# Estimate  LowerCI  UpperCI 
# 1.877498 1.378405 2.382226 
# Estimate  LowerCI  UpperCI 
# 1.825742 1.240347 2.480695 
# Estimate  LowerCI  UpperCI 
# 3.577709 3.020761 4.065172 
# Estimate  LowerCI  UpperCI 
# 2.263846 1.665833 2.841654 
# Estimate  LowerCI  UpperCI 
# 6.242996 5.470375 6.942982 
# Estimate  LowerCI  UpperCI 
# 1.795828 1.294218 2.241651

# barplot(table(dat$aspect_part2 - dat$aspect),
#         xlab = "Pred - True", ylab = "Frequency",
#         col = c("grey40", "grey50", "grey55", "grey60", "grey65", "grey70", "grey75", "grey80", "grey85", "grey90",  
#                 "white", 
#                 "grey90", "grey85", "grey80", "grey75", "grey70"),
#         main = "Neuro.: ASPECTS")


# ------------------------------
# Collateral score
# ------------------------------

# Overall
# How often is collateral score correctly predicted
results_boot(dat, "collateralscore_part2", "collateralscore", "acc")
# Estimate  LowerCI  UpperCI 
# 44.58333 36.66667 52.50000 

# per rater
for(i in 1:6) {
  print(results_boot(dat[dat$rater == paste0("rater",i),],  "collateralscore_part2", "collateralscore", "acc"))
}
# Estimate  LowerCI  UpperCI 
# 42.5     27.5     57.5 
# Estimate  LowerCI  UpperCI 
# 52.5     37.5     67.5 
# Estimate  LowerCI  UpperCI 
# 32.5     20.0     47.5 
# Estimate  LowerCI  UpperCI 
# 50       35       65 
# Estimate  LowerCI  UpperCI 
# 42.5     27.5     57.5 
# Estimate  LowerCI  UpperCI 
# 47.5     32.5     62.5 

# barplot(table(as.numeric(as.character(dat$collateralscore_part2)) - as.numeric(as.character(dat$collateralscore))),
#         xlab = "Pred - True", ylab = "Frequency",
#         col = c("grey40", "grey85",  
#                 "white", 
#                 "grey85", "grey40"),
#         main = "Neuro.: Collateral score")


# ------------------------------------------------------------------------------
# Error tables: Table S2-S3
# ------------------------------------------------------------------------------

vars <- c("mrs_bin_diff_part1", "mrs_bin_diff_part2", 
          "iat", "ivt",
          "age", "sex", "nihss_bl", "premrs_bin", 
          "location_occlusion", "collateralscore", "aspect", "dur_onsetdoor_imp",
          "dur_onsetiat_imp", "dur_onsetivt_imp",
          "mh_stroke", "mh_afib", "mh_diabetes", "mh_hypertension", 
          "sbp_bl", "dbp_bl", "glucose_bl_imp", 
          "creatinine_bl_imp", "inr_bl_imp")
cat_vars <- c("iat", "ivt", "sex", "premrs_bin", "mh_stroke", "mh_afib", 
              "mh_diabetes", "mh_hypertension", "location_occlusion", "collateralscore")

dat <- dat[,c(vars)]

label(dat$iat) = "IAT"
label(dat$ivt) = "IVT"
label(dat$age) = "Age"
label(dat$sex) = "Sex"
label(dat$nihss_bl) = "NIHSS on adm."
label(dat$premrs_bin) = "Pre-stroke mRS"
label(dat$location_occlusion) = "Location occlusion"
label(dat$collateralscore) = "Collat. score"
label(dat$aspect) = "ASPECTS"
label(dat$dur_onsetdoor_imp) = "Time onset door (min)"
label(dat$dur_onsetiat_imp) = "Time onset IAT (min)"
label(dat$dur_onsetivt_imp) = "Time onset IVT (min)"
label(dat$mh_stroke) = "Previous stroke"
label(dat$mh_afib) = "Atr. fibrillation"
label(dat$mh_diabetes) = "Diabetes"
label(dat$mh_hypertension) = "Hypertension"
label(dat$sbp_bl) = "Syst. BP"
label(dat$dbp_bl) = "Diast. BP"
label(dat$glucose_bl_imp) = "Glucose"
label(dat$creatinine_bl_imp) = "Creatinine"
label(dat$inr_bl_imp) = "INR"

# mRS part 1
tab <- CreateTableOne(vars = vars[!vars %in% c("mrs_bin_diff_part1", "mrs_bin_diff_part2",
                                                "nihss_bin_diff_part1", "nihss_bin_diff_part2")],
                       strata = "mrs_bin_diff_part1",
                       data = dat,
                       factorVars = cat_vars,
                       test = F)
tab_df <- print(tab, noSpaces = TRUE, showAllLevels = F, quote = F, varLabels = T)
tab_df <- cbind(Variable = rownames(tab_df), tab_df)
write.xlsx(tab_df, file = "output/error_table_mrs_part1.xlsx", row.names = FALSE)


# mRS part 2
tab <- CreateTableOne(vars = vars[!vars %in% c("mrs_bin_diff_part1", "mrs_bin_diff_part2",
                                               "nihss_bin_diff_part1", "nihss_bin_diff_part2")],
                      strata = "mrs_bin_diff_part2",
                      data = dat,
                      factorVars = cat_vars,
                      test = F)
tab_df <- print(tab, noSpaces = TRUE, showAllLevels = F, quote = F, varLabels = T)
tab_df <- cbind(Variable = rownames(tab_df), tab_df)
write.xlsx(tab_df, file = "output/error_table_mrs_part2.xlsx", row.names = FALSE)



# ------------------------------------------------------------------------------
# Regression: Table 3
# ------------------------------------------------------------------------------

dat <- readRDS("output/data_prediction_challenge.rds")

#ensure correct format
dat$mrs_90d_diff_part1 <- as.numeric(as.character(dat$mrs_90d_diff_part1))
dat$mrs_90d_diff_part2 <- as.numeric(as.character(dat$mrs_90d_diff_part2))
dat$sbp_bl <- dat$sbp_bl/10
dat$dur_onsetdoor_imp <- dat$dur_onsetdoor_imp/60

format_ci <- function(est, ci) {
  paste0(round(est, 2), " [", round(ci[,1],2), ", ", round(ci[,2],2), "]")
}

# Run models and get CIs
# mod1 <- lmer(mrs_90d_diff_part1 ~ iat + ivt + age + sex + nihss_bl + 
#                mh_hypertension + mh_diabetes + sbp_bl + glucose_bl_imp + dur_onsetdoor_imp + (1|rater), 
#             data = dat)
mod1 <- lmer(mrs_90d_diff_part1 ~ iat + ivt + age + sex + nihss_bl + 
    mh_hypertension + mh_diabetes + sbp_bl + glucose_bl_imp + dur_onsetdoor_imp + 
    mrs_90d_true + (1 | rater) + (1 | case_id_part1), 
    data = dat)


# mod2 <- lmer(as.numeric(as.character(mrs_90d_diff_part2)) ~ iat + ivt + age + sex + nihss_bl + 
#                mh_hypertension + mh_diabetes + sbp_bl + glucose_bl_imp + dur_onsetdoor_imp + (1|rater), 
#              data = dat)
mod2 <- lmer(mrs_90d_diff_part2 ~ iat + ivt + age + sex + nihss_bl + 
               mh_hypertension + mh_diabetes + sbp_bl + glucose_bl_imp + dur_onsetdoor_imp + 
               mrs_90d_true + (1 | rater) + (1 | case_id_part2), 
             data = dat)

mod1_ci <- confint(mod1, parm = "beta_", method = "Wald")
mod2_ci <- confint(mod2, parm = "beta_", method = "Wald")

mod1_est <- fixef(mod1)
mod2_est <- fixef(mod2)


# Create Table and save
mod1_str <- format_ci(mod1_est, mod1_ci)
mod2_str <- format_ci(mod2_est, mod2_ci)

tab <- data.frame(Estimate = names(mod1_est),
                  Model1 = mod1_str,
                  Model2 = mod2_str,
                  row.names = NULL)
tab
write.xlsx(tab, file = "output/Error_regression_mrs.xlsx", row.names = FALSE)
