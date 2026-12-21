# ------------------------------------------------------------------------------
# Dependencies
# ------------------------------------------------------------------------------

library(Hmisc)
library(tableone)
library(openxlsx)
library(dplyr)


# ------------------------------------------------------------------------------
# Read data
# ------------------------------------------------------------------------------

dat <- readRDS("output/data_prediction_challenge.rds")
dat_cc <- readRDS("output/data_dl_mrclean.rds")
dat_mrclean <- readRDS("output/data_mrclean.rds")

dat_mrclean <- dat_mrclean %>%
  mutate(mrs_90d_bin_true = mrs_90d_bin,
         mrs_90d_true = mrs_90d,
         nihss_24h_true = nihss_24h,
         premrs_bin = premrs_bin,
         location_occlusion = loc_cta_bl,
         collateralscore = collat_score,
         aspect = aspects,
         dur_onsetdoor_imp = dur_onsetdoor,
         dur_onsetiat_imp = dur_onsetiat,
         dur_onsetivt_imp = dur_onsetivt,
         glucose_bl_imp = glucose_bl,
         creatinine_bl_imp = creatinine_bl,
         inr_bl_imp = inr_bl)

dat_cc <- merge(dat_cc, dat_mrclean[, c("id", "dur_onsetivt", "creatinine_bl", "inr_bl", "dbp_bl", "mh_hypertension")], by.x = "p_id", by.y = "id", all.x = TRUE)

dat_cc <- dat_cc %>%
  mutate(mrs_90d_bin_true = y_bin,
         mrs_90d_true = y,
         nihss_24h_true = nihss_24h,
         premrs_bin = premrs_bin.x,
         location_occlusion = loc_cta_bl,
         collateralscore = collat_score,
         aspect = aspects,
         mh_hypertension = mh_hypertension.x,
         dur_onsetdoor_imp = dur_onsetdoor,
         dur_onsetiat_imp = dur_onsetiat,
         dur_onsetivt_imp = dur_onsetivt.x,
         glucose_bl_imp = glucose_bl,
         dbp_bl = dbp_bl.x,
         creatinine_bl_imp = creatinine_bl.x,
         inr_bl_imp = inr_bl.x)

vars <- c("mrs_90d_bin_true", "mrs_90d_true", "nihss_24h_true", 
          "iat", "ivt",
          "age", "sex", "nihss_bl", "premrs_bin", 
          "location_occlusion", "collateralscore", "aspect", "dur_onsetdoor_imp",
          "dur_onsetiat_imp", "dur_onsetivt_imp",
          "mh_stroke", "mh_afib", "mh_diabetes", "mh_hypertension", 
          "sbp_bl", "dbp_bl", "glucose_bl_imp", 
          "creatinine_bl_imp", "inr_bl_imp")

cat_vars <- c("mrs_90d_bin_true", "mrs_90d_true", "iat", "ivt", "sex", "premrs_bin", "mh_stroke", "mh_afib", 
              "mh_diabetes", "mh_hypertension", "location_occlusion", "collateralscore")

dat_mrclean <- dat_mrclean[,c(vars)]
dat_mrclean <- unique(dat_mrclean)

dat <- dat[,c(vars)]
dat <- unique(dat)

dat_cc <- dat_cc[, vars]
dat_cc <- unique(dat_cc)


# Labels
label(dat_mrclean$mrs_90d_bin_true) = "mRS 90d binary"
label(dat_mrclean$mrs_90d_true) = "mRS 90d"
label(dat_mrclean$nihss_24h_true) = "NIHSS 24h"
label(dat_mrclean$iat) = "IAT"
label(dat_mrclean$ivt) = "IVT"
label(dat_mrclean$age) = "Age"
label(dat_mrclean$sex) = "Sex"
label(dat_mrclean$nihss_bl) = "NIHSS on adm."
label(dat_mrclean$premrs_bin) = "Pre-stroke mRS"
label(dat_mrclean$location_occlusion) = "Location occlusion"
label(dat_mrclean$collateralscore) = "Collat. score"
label(dat_mrclean$aspect) = "ASPECT"
label(dat_mrclean$dur_onsetdoor_imp) = "Time onset door (min)"
label(dat_mrclean$dur_onsetiat_imp) = "Time onset IAT (min)"
label(dat_mrclean$dur_onsetivt_imp) = "Time onset IVT (min)"
label(dat_mrclean$mh_stroke) = "Previous stroke"
label(dat_mrclean$mh_afib) = "Atr. fibrillation"
label(dat_mrclean$mh_diabetes) = "Diabetes"
label(dat_mrclean$mh_hypertension) = "Hypertension"
label(dat_mrclean$sbp_bl) = "Syst. BP"
label(dat_mrclean$dbp_bl) = "Diast. BP"
label(dat_mrclean$glucose_bl_imp) = "Glucose"
label(dat_mrclean$creatinine_bl_imp) = "Creatinine"
label(dat_mrclean$inr_bl_imp) = "INR"



# Labels
label(dat$mrs_90d_bin_true) = "mRS 90d binary"
label(dat$mrs_90d_true) = "mRS 90d"
label(dat$nihss_24h_true) = "NIHSS 24h"
label(dat$iat) = "IAT"
label(dat$ivt) = "IVT"
label(dat$age) = "Age"
label(dat$sex) = "Sex"
label(dat$nihss_bl) = "NIHSS on adm."
label(dat$premrs_bin) = "Pre-stroke mRS"
label(dat$location_occlusion) = "Location occlusion"
label(dat$collateralscore) = "Collat. score"
label(dat$aspect) = "ASPECT"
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


label(dat_cc$mrs_90d_bin_true) = "mRS 90d binary"
label(dat_cc$mrs_90d_true) = "mRS 90d"
label(dat_cc$nihss_24h_true) = "NIHSS 24h"
label(dat_cc$iat) = "IAT"
label(dat_cc$ivt) = "IVT"
label(dat_cc$age) = "Age"
label(dat_cc$sex) = "Sex"
label(dat_cc$nihss_bl) = "NIHSS on adm."
label(dat_cc$premrs_bin) = "Pre-stroke mRS"
label(dat_cc$location_occlusion) = "Location occlusion"
label(dat_cc$collateralscore) = "Collat. score"
label(dat_cc$aspect) = "ASPECT"
label(dat_cc$dur_onsetdoor_imp) = "Time onset door (min)"
label(dat_cc$dur_onsetiat_imp) = "Time onset IAT (min)"
label(dat_cc$dur_onsetivt_imp) = "Time onset IVT (min)"
label(dat_cc$mh_stroke) = "Previous stroke"
label(dat_cc$mh_afib) = "Atr. fibrillation"
label(dat_cc$mh_diabetes) = "Diabetes"
label(dat_cc$mh_hypertension) = "Hypertension"
label(dat_cc$sbp_bl) = "Syst. BP"
label(dat_cc$dbp_bl) = "Diast. BP"
label(dat_cc$glucose_bl_imp) = "Glucose"
label(dat_cc$creatinine_bl_imp) = "Creatinine"
label(dat_cc$inr_bl_imp) = "INR"


# ------------------------------------------------------------------------------
# Create table
# ------------------------------------------------------------------------------

tab_all <- CreateTableOne(vars = vars,
                          data = dat_mrclean,
                          factorVars = cat_vars,
                          test = F)

tab_cc <- CreateTableOne(vars = vars,
                         data = dat_cc,
                         factorVars = cat_vars,
                         test = F)

tab1 <- CreateTableOne(vars = vars, #vars != "iat"],
                       #strata = "iat",
                       data = dat,
                       factorVars = cat_vars,
                       test = F)

# Save
tab0_df <- print(tab_all, noSpaces = TRUE, showAllLevels = F, quote = F, varLabels = T)
tab0_df2 <- cbind(Variable = rownames(tab0_df), tab0_df)
write.xlsx(tab0_df2, file = "output/tableOneALL.xlsx", rowNames = FALSE, quote = FALSE)

tab1_df <- print(tab1, noSpaces = TRUE, showAllLevels = F, quote = F, varLabels = T)
tab1_df2 <- cbind(Variable = rownames(tab1_df), tab1_df)
write.xlsx(tab1_df2, file = "output/tableOne.xlsx", rowNames = FALSE, quote = FALSE)

tab_cc_df <- print(tab_cc, noSpaces = TRUE, showAllLevels = F, quote = F, varLabels = T)
tab_cc_df2 <- cbind(Variable = rownames(tab_cc_df), tab_cc_df)
write.xlsx(tab_cc_df2, file = "output/tableOneCC.xlsx", rowNames = FALSE, quote = FALSE)

cat("\n Successfully created and saved Table 1.")

