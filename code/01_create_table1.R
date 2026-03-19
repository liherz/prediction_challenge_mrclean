# ------------------------------------------------------------------------------
# Dependencies
# ------------------------------------------------------------------------------

library(Hmisc)
library(tableone)
library(openxlsx)

source("code/helper/read_data_prediction_challenge.R")

# ------------------------------------------------------------------------------
# Read data
# ------------------------------------------------------------------------------

dat <- read_data_all()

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

dat <- dat[,c(vars)]
dat <- unique(dat)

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


# ------------------------------------------------------------------------------
# Create table
# ------------------------------------------------------------------------------

tab1 <- CreateTableOne(vars = vars[vars != "iat"],
                       strata = "iat",
                       data = dat,
                       factorVars = cat_vars,
                       test = F)

# Save
tab1_df <- print(tab1, noSpaces = TRUE, showAllLevels = F, quote = F, varLabels = T)
tab1_df2 <- cbind(Variable = rownames(tab1_df), tab1_df)
write.xlsx(tab1_df2, file = "data/table1.xlsx", rowNames = FALSE, quote = FALSE)

