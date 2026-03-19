# ------------------------------------------------------------------------------
# Dependencies
# ------------------------------------------------------------------------------

library(ggplot2)
library(tidyr)
library(openxlsx)
library(haven)
library(dplyr)

source("code/helper/read_data_prediction_challenge.R")
source("code/helper/results_bootCI.R")


read_ontram <- function(mod_name, head=T){
  
  if (head) {
    dat <- read.csv(paste0("data/swinunetr_ontram/test_results_head_", mod_name, ".csv")) %>%
      rename_with(~ paste0("C", .), .cols = c('iat','ivt','age','glucose_bl','premrs_bin','nihss_bl',
                                              'syst_bp_bl','diabetes','hypertension','current_smoking',
                                              'prev_ischemic_stroke','dur_oa'))
  } else {
    dat <- read.csv(paste0("data/swinunetr_ontram/test_results_", mod_name, ".csv")) %>%
      rename_with(~ paste0("C", .), .cols = c('iat','ivt','age','glucose_bl','premrs_bin','nihss_bl',
                                              'syst_bp_bl','diabetes','hypertension','current_smoking',
                                              'prev_ischemic_stroke','dur_oa'))
  }
}


# ------------------------------------------------------------------------------
# MR PREDICTS + ONTRAM (full cohort): n = 404
# ------------------------------------------------------------------------------

set.seed(304)

# -------------------------------------
# Read and align data for full cohort
# -------------------------------------

# MR CLEAN data
mrclean <- read_sav("data/104_project2018_10_26.sav")

mrclean <- mrclean %>% 
  # change names and values
  mutate(
    # ID
    id = as.numeric(followid),
    
    # Outcome: mRS at 90 days
    mrs_90d = ordered(mrs_d90d_c, levels = 6:0, labels = 0:6),
    # Outcome: mRS at 90 days binarized
    mrs_90d_bin = factor(mrs_90d <= 2, levels = c("TRUE", "FALSE"), labels = c("fav", "unfav")),
    # Outcome: NIHSS at 24 hours
    nihss_24h = as.numeric(nihsco_b24h),
    
    # Intra-arterial treatment
    iat = factor(i_iatrt, levels = c(0, 1), labels = c("no", "yes")),
    # Intravenous thrombolysis     
    ivt = factor(r_ivtrom, levels = c(0, 1), labels = c("no", "yes")),
    
    # Age, Sex
    age = as.numeric(age),
    sex = factor(r_gender, levels = c(0, 1), labels = c("female", "male")),
    
    # Baseline NIHSS, SBP, glucose
    nihss_bl = as.numeric(nihsco_abl_c),  
    sbp_bl = as.numeric(rrsyst_abl),
    glucose_bl = as.numeric(lgluc_abl),
    
    # Medical history: stroke, artirial fibtillation, diabetes mellitus, smoking
    mh_stroke = factor(b_pvstr, levels = c(0, 1), labels = c("no", "yes")),
    mh_afib = factor(b_pvaf, levels = c(0, 1), labels = c("no", "yes")),
    mh_diabetes = factor(b_pvdm, levels = c(0, 1), labels = c("no", "yes")),
    mh_smoking = factor(b_smoke, levels = c(0, 1), labels = c("no", "yes")),
    
    # Pre stroke mRS + binarizes version
    premrs = droplevels(factor(premrs, levels = 0:6)),
    premrs_bin = factor(as.ordered(premrs) <= 2, levels = c("TRUE", "FALSE"), labels = c("fav", "unfav")),
    
    # Time: Onset to door, onset to IAT -> many missings
    dur_onsetdoor = as.numeric(dur_oa),
    dur_onsetiat = as.numeric(dur_oia),
    
    # Treatment allocation     
    trt_alloc = factor(r_treall, levels = c(0, 1), labels = c("no", "yes")),
    
    # Imaging: ASPECTS, location, collateral score
    aspects = as.numeric(aspsu_ct_abl_c),
    loc_cta_bl = droplevels(factor(case_when(loc_cta_abl == 0 ~ "No occlusion present",
                                             loc_cta_abl == 1 ~ "ICA",
                                             loc_cta_abl == 2 ~ "ICA",
                                             loc_cta_abl == 3 ~ "M1",
                                             loc_cta_abl == 4 ~ "M2",
                                             loc_cta_abl == 5 ~ "A1",
                                             loc_cta_abl == 6 ~ "A2",
                                             TRUE ~ as.character(loc_cta_abl)))),
    collat_score = cgsc_cta_abl_c) %>%
  
  dplyr::select(id, mrs_90d, mrs_90d_bin, nihss_24h, iat, ivt, age, sex, nihss_bl, sbp_bl, 
         glucose_bl, mh_stroke, mh_afib, mh_diabetes, mh_smoking, premrs, 
         premrs_bin, dur_onsetdoor, dur_onsetiat, trt_alloc, aspects, loc_cta_bl, 
         collat_score)


# ONTRAM data
ontram_data <- read_ontram("si_lsx_csb_cta", head=F)

# Common clinical variables
vars <- c("iat", "age", "nihss_bl", "premrs", 
          "mh_diabetes", "sbp_bl", "ivt", "glucose_bl",
          "aspects", "loc_cta_bl", "collat_score", "dur_onsetdoor",
          "mh_smoking", "mh_stroke")

dat_om <- merge(ontram_data, mrclean, by.x = "p_id", by.y = "id")
dat_omCC <- dat_om[complete.cases(dat_om[, vars]), ] # 404


# -------------------------------------
# MR PREDICTS
# -------------------------------------

# Define MR PREDICTS
mrpred <- function(dat) {
  # Regression equation from Update Publication on MR PREDICTS, Venema2021, Stroke
  EVT <- ifelse(dat$iat == "yes", 1, 0)
  age <- dat$age
  NIHSS <- dat$nihss_bl
  premrs <- as.numeric(as.character(dat$premrs))
  diabetes <- ifelse(dat$mh_diabetes=="yes", 1, 0)
  BP <- dat$sbp_bl
  IVT <- ifelse(dat$ivt == "yes", 1, 0)
  glucose <- dat$glucose_bl * 18.02 # Umrechnung mmol/l in mg/dl
  ASPECTS <- dat$aspects
  location <- dat$loc_cta_bl
  collaterals <- as.numeric(as.character(dat$collat_score))
  onsettogroin <- dat$dur_onsetdoor
  
  # intercept <- c(-1.95789, -0.423007, 0.704584, 1.47090, 2.16359, 2.52240)
  intercept <- c(-1.35209, -0.0966187, 0.854397, 1.68040, 2.86330, 3.52439)
  mrs_prob <- matrix(NA, ncol = length(intercept), nrow = nrow(dat))
  for(i in 1:length(intercept)) {
    mrs_prob[, i] <- plogis(0.401368*EVT - 0.0118443*age - 1.92454e-05*pmax(age-46,0)^3 
                            + 4.98209e-05*pmax(age-67.5,0)^3 - 3.05755e-05*pmax(age-81,0)^3 
                            - 0.0737296*NIHSS - 0.427549*premrs - 0.458441*diabetes 
                            + 0.00124704** BP - 3.38789e-06*pmax(BP-115,0)^3 
                            + 6.45817e-06*pmax(BP-144,0)^3 - 3.07028e-06* pmax(BP-176,0)^3 
                            + 0.0947369*IVT - 0.00469116*glucose + 4.51697e-07*pmax(glucose- 94.5,0)^3 
                            - 7.22715e-07*pmax(glucose-121.8,0)^3 + 2.71018e-07*pmax(glucose-167.3,0)^3 
                            + 0.122167*ASPECTS + 0.501521*ifelse(location=="M1",1,0) 
                            + 0.883908*ifelse(location=="M2",1,0) + 0.258226*collaterals 
                            + (0.230021*EVT*collaterals) - 0.00213380*onsettogroin 
                            - (0.00116301*EVT*onsettogroin) + intercept[i])
  }
  cdf_mrs <- cbind(0, mrs_prob, 1)
  pdf_mrs <- t(apply(cdf_mrs, 1, diff))
  colnames(pdf_mrs) <- paste0("mrpred_prob", c(0:6))
  pred_mrs <- apply(pdf_mrs, 1, which.max) - 1
  results <- cbind(id_mrclean = dat$p_id, pdf_mrs,
                   mrpred_pred = pred_mrs, mrpred_pred_bin = ifelse(pred_mrs <= 2, 1, 0),
                   mrpred_prob_fav = apply(pdf_mrs[,1:3], 1, sum),
                   mrpred_prob_unfav = apply(pdf_mrs[,4:7], 1, sum))
  return(results)
}
res_mrpredCC <- mrpred(dat_omCC)
dat_omCC <- merge(dat_omCC, res_mrpredCC, 
                  by.x = "p_id",
                  by.y = "id_mrclean")

tab <- data.frame(rbind(results_boot(dat_omCC, "y", "mrpred_prob", "rps", to_numeric = F), 
                        results_boot(dat_omCC, "y", "mrpred_pred", "qwk", to_numeric = F),
                        results_boot(dat_omCC, "y", "mrpred_pred", "acc_range", points=1, to_numeric = T),
                        results_boot(dat_omCC, "y_bin", "mrpred_pred_bin", "acc"),
                        results_boot(dat_omCC, "y_bin", "mrpred_pred_bin", "sens"),
                        results_boot(dat_omCC, "y_bin", "mrpred_pred_bin", "spec"),
                        results_boot(dat_omCC, "y_bin", "mrpred_prob_fav", "auc"),
                        results_boot(dat_omCC, "y_bin", "mrpred_prob_fav", "brier")),
                  Metric = c("RPS","QWK", "Accuracy (ordinal)",
                             "Accuracy", "Sensitivity", "Specificity",
                             "AUC", "Brier"))


cbind(round(tab[,1:3], digits=2), tab[,4])
# Estimate    LowerCI    UpperCI             Metric
#    0.14    0.13    0.15                RPS
#    0.47    0.40    0.54                QWK
#   57.43   52.97   61.63 Accuracy (ordinal)
#   69.06   64.36   73.27           Accuracy
#   71.70   61.79   79.63        Sensitivity
#   68.12   62.59   73.02        Specificity
#    0.78    0.74    0.83                AUC
#    0.18    0.17    0.20              Brier



# -------------------------------------
# ONTRAM
# -------------------------------------

# ONTRAM results full cohort
tabo <- data.frame(rbind(results_boot(dat_omCC, "y", "pred_ordinal", "qwk", to_numeric = F),
                         results_boot(dat_omCC, "y", "pred_ordinal", "acc_range", points=1, to_numeric = T),
                         results_boot(dat_omCC, "y_bin", "pred", "acc"),
                         results_boot(dat_omCC, "y_bin", "pred", "sens"),
                         results_boot(dat_omCC, "y_bin", "pred", "spec"),
                         results_boot(dat_omCC, "y_bin", "proba", "auc"),
                         results_boot(dat_omCC, "y_bin", "proba", "brier")),
                   Metric = c("QWK", "Accuracy (ordinal)",
                              "Accuracy", "Sensitivity", "Specificity",
                              "AUC", "Brier"))

cbind(round(tabo[,1:3], digits=2), tabo[,4])
# Estimate LowerCI UpperCI          tabo[, 4]
#    0.41    0.33    0.49                QWK
#   62.38   57.01   66.58 Accuracy (ordinal)
#   75.25   70.05   79.21           Accuracy
#   33.02   24.12   42.94        Sensitivity
#   90.27   86.58   93.34        Specificity
#    0.74    0.68    0.79                AUC
#    0.17    0.15    0.19              Brier



# ------------------------------------------------------------------------------
# MR PREDICTS + ONTRAM (comparison cohort): n = 40
# ------------------------------------------------------------------------------

# read data
dat <- read_data_all()


# -------------------------------------
# MR PREDICTS: Confirmed imaging features
# -------------------------------------

mrs_mrpred <- function(dat) {
  # Regression equation from Update Publication on MR PREDICTS, Venema2021, Stroke
  EVT <- ifelse(dat$iat == "yes", 1, 0)
  age <- dat$age
  NIHSS <- dat$nihss_bl
  premrs <- as.numeric(dat$premrs)
  diabetes <- ifelse(dat$mh_diabetes=="yes", 1, 0)
  BP <- dat$sbp_bl
  IVT <- ifelse(dat$ivt == "yes", 1, 0)
  glucose <- dat$glucose_bl_imp * 18.02 # Umrechnung mmol/l in mg/dl
  ASPECTS <- dat$aspect
  location <- dat$location_occlusion
  collaterals <- as.numeric(as.character(dat$collateralscore))
  onsettogroin <- dat$dur_onsetiat_imp
  
  # intercept <- c(-1.95789, -0.423007, 0.704584, 1.47090, 2.16359, 2.52240)
  intercept <- c(-1.35209, -0.0966187, 0.854397, 1.68040, 2.86330, 3.52439)
  mrs_prob <- matrix(NA, ncol = length(intercept), nrow = nrow(dat))
  for(i in 1:length(intercept)) {
    mrs_prob[, i] <- plogis(0.401368*EVT - 0.0118443*age - 1.92454e-05*pmax(age-46,0)^3 
                            + 4.98209e-05*pmax(age-67.5,0)^3 - 3.05755e-05*pmax(age-81,0)^3 
                            - 0.0737296*NIHSS - 0.427549*premrs - 0.458441*diabetes 
                            + 0.00124704** BP - 3.38789e-06*pmax(BP-115,0)^3 
                            + 6.45817e-06*pmax(BP-144,0)^3 - 3.07028e-06* pmax(BP-176,0)^3 
                            + 0.0947369*IVT - 0.00469116*glucose + 4.51697e-07*pmax(glucose- 94.5,0)^3 
                            - 7.22715e-07*pmax(glucose-121.8,0)^3 + 2.71018e-07*pmax(glucose-167.3,0)^3 
                            + 0.122167*ASPECTS + 0.501521*ifelse(location=="M1",1,0) 
                            + 0.883908*ifelse(location=="M2",1,0) + 0.258226*collaterals 
                            + (0.230021*EVT*collaterals) - 0.00213380*onsettogroin 
                            - (0.00116301*EVT*onsettogroin) + intercept[i])
  }
  cdf_mrs <- cbind(0, mrs_prob, 1)
  pdf_mrs <- t(apply(cdf_mrs, 1, diff))
  colnames(pdf_mrs) <- paste0("mrpred_prob", c(0:6))
  pred_mrs <- apply(pdf_mrs, 1, which.max) - 1
  results <- cbind(id_mrclean = dat$id_mrclean, pdf_mrs,
                   mrpred_pred = pred_mrs, mrpred_pred_bin = ifelse(pred_mrs <= 2, 1, 0),
                   mrpred_prob_fav = apply(pdf_mrs[,1:3], 1, sum),
                   mrpred_prob_unfav = apply(pdf_mrs[,4:7], 1, sum))
  return(results)
}

res_mrpred <- mrs_mrpred(dat) #_mrpred)
dat <- cbind(dat, res_mrpred)
save(dat, file = "data/data_with_mrpred_results.R")

tab <- data.frame(rbind(results_boot(dat, "mrs_90d_true", "mrpred_pred", "acc_range", points=1, to_numeric=T),
                        results_boot(dat, "mrs_90d_true", "mrpred_pred", "qwk"),
                        results_boot(dat, "mrs_90d_bin_true", "mrpred_pred_bin", "acc"),
                        results_boot(dat, "mrs_90d_bin_true", "mrpred_pred_bin", "sens"),
                        results_boot(dat, "mrs_90d_bin_true", "mrpred_pred_bin", "spec"),
                        results_boot(dat, "mrs_90d_bin_true", "mrpred_prob_fav", "auc"),
                        results_boot(dat, "mrs_90d_bin_true", "mrpred_prob_fav", "brier")),
                  Metric = c("Accuracy (ordinal)", "QWK",
                             "Accuracy", "Sensitivity", "Specificity", 
                             "AUC", "Brier"))

cbind(round(tab[,1:3], digits=2), tab[,4])
# Estimate LowerCI UpperCI           tab[, 4]
#   60.00   53.85   65.42 Accuracy (ordinal)
#    0.51    0.43    0.58                QWK
#   70.00   63.69   75.42           Accuracy
#   50.00   35.92   61.90        Sensitivity
#   76.67   70.26   82.37        Specificity
#    0.77    0.69    0.83                AUC
#    0.16    0.14    0.18              Brier



# -------------------------------------
# MR PREDICTS: Neurologists' estimated imaging features
# -------------------------------------

mrs_mrpred2 <- function(dat) {
  # Regression equation from Update Publication on MR PREDICTS, Venema2021, Stroke
  EVT <- ifelse(dat$iat == "yes", 1, 0)
  age <- dat$age
  NIHSS <- dat$nihss_bl
  premrs <- as.numeric(dat$premrs)
  diabetes <- ifelse(dat$mh_diabetes=="yes", 1, 0)
  BP <- dat$sbp_bl
  IVT <- ifelse(dat$ivt == "yes", 1, 0)
  glucose <- dat$glucose_bl_imp * 18.02 # Umrechnung mmol/l in mg/dl
  ASPECTS <- dat$aspect_part2
  location <- dat$location_occlusion_part2
  collaterals <- as.numeric(as.character(dat$collateralscore_part2))
  onsettogroin <- dat$dur_onsetiat_imp
  
  # intercept <- c(-1.95789, -0.423007, 0.704584, 1.47090, 2.16359, 2.52240)
  intercept <- c(-1.35209, -0.0966187, 0.854397, 1.68040, 2.86330, 3.52439)
  mrs_prob <- matrix(NA, ncol = length(intercept), nrow = nrow(dat))
  for(i in 1:length(intercept)) {
    mrs_prob[, i] <- plogis(0.401368*EVT - 0.0118443*age - 1.92454e-05*pmax(age-46,0)^3 
                            + 4.98209e-05*pmax(age-67.5,0)^3 - 3.05755e-05*pmax(age-81,0)^3 
                            - 0.0737296*NIHSS - 0.427549*premrs - 0.458441*diabetes 
                            + 0.00124704** BP - 3.38789e-06*pmax(BP-115,0)^3 
                            + 6.45817e-06*pmax(BP-144,0)^3 - 3.07028e-06* pmax(BP-176,0)^3 
                            + 0.0947369*IVT - 0.00469116*glucose + 4.51697e-07*pmax(glucose- 94.5,0)^3 
                            - 7.22715e-07*pmax(glucose-121.8,0)^3 + 2.71018e-07*pmax(glucose-167.3,0)^3 
                            + 0.122167*ASPECTS + 0.501521*ifelse(location=="M1",1,0) 
                            + 0.883908*ifelse(location=="M2",1,0) + 0.258226*collaterals 
                            + (0.230021*EVT*collaterals) - 0.00213380*onsettogroin 
                            - (0.00116301*EVT*onsettogroin) + intercept[i])
  }
  cdf_mrs <- cbind(0, mrs_prob, 1)
  pdf_mrs <- t(apply(cdf_mrs, 1, diff))
  colnames(pdf_mrs) <- paste0("mrpred2_prob", c(0:6))
  pred_mrs <- apply(pdf_mrs, 1, which.max) - 1
  results <- cbind(id_mrclean2 = dat$id_mrclean, pdf_mrs,
                   mrpred_pred2 = pred_mrs, mrpred_pred_bin2 = ifelse(pred_mrs <= 2, 1, 0),
                   mrpred_prob_fav2 = apply(pdf_mrs[,1:3], 1, sum),
                   mrpred_prob_unfav2 = apply(pdf_mrs[,4:7], 1, sum))
  return(results)
}

res_mrpred2 <- mrs_mrpred2(dat)
dat <- cbind(dat, res_mrpred2)

# How often is MR PREDICTS correct (ordinal):
tab <- data.frame(rbind(results_boot(dat, "mrs_90d_true", "mrpred_pred2", "acc_range", points=1, to_numeric=T),
                        results_boot(dat, "mrs_90d_true", "mrpred_pred2", "qwk"),
                        results_boot(dat, "mrs_90d_bin_true", "mrpred_pred_bin2", "acc"),
                        results_boot(dat, "mrs_90d_bin_true", "mrpred_pred_bin2", "sens"),
                        results_boot(dat, "mrs_90d_bin_true", "mrpred_pred_bin2", "spec"),
                        results_boot(dat, "mrs_90d_bin_true", "mrpred_prob_fav2", "auc"),
                        results_boot(dat, "mrs_90d_bin_true", "mrpred_prob_fav2", "brier")),
                   Metric = c("Accuracy (ordinal)", "QWK",
                              "Accuracy", "Sensitivity", "Specificity", "AUC", "Brier"))

cbind(round(tab[,1:3], digits=2), tab[,4])
# Estimate LowerCI UpperCI           tab[, 4]
#   62.08   55.42   67.92 Accuracy (ordinal)
#    0.48    0.39    0.57                QWK
#   76.25   70.42   81.67           Accuracy
#   56.67   42.86   69.23        Sensitivity
#   82.78   75.85   87.62        Specificity
#    0.81    0.74    0.86                AUC
#    0.15    0.13    0.17              Brier



# -------------------------------------
# ONTRAM
# -------------------------------------

set.seed(304)

ontram_tab_cta <- read_ontram("si_lsx_csb_cta", head=F)
ontram_tab_cta <- ontram_tab_cta[ontram_tab_cta$p_id %in% unique(dat$id_mrclean),]

res_tab_cta <- data.frame(rbind(results_boot(ontram_tab_cta, "y_bin", "proba", "auc"),
                                results_boot(ontram_tab_cta, "y_bin", "proba", "brier"),
                                results_boot(ontram_tab_cta, "y_bin", "pred", "acc"),
                                results_boot(ontram_tab_cta, "y_bin", "pred", "sens"),
                                results_boot(ontram_tab_cta, "y_bin", "pred", "spec"),
                                results_boot(ontram_tab_cta, "y", "pred_ordinal", "qwk"),
                                results_boot(ontram_tab_cta, "y", "pred_ordinal", "acc_range")),
                          Part = "ontram_tab_cta",
                          Metric = c("AUC", "Brier", "Accuracy", "Sensitivity", "Specificity", "QWK", "Acc-Range"))

cbind(round(res_tab_cta[,1:3], digits = 2), res_tab_cta[,4:5])

# Estimate LowerCI UpperCI           Part      Metric
#      0.77    0.38    0.91 ontram_tab_cta         AUC
#      0.17    0.11    0.26 ontram_tab_cta       Brier
#     73.68   55.26   84.21 ontram_tab_cta    Accuracy
#     40.00   10.00   71.43 ontram_tab_cta Sensitivity
#     85.71   66.67   95.83 ontram_tab_cta Specificity
#      0.49    0.27    0.68 ontram_tab_cta         QWK
#     63.16   44.74   76.32 ontram_tab_cta   Acc-Range
