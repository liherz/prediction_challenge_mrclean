# ------------------------------------------------------------------------------
# Dependencies 
# ------------------------------------------------------------------------------

library(openxlsx)
library(dplyr)
library(haven)


# ------------------------------------------------------------------------------
# Prediction challenge 
# ------------------------------------------------------------------------------

# Prediction challenge Part 1
read_data <- function(){
  # Results raters
  rater1 <- read.xlsx("data/results_prediction_challenge_part1/Outcome prediction sheet_Rater 1.xlsx",
                      cols = 1:3)
  rater2 <- read.xlsx("data/results_prediction_challenge_part1/Outcome prediction sheet_Rater 2.xlsx",
                      cols = 1:3)
  # error: check with Nelly
  rater2[rater2["mRS_90d"] == 54, "mRS_90d"] <- 5
  rater3 <- read.xlsx("data/results_prediction_challenge_part1/Outcome prediction sheet_Rater 3.xlsx",
                      cols = 1:3)
  rater4 <- read.xlsx("data/results_prediction_challenge_part1/Outcome prediction sheet_Rater 4.xlsx",
                      cols = 1:3)
  rater5 <- read.xlsx("data/results_prediction_challenge_part1/Outcome prediction sheet_Rater 5.xlsx",
                      cols = 1:3)
  rater6 <- read.xlsx("data/results_prediction_challenge_part1/Outcome prediction sheet_Rater 6.xlsx",
                      cols = 1:3)
  
  # Merge raters
  raters <- rbind(cbind(rater1, rater = "rater1"),
                  cbind(rater2, rater = "rater2"),
                  cbind(rater3, rater = "rater3"),
                  cbind(rater4, rater = "rater4"),
                  cbind(rater5, rater = "rater5"),
                  cbind(rater6, rater = "rater6"))
  
  # define binary outcome
  raters <- raters %>% rename("p_id" = "Patient_ID",
                              "nihss_24h" = "NIHSS_24h",
                              "mrs_90d" = "mRS_90d")
  raters <- raters %>% mutate(rater = as.factor(rater),
                              mrs_90d_bin = as.factor(ifelse(mrs_90d > 2, 0, 1)),
                              mrs_90d = as.factor(gsub("\\?", "", mrs_90d)),
                              nihss_24h = as.numeric(gsub("\\?", "", nihss_24h)))
  
  # Original data
  orig <- read.xlsx("data/mrclean_randompairs_V2_NEW.xlsx")
  orig_sel <- orig %>% 
    mutate(mrs_90d = factor(mrs_90d, levels = c(0:6), labels = c(0:6)),
           mrs_90d_bin = factor(mrs_90d_bin, levels = c("unfav", "fav"), labels = c(0, 1)),
           nihss_24h = as.numeric(nihss_24h)) %>%
    dplyr::select(c("id","mrs_90d", "mrs_90d_bin", "nihss_24h", "iat", "ivt", "age", 
             "sex", "nihss_bl", "premrs", "premrs_bin", "sbp_bl", "dbp_bl","mh_stroke", 
             "mh_afib", "mh_diabetes", "mh_hypertension", "glucose_bl_imp", 
             "creatinine_bl_imp", "inr_bl_imp", "dur_onsetdoor_imp", 
             "dur_onsetiat_imp", "dur_onsetivt_imp"))
  orig_sel <- orig_sel %>% rename("mrs_90d_true" = "mrs_90d",
                                  "mrs_90d_bin_true" = "mrs_90d_bin",
                                  "nihss_24h_true" = "nihss_24h",
                                  "id_mrclean" = "id")
  
  ids <- c(31,15,14,3,38,25,26,27,32,5,19,33,35,28,9,37,8,7,10,34,30,4,
            36,17,11,23,40,12,22,39,21,13,2,16,29,20,1,6,18,24)
  ids <- paste("Case", ids)
  orig_sel <- orig_sel[order(orig_sel$id_mrclean),]
  orig_sel$case_id <- ids
  # check: orig_sel[,c("case_id", "id_mrclean")]
  
  # Merge raters and original data
  dat <- merge(raters, orig_sel, by.x = "p_id", by.y = "case_id")
  
  # Create new variables
  dat <- dat %>%
    mutate(mrs_90d_diff = factor(as.numeric(as.character(mrs_90d)) - as.numeric(as.character(mrs_90d_true)),
                                 levels = seq(-6,6,1), labels = seq(-6,6,1)), 
           mrs_90d_bin_diff = factor(as.numeric(as.character(mrs_90d_bin)) - as.numeric(as.character(mrs_90d_bin_true))),
           nihss_24h_diff = as.numeric(as.character(nihss_24h)) - as.numeric(as.character(nihss_24h_true)),
           nihss_24h_diff_cat = factor(cut(nihss_24h_diff, 
                                           breaks = c(-40, -15, -11, -7, -3, 2, 6, 10, 14, 40),
                                           labels = c(">-15", "[-14,-11]", "[-10,-7]", "[-6,-3]",
                                                      "[-2,2]", "[3,6]", "[7,10]", "[11,14]", ">15")),
                                       levels = c(">-15", "[-14,-11]", "[-10,-7]", "[-6,-3]",
                                                  "[-2,2]", "[3,6]", "[7,10]", "[11,14]", ">15"),
                                       labels = c(">-15", "[-14,-11]", "[-10,-7]", "[-6,-3]",
                                                  "[-2,2]", "[3,6]", "[7,10]", "[11,14]", ">15")),
           nihss_24h_diff_bin = ifelse(nihss_24h_diff == 0, 
                                       "correct", ifelse(nihss_24h_diff<0,
                                                         "predicted too low",
                                                         "predicted too high")))
  return(dat)
}


# Prediction challenge Part 2
read_data2 <- function(){
  col_names <- c("Patient_ID", "NIHSS_24h", "mRS_90d")
  # Results raters
  rater1 <- read.xlsx("data/results_prediction_challenge_part2/Outcome prediction sheet - Part 2_Rater 1.xlsx",
                      cols = c(1,8,9), startRow = 2)
  rater2 <- read.xlsx("data/results_prediction_challenge_part2/Outcome prediction sheet - Part 2_Rater 2.xlsx",
                      cols = c(1,8,9), startRow = 2)
  rater3 <- read.xlsx("data/results_prediction_challenge_part2/Outcome prediction sheet - Part 2_Rater 3.xlsx",
                      cols = c(1,8,9), startRow = 2)
  rater4 <- read.xlsx("data/results_prediction_challenge_part2/Outcome prediction sheet - Part 2_Rater 4.xlsx",
                     cols = c(1,8,9), startRow = 2)
  rater5 <- read.xlsx("data/results_prediction_challenge_part2/Outcome prediction sheet - Part 2_Rater 5.xlsx",
                     cols = c(1,8,9), startRow = 2)
  rater6 <- read.xlsx("data/results_prediction_challenge_part2/Outcome prediction sheet - Part 2_Rater 6.xlsx",
                      cols = c(1,8,9), startRow = 2)
  
  # Merge raters
  raters <- rbind(cbind(rater1, rater = "rater1"),
                  cbind(rater2, rater = "rater2"),
                  cbind(rater3, rater = "rater3"),
                  cbind(rater4, rater = "rater4"),
                  cbind(rater5, rater = "rater5"),
                  cbind(rater6, rater = "rater6"))
  
  # define binary outcome
  raters <- raters %>% rename("p_id" = "Patient_ID",
                              "nihss_24h" = "NIHSS_24h.(0-42)",
                              "mrs_90d" = "mRS_90d.(0-6)")
  raters <- raters %>% mutate(rater = as.factor(rater),
                              mrs_90d_bin = as.factor(ifelse(mrs_90d > 2, 0, 1)),
                              mrs_90d = as.factor(gsub("\\?", "", mrs_90d)),
                              nihss_24h = as.numeric(gsub("\\?", "", nihss_24h)))
  
  # Original data
  orig <- read.xlsx("data/mrclean_randompairs_V2_NEW.xlsx")
  orig_sel <- orig %>% 
    mutate(mrs_90d = factor(mrs_90d, levels = c(0:6), labels = c(0:6)),
           mrs_90d_bin = factor(mrs_90d_bin, levels = c("unfav", "fav"), labels = c(0, 1)),
           nihss_24h = as.numeric(nihss_24h)) %>%
    dplyr::select(c("id","mrs_90d", "mrs_90d_bin", "nihss_24h", "iat", "ivt", "age", 
             "sex", "nihss_bl", "premrs", "premrs_bin", "sbp_bl", "dbp_bl","mh_stroke", 
             "mh_afib", "mh_diabetes", "mh_hypertension", "glucose_bl_imp", 
             "creatinine_bl_imp", "inr_bl_imp", "dur_onsetdoor_imp", 
             "dur_onsetiat_imp", "dur_onsetivt_imp"))
  orig_sel <- orig_sel %>% rename("mrs_90d_true" = "mrs_90d",
                                  "mrs_90d_bin_true" = "mrs_90d_bin",
                                  "nihss_24h_true" = "nihss_24h",
                                  "id_mrclean" = "id")
  
  ids <- c(32,38,25,34,29,5,8,12,31,13,18,1,39,27,28,6,21,15,9,23,16,
  26,11,37,19,20,7,36,24,2,40,30,4,35,14,3,10,22,17,33)

  ids <- paste("Case", ids)
  orig_sel <- orig_sel[order(orig_sel$id_mrclean),]
  orig_sel$case_id <- ids
  # check: orig_sel[,c("case_id", "id_mrclean")]
  
  # Merge raters and original data
  dat <- merge(raters, orig_sel, by.x = "p_id", by.y = "case_id")
  
  dat <- dat %>%
    mutate(mrs_90d_diff = factor(as.numeric(as.character(mrs_90d)) - as.numeric(as.character(mrs_90d_true)),
                                 levels = seq(-6,6,1), labels = seq(-6,6,1)), 
           mrs_90d_bin_diff = factor(as.numeric(as.character(mrs_90d_bin)) - as.numeric(as.character(mrs_90d_bin_true))),
           nihss_24h_diff = as.numeric(as.character(nihss_24h)) - as.numeric(as.character(nihss_24h_true)),
           nihss_24h_diff_cat = factor(cut(nihss_24h_diff, 
                                           breaks = c(-40, -15, -11, -7, -3, 2, 6, 10, 14, 40),
                                           labels = c(">-15", "[-14,-11]", "[-10,-7]", "[-6,-3]",
                                                      "[-2,2]", "[3,6]", "[7,10]", "[11,14]", ">15")),
                                       levels = c(">-15", "[-14,-11]", "[-10,-7]", "[-6,-3]",
                                                  "[-2,2]", "[3,6]", "[7,10]", "[11,14]", ">15"),
                                       labels = c(">-15", "[-14,-11]", "[-10,-7]", "[-6,-3]",
                                                  "[-2,2]", "[3,6]", "[7,10]", "[11,14]", ">15")),
           nihss_24h_diff_bin = ifelse(nihss_24h_diff == 0, 
                                       "correct", ifelse(nihss_24h_diff<0,
                                                         "predicted too low",
                                                         "predicted too high")))
  return(dat)
}


# Summary table
read_data_pc <- function(){
  dat1 <- read_data() %>%
    rename("nihss_24h_part1" = "nihss_24h",
           "mrs_90d_part1" = "mrs_90d",
           "mrs_90d_bin_part1" = "mrs_90d_bin",
           "mrs_90d_diff_part1" = "mrs_90d_diff",
           "mrs_90d_bin_diff_part1" = "mrs_90d_bin_diff",
           "nihss_24h_diff_part1" = "nihss_24h_diff",
           "nihss_24h_diff_cat_part1" = "nihss_24h_diff_cat",
           "nihss_24h_diff_bin_part1" = "nihss_24h_diff_bin",
           "case_id_part1" = "p_id")
  
  dat2 <- read_data2() %>%
    dplyr::select(c("id_mrclean", "nihss_24h", "mrs_90d", "mrs_90d_bin", "rater", "p_id",
             "mrs_90d_diff", "mrs_90d_bin_diff", "nihss_24h_diff", "nihss_24h_diff_cat",
             "nihss_24h_diff_bin")) %>%
    rename("nihss_24h_part2" = "nihss_24h",
           "mrs_90d_part2" = "mrs_90d",
           "mrs_90d_bin_part2" = "mrs_90d_bin",
           "mrs_90d_diff_part2" = "mrs_90d_diff",
           "mrs_90d_bin_diff_part2" = "mrs_90d_bin_diff",
           "nihss_24h_diff_part2" = "nihss_24h_diff",
           "nihss_24h_diff_cat_part2" = "nihss_24h_diff_cat",
           "nihss_24h_diff_bin_part2" = "nihss_24h_diff_bin",
           "case_id_part2" = "p_id")

  dat3 <- read.xlsx("data/Masterfile Outcome prediction.xlsx")
  # Data cleaning
  adj_val <- c("<8.1%", "<5.3%", "<3.1%")
  dat3$mrpredicts_benefit_part2[dat3$mrpredicts_benefit_part2 %in% adj_val] <- c("0.081", "0.051", "0.031")
  dat3$aspect_part2[dat3$aspect_part2 == "10?"] <- "10"
  dat3$aspect_part2[dat3$aspect_part2 == "?"] <- NA
  
  dat3 <- dat3 %>%
    mutate(id_mrclean = case_mrclean,
           rater = factor(rater_id, 
                          levels = c("Rater 1", "Rater 2", "Rater 3", "Rater 4", "Rater 5", "Rater 6"),
                          labels = c("rater1", "rater2", "rater3", "rater4", "rater5", "rater6")),
           location_occlusion_part2 = factor(locationocclusion_part2, 
                                               levels = c("ICA", "ICA-T", "ICA ", "M1", "M1 ", "M2"),
                                               labels = c(rep("ICA-T", 3), rep("M1", 2), "M2")),
           location_occlusion = factor(locationocclusion_mrclean),
           collateralscore_part2 = factor(collateralscore_part2),
           collateralscore = factor(collateralscore_mrclean),
           aspect_part2 = as.numeric(aspect_part2),
           aspect = as.numeric(aspect_mrclean),
           mrpredicts_benefit_part2 = as.numeric(mrpredicts_benefit_part2),
           mrpredicts_benefit = as.numeric(mrpredicts_benefit_mrpredict),
           mrs_90d_bin_mrpredicts_iat_prob = as.numeric(probability_go_iat_mrpredicts),
           mrs_90d_bin_mrpredicts_noiat_prob = as.numeric(probability_go_withoutiat_mrpredicts),
           mrs_90d_bin_mrpredicts_iat = factor(outcomebinary_go_iat_mrpredicts),
           mrs_90d_bin_mrpredicts_noiat = factor(outcomebinary_go_withoutiat_mrpredicts),
           .keep = "none")
  
  dat <- merge(dat1, dat2, by = c("rater", "id_mrclean"))
  dat <- merge(dat, dat3, by = c("rater", "id_mrclean"))
  dat <- dat %>%
    mutate(mrpredicts = factor(ifelse(iat=="yes", mrs_90d_bin_mrpredicts_iat, mrs_90d_bin_mrpredicts_noiat),
                                    levels = c(1,2), labels = c(0,1)))
  return(dat)
}


# Apply
dat_pc <- read_data_pc()
saveRDS(dat_pc, file = "output/data_prediction_challenge.rds")
cat("\n Successfully saved Prediction challenge data as RDS-file")


# ------------------------------------------------------------------------------
# DTMs
# ------------------------------------------------------------------------------
# Model already saved with the novel learned threshold in 00_optimize_threshold_dl_model.R

# # Results of CTA + CLinical data, integrated in DTMs with swinunetr
# dat_dl <- read.csv("data/swinunetr_ontram/test_results_si_lsx_csb_cta.csv")
# saveRDS(dat_dl, file = "output/data_dl_model.rds")



# ------------------------------------------------------------------------------
# MR CLEAN data
# ------------------------------------------------------------------------------

# MR CLEAN data
dat_mc <- read_sav("data/104_project2018_10_26.sav")

dat_mc <- dat_mc %>% 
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
    dbp_bl = as.numeric(rrdias_abl),
    glucose_bl = as.numeric(lgluc_abl),
    inr_bl = as.numeric(linr_abl),
    creatinine_bl = as.numeric(lkreat_abl),
    
    # Medical history: stroke, artirial fibtillation, diabetes mellitus, smoking
    mh_stroke = factor(b_pvstr, levels = c(0, 1), labels = c("no", "yes")),
    mh_afib = factor(b_pvaf, levels = c(0, 1), labels = c("no", "yes")),
    mh_diabetes = factor(b_pvdm, levels = c(0, 1), labels = c("no", "yes")),
    mh_smoking = factor(b_smoke, levels = c(0, 1), labels = c("no", "yes")),
    mh_hypertension = factor(b_pvrr),
    
    # Pre stroke mRS + binarizes version
    premrs = droplevels(factor(premrs, levels = 0:6)),
    premrs_bin = factor(as.ordered(premrs) <= 2, levels = c("TRUE", "FALSE"), labels = c("fav", "unfav")),
    
    # Time: Onset to door, onset to IAT -> many missings
    dur_onsetdoor = as.numeric(dur_oa),
    dur_onsetiat = as.numeric(dur_oia),
    dur_onsetivt = as.numeric(dur_oivt),
    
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
  
  dplyr::select(id, mrs_90d, mrs_90d_bin, nihss_24h, iat, ivt, age, sex, nihss_bl, sbp_bl, dbp_bl,
                glucose_bl, mh_stroke, mh_afib, mh_diabetes, mh_smoking, mh_hypertension, premrs, 
                premrs_bin, dur_onsetdoor, dur_onsetiat, dur_onsetivt, trt_alloc, aspects, loc_cta_bl, 
                collat_score, inr_bl, creatinine_bl)

saveRDS(dat_mc, file = "output/data_mrclean.rds")
cat("\n Successfully saved MR CLEAN data as RDS-file")


# ------------------------------------------------------------------------------
# Full cohort: MR CLEAN + DL Model
# ------------------------------------------------------------------------------

# Load deep learning model for merging
dat_dl <- readRDS("output/data_dl_model.rds")

# Variables to consider
vars <- c("iat", "age", "nihss_bl", "premrs", "mh_diabetes", "sbp_bl", "ivt", 
          "glucose_bl", "aspects", "loc_cta_bl", "collat_score", "dur_onsetdoor",
          "mh_smoking", "mh_stroke")

# Make due to have no duplicated cols
cols_to_keep <- c("p_id", setdiff(names(dat_dl), vars))

# Merge using the filtered version of dat_mc: n = 449 (check)
dat_dl_mc <- merge(dat_dl[, cols_to_keep], dat_mc, by.x = "p_id", by.y = "id")
cat("\n Successfully merged MR CLEAN and DL model (dim): ", dim(dat_dl_mc))

# Consider complete cases only: n = 404
dat_dl_mc <- dat_dl_mc[complete.cases(dat_dl_mc[, vars]), ]
cat("\n Dimension of MR CLEAn and DL model (complete cases): ", dim(dat_dl_mc))

# save
saveRDS(dat_dl_mc, file = "output/data_dl_mrclean.rds")
cat("\n Successfully saved MR CLEAn and DL model complete cases")
