library(openxlsx)
library(dplyr)
library(haven)

# Predictuon challenge Part 1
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
read_data_all <- function(){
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
  adj_val <- c("<8.1%", "<5.3%", "<3.1%")
  dat3$mrpredicts_benefit_part2[dat3$mrpredicts_benefit_part2 %in% adj_val] <- c("0.081", "0.051", "0.031")
  dat3$aspect_part2[dat3$aspect_part2 == "10?"] <- "10"
  dat3$aspect_part2[dat3$aspect_part2 == "?"] <- "0"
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


read_mrclean <- function(fold = "fold0", model = "swinunetr", data = "ncct"){
  
  clinical <- read.csv(paste0("data/tabular_data_", fold, ".csv")) %>%
    select(-X) %>%
    # add an X to the variables to highlight them as features
    rename_with(~ paste0("C", .), .cols = c('iat','ivt','age','glucose_bl','premrs_bin','nihss_bl',
                                            'syst_bp_bl','diabetes','hypertension','current_smoking',
                                            'prev_ischemic_stroke','dur_oa')) %>%
    mutate(Ciat = factor(Ciat),
           Civt = factor(Civt),
           Cpremrs_bin = factor(Cpremrs_bin),
           Cdiabetes = factor(Cdiabetes),
           Chypertension = factor(Chypertension),
           Ccurrent_smoking = factor(Ccurrent_smoking),
           Cprev_ischemic_stroke = factor(Cprev_ischemic_stroke))
  
  features <- read.csv(paste0("data/feature_extraction_crop128x128x128/", fold, "/features_", model, "_", data, ".csv"))
  # features <- read.csv(paste0("data/feature_extraction_crop96x96x96/", fold, "/features_", model, "_", data, ".csv"))
  features <- merge(features, clinical[,c("p_id","Ciat")], by="p_id")
  
  features_sel <- features %>%
    dplyr::select(-y, -y_bin, -split, -Ciat)
  dat <- clinical %>%
    full_join(features_sel, by = "p_id")
  
  return(list(features = features, clinical = clinical, dat = dat))
}

