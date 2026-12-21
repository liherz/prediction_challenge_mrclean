# ------------------------------------------------------------------------------
# Dependencies
# ------------------------------------------------------------------------------

library(dplyr)
library(readr) # für parse_number
library(lme4)
library(lmerTest)
library(xlsx)


format_ci <- function(est, ci) {
  paste0(round(est, 3), " [", round(ci[,1],3), ", ", round(ci[,2],3), "]")
}

# ------------------------------------------------------------------------------
# Read data
# ------------------------------------------------------------------------------

dat <- readRDS("output/data_prediction_challenge.rds")

dat$mrs_90d_part1 <- as.numeric(as.character(dat$mrs_90d_part1))
dat$mrs_90d_part2 <- as.numeric(as.character(dat$mrs_90d_part2))
dat$mrs_90d_true <- as.numeric(as.character(dat$mrs_90d_true))


# ------------------------------------------------------------------------------
# Recall bias
# ------------------------------------------------------------------------------

# Intervall distance effect on error?

analysis_df <- dat %>%
  mutate(
    # extract numbers
    pos_part1 = parse_number(case_id_part1),
    pos_part2 = parse_number(case_id_part2),
    
    # intervall distance
    estimate = (40 - pos_part1) + pos_part2,
    
    # change in prediction
    pred_error = abs(mrs_90d_part1 - mrs_90d_part2)
  )

mod <- glmer(pred_error ~ estimate + mrs_90d_true + (1 | rater) + (1 | id_mrclean), 
                      family = "poisson",
                      data = analysis_df)
mod_ci <- confint(mod, parm = "beta_", method = "Wald")
mod_est <- fixef(mod)

# Create Table and save
mod_recall_str <- format_ci(mod_est, mod_ci)


# ------------------------------------------------------------------------------
# Learning effect
# ------------------------------------------------------------------------------

# Position effect on error?

# Part 1 ------------------------------

# Create the dataframe for the learning effect model
learning_df <- dat %>%
  mutate(
    # position
    estimate = parse_number(case_id_part1),
    
    # get absolut prediction error
    pred_error = abs(mrs_90d_part1 - mrs_90d_true)
  )

# Fit the mixed-effects model
# Outcome: Absolute error in Round 2
# Predictor: The order in which the cases were seen (1 to 40)
mod <- glmer(pred_error ~ estimate + mrs_90d_true + (1 | rater) + (1 | id_mrclean), 
             family = "poisson",
             data = learning_df)
mod_ci <- confint(mod, parm = "beta_", method = "Wald")
mod_est <- fixef(mod)

# Create Table and save
mod_learning1_str <- format_ci(mod_est, mod_ci)



# Part 2-------------------------

# Create the dataframe for the learning effect model
learning_df <- dat %>%
  mutate(
    # position
    estimate = parse_number(case_id_part2),
    
    # get absolut prediction error
    pred_error = abs(mrs_90d_part2 - mrs_90d_true)
  )

# Fit the mixed-effects model
# Outcome: Absolute error in Round 2
# Predictor: The order in which the cases were seen (1 to 40)
mod <- glmer(pred_error ~ estimate + mrs_90d_true + (1 | rater) + (1 | id_mrclean), 
             family = "poisson",
             data = learning_df)
mod_ci <- confint(mod, parm = "beta_", method = "Wald")
mod_est <- fixef(mod)

# Create Table and save
mod_learning2_str <- format_ci(mod_est, mod_ci)


# ------------------------------------------------------------------------------
# Save table
# ------------------------------------------------------------------------------

tab <- data.frame(Estimate = names(mod_est),
                  Recall = mod_recall_str,
                  Learning1 = mod_learning1_str,
                  Learning2 = mod_learning2_str,
                  row.names = NULL)
tab
write.xlsx(tab, file = "output/Error_regression_recall_learning.xlsx", row.names = FALSE)
