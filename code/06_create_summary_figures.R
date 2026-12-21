# ------------------------------------------------------------------------------
# Dependencies
# ------------------------------------------------------------------------------

library(dplyr)
library(table1)
library(ggplot2)
library(tidyr)
library(ggpubr)


# ------------------------------------------------------------------------------
# Data
# ------------------------------------------------------------------------------

res_all <- readRDS("output/results_prediction_challenge.rds")

res_mod <- readRDS("output/results_prediction_challenge_models.rds")
res_mod <- res_mod[res_mod$Model == "ONTRAM DL Image (n=40)", ]

# ------------------------------------------------------------------------------
# Performance plots: Figure 2
# ------------------------------------------------------------------------------

spaghetti_mean_ci <- function(dat, y_limits, title, model_val = NULL) {
  
  rater_cols <- c(
    "Rater 1" = "cyan4",
    "Rater 2" = "mediumvioletred",
    "Rater 3" = "black",
    "Rater 4" = "lightpink3",
    "Rater 5" = "darkblue",
    "Rater 6" = "cornflowerblue",
    "All" = "seagreen")
  
  fill_col <- "seagreen"
  
  p <- ggplot(dat, aes(x = Part, y = Estimate, group = Rater)) +
    
    # individual raters (faded)
    # geom_line(color = "lightblue3", linewidth = 1, alpha = 0.7) +
    # geom_point(color = "lightblue3", size = 2) +
    geom_line(aes(color = factor(Rater)), linewidth = 1, alpha = 0.7) +
    geom_point(aes(color = factor(Rater)), size = 2) +
    scale_color_manual(values = rater_cols, name = "Rater") + 
    
    # CI for mean
    geom_ribbon(data = dat[dat$Rater == "All",],
                aes(x = Part, ymin = LowerCI, ymax = UpperCI, group = 1),
                fill = fill_col,
                alpha = 0.25,
                inherit.aes = FALSE) +
    # mean line
    geom_line(data = dat[dat$Rater == "All",],
              aes(x = Part, y = Estimate, group = 1),
              linewidth = 1.4,
              color = fill_col,
              inherit.aes = FALSE) +
    geom_point(data = dat[dat$Rater == "All",],
               aes(x = Part, y = Estimate),
               size = 3,
               color = fill_col,
               inherit.aes = FALSE) +
    coord_cartesian(ylim = y_limits) +
    labs(x = " ", y = " ", title = title) +
    theme_bw() +
    theme(axis.title.x = element_text(size = 16),
          axis.title.y = element_text(size = 16),
          axis.text.x  = element_text(size = 14),
          axis.text.y  = element_text(size = 14),
          plot.title   = element_text(size = 18))
  
  if (!is.null(model_val)) {
    p <- p + annotate("point", 
                      x = 1.5,  # In the middle of Part 1 and Part 2
                      y = model_val, 
                      shape = 18,
                      size = 3, 
                      color = "firebrick3")
  }
}



# -----------------------------
# Ordinal mRS
# -----------------------------

dat_qwk <- res_all %>%
  filter(Outcome == "mRS 90d", Metric == "QWK")

p_qwk <- spaghetti_mean_ci(dat_qwk,
                           y_limits = c(0, 0.7),
                           title = "QWK",
                           model_val = res_mod[res_mod$Metric == "QWK", "Estimate"])

dat_acc1 <- res_all %>%
  filter(Outcome == "mRS 90d", Metric == "Accuracy (+/-1)")

p_acc1 <- spaghetti_mean_ci(dat_acc1,
                            y_limits = c(20, 90),
                            title = "Accuracy (±1 point)",
                            model_val = res_mod[res_mod$Metric == "Accuracy (ordinal)", "Estimate"])


png("figures/performance_mrs_ordinal_part12.png",
    height = 480, width = 730)

ggarrange(p_acc1, p_qwk,
          labels = c("a", "b", "c", "d", "e"),
          label.x = 0.04,
          label.y = 1,
          font.label = list(size = 18, face = "bold"),
          ncol = 2,
          common.legend = FALSE)

dev.off()



# -----------------------------
# Binary mRS
# -----------------------------

dat_acc <- res_all %>%
  filter(Outcome == "mRS 90d binary", Metric == "Accuracy")

p_acc <- spaghetti_mean_ci(dat_acc, 
                           y_limits = c(20, 90), 
                           title = "Binary Accuracy",
                           model_val = res_mod[res_mod$Metric == "Accuracy", "Estimate"])

dat_bacc <- res_all %>%
  filter(Outcome == "mRS 90d binary", Metric == "Balanced Accuracy")

p_bacc <- spaghetti_mean_ci(dat_bacc, 
                           y_limits = c(20, 90), 
                           title = "Balanced Binary Accuracy",
                           model_val = res_mod[res_mod$Metric == "Balanced Accuracy", "Estimate"])

dat_sens <- res_all %>%
  filter(Outcome == "mRS 90d binary", Metric == "Sensitivity")

p_sens <- spaghetti_mean_ci(dat_sens, 
                            y_limits = c(20, 90), 
                            title = "Sensitivity",
                            model_val = res_mod[res_mod$Metric == "Sensitivity", "Estimate"])

dat_spec <- res_all %>%
  filter(Outcome == "mRS 90d binary", Metric == "Specificity")

p_spec <- spaghetti_mean_ci(dat_spec,
                            y_limits = c(20, 90), 
                            title = "Specificity",
                            model_val = res_mod[res_mod$Metric == "Specificity", "Estimate"])


png("figures/performance_mrs_binary_part12.png",
    height = 480, width = 1100)

ggarrange(p_acc, p_bacc, p_sens, p_spec, 
          ncol = 2,
          nrow = 2,
          labels = c("a", "b", "c", "d"),
          label.x = 0.04,
          label.y = 1,
          font.label = list(size = 18, face = "bold"),
          common.legend = FALSE)

dev.off()


# ---------------------------------
# Binary + Oridnal mRS
# ---------------------------------

empty_plot <- ggplot() + 
  theme_void()

png("figures/performance_mrs_ordinal_binary_part12.png",
    height = 800, width = 1100)

ggarrange(p_qwk, p_acc1, p_acc, p_bacc, p_sens, p_spec, 
          ncol = 3,
          nrow = 2,
          labels = c("a", "b", "c", "d", "e", "f"),
          label.x = 0.04,
          label.y = 1,
          font.label = list(size = 18, face = "bold"),
          common.legend = TRUE,
          legend = "bottom")

dev.off()



# ------------------------------------------------------------------------------
# Confusion matrices
# ------------------------------------------------------------------------------

dat <- readRDS("output/data_prediction_challenge.rds")

mrs_levels <- factor(0:6, levels=0:6)
col_low <- "white"
col_high <- "darkseagreen"


# -----------------------------
# Overall: Figure 4
# -----------------------------

# Build counts + row-normalized percentages
cm_all1 <- dat %>%
  count(True = mrs_90d_true, Predicted = mrs_90d_part1) %>%
  complete(True = factor(0:6, levels = 0:6),
           Predicted = factor(0:6, levels = 0:6),
           fill = list(n = 0)) %>%
  group_by(True) %>%
  mutate(Percent = round(n / sum(n)*100, digits=1)) %>%
  ungroup()

cm_all2 <- dat %>%
  count(True = mrs_90d_true, Predicted = mrs_90d_part2) %>%
  complete(True = factor(0:6, levels = 0:6),
           Predicted = factor(0:6, levels = 0:6),
           fill = list(n = 0)) %>%
  group_by(True) %>%
  mutate(Percent = round(n / sum(n)*100, digits=1)) %>%
  ungroup()


p_cm1 <- ggplot(cm_all1, aes(x = True, y = Predicted, fill = Percent)) +
  geom_tile(color = "grey80", linewidth = 0.3) +
  geom_text(aes(label = ifelse(n==0, "", paste0(n, "\n", Percent, "%"))),
            size = 5) +
  scale_fill_gradient(low = col_low, high = col_high, limits = c(0,100)) +
  coord_fixed() +
  labs(title = "Neuro.",
       x = "True mRS",
       y = "Predicted mRS") +
  theme_minimal(base_size = 16) +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(color = "black", size = 14),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

p_cm2 <- ggplot(cm_all2, aes(x = True, y = Predicted, fill = Percent)) +
  geom_tile(color = "grey80", linewidth = 0.3) +
  geom_text(aes(label = ifelse(n==0, "", paste0(n, "\n", Percent, "%"))),
            size = 5) +
  scale_fill_gradient(low = col_low, high = col_high, limits = c(0,100)) +
  coord_fixed() +
  labs(title = "Neuro. + MR PRED",
       x = "True mRS",
       y = "Predicted mRS") +
  theme_minimal(base_size = 16) +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(color = "black", size = 14),
    axis.title = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )


# save figure
png("figures/confusion_matrix_all.png", height = 480, width = 1100)

ggarrange(p_cm1, p_cm2,
          ncol = 2,
          labels = c("a", "b"),
          label.x = 0.04,
          label.y = 1,
          font.label = list(size = 18, face = "bold"), 
          align = "hv")

dev.off()


# -----------------------------
# Per rater: Figure S1-S2
# -----------------------------

# Per rater
cm_rater1 <- dat %>%
  count(rater, True = mrs_90d_true, Predicted = mrs_90d_part1) %>%
  complete(rater,
           True = factor(0:6, levels = 0:6),
           Predicted = factor(0:6, levels = 0:6),
           fill = list(n = 0)) %>%
  group_by(rater, True) %>%
  mutate(Percent = round(n / sum(n) * 100, digits=1)) %>%
  ungroup()

cm_rater2 <- dat %>%
  count(rater, True = mrs_90d_true, Predicted = mrs_90d_part2) %>%
  complete(rater,
           True = factor(0:6, levels = 0:6),
           Predicted = factor(0:6, levels = 0:6),
           fill = list(n = 0)) %>%
  group_by(rater, True) %>%
  mutate(Percent = round(n / sum(n) * 100, digits=1)) %>%
  ungroup()

p_cmr1 <- ggplot(cm_rater1, aes(x = True, y = Predicted, fill = Percent)) +
  geom_tile(color = "grey85", linewidth = 0.3) +
  geom_text(aes(label = ifelse(n==0, "", paste0(n, "\n", Percent, "%"))),
            size = 5) +
  scale_fill_gradient(low = col_low, high = col_high, limits = c(0,100)) +
  coord_fixed() +
  facet_wrap(~ rater, ncol = 3) +
  labs(title = "Neuro.",
       x = "True mRS",
       y = "Predicted mRS") +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(color = "black", size = 18),
    axis.title = element_text(face = "bold", size = 18),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )

p_cmr2 <- ggplot(cm_rater2, aes(x = True, y = Predicted, fill = Percent)) +
  geom_tile(color = "grey85", linewidth = 0.3) +
  geom_text(aes(label = ifelse(n==0, "", paste0(n, "\n", Percent, "%"))),
            size = 5) +
  scale_fill_gradient(low = col_low, high = col_high, limits = c(0,100)) +
  coord_fixed() +
  facet_wrap(~ rater, ncol = 3) +
  labs(title = "Neuro. + MR PRED",
       x = "True mRS",
       y = "Predicted mRS") +
  theme_minimal(base_size = 18) +
  theme(
    panel.grid = element_blank(),
    axis.text = element_text(color = "black", size = 18),
    axis.title = element_text(face = "bold", size = 18),
    strip.text = element_text(face = "bold"),
    plot.title = element_text(face = "bold"),
    legend.position = "right"
  )


png("figures/confusion_matrix_rater1.png", height = 800, width = 1100)
p_cmr1
dev.off()

png("figures/confusion_matrix_rater2.png", height = 800, width = 1100)
p_cmr2
dev.off()


# ------------------------------------------------------------------------------
# Error plots
# ------------------------------------------------------------------------------

# Prediction challenge (inkl. MR PREDICTS)
dat <- readRDS(file = "output/data_prediction_challenge_plus_mrpred.rds")

# DL model (same patients)
dat_dl <- readRDS("output/data_dl_model.rds")
dat_dl <- dat_dl[dat_dl$p_id %in% unique(dat$p_id), ]

# Plot colors
colours <- c("grey0", "grey30", "lightblue4", "lightblue3", "lightblue2", 
             "lightblue1", "seagreen","lightblue1", "lightblue2", "lightblue3", 
             "lightblue4", "grey30", "grey0")

diff_levels <- c(-6:6)


# -----------------------------
# Overall: Figure 4
# -----------------------------

# Prepare data for ggplot
df1 <- dat %>%
  filter(!is.na(mrs_90d_diff_part1)) %>%
  mutate(mrs_90d_diff = as.integer(as.character(mrs_90d_diff_part1))) %>%
  count(mrs_90d_diff) %>%
  complete(mrs_90d_diff = diff_levels,
           fill = list(n = 0)) %>%
  mutate(mrs_90d_diff = factor(mrs_90d_diff, levels = diff_levels),
         perc = 100 * n / sum(n))

df2 <- dat %>%
  mutate(mrs_90d_diff = as.integer(as.character(mrs_90d_diff_part2))) %>%
  count(mrs_90d_diff) %>%
  complete(mrs_90d_diff = diff_levels,
           fill = list(n = 0)) %>%
  mutate(mrs_90d_diff = factor(mrs_90d_diff, levels = diff_levels),
         perc = 100 * n / sum(n))

df3 <- dat %>%
  mutate(mrs_90d_diff = as.integer(as.numeric(as.character(mrpred_pred)) - as.numeric(as.character(mrs_90d_true)))) %>%
  count(mrs_90d_diff) %>%
  complete(mrs_90d_diff = diff_levels,
           fill = list(n = 0)) %>%
  mutate(mrs_90d_diff = factor(mrs_90d_diff, levels = diff_levels),
         perc = 100 * n / sum(n))

df4 <- dat_dl %>%
  mutate(mrs_90d_diff = as.integer(pred_ordinal - y)) %>%
  count(mrs_90d_diff) %>%
  complete(mrs_90d_diff = diff_levels,
           fill = list(n = 0)) %>%
  mutate(mrs_90d_diff = factor(mrs_90d_diff, levels = diff_levels),
         perc = 100 * n / sum(n))


# Neuro
p1 <- ggplot(df1, aes(x = mrs_90d_diff, y = perc, fill = mrs_90d_diff)) +
  geom_col(width = 0.8) +
  scale_y_continuous(limits = c(0, 35)) +
  scale_fill_manual(values = colours, guide = "none") +
  labs(title = "Neuro.",
       x = "Pred - True",
       y = "Percentage") +
  theme_bw() +
  theme(axis.title.x = element_text(size = 16),
        axis.title.y = element_text(size = 16),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14),
        plot.title   = element_text(size = 18))

# Neuro + MR PREDICTS
p2 <- ggplot(df2, aes(x = mrs_90d_diff, y = perc, fill = mrs_90d_diff)) +
  geom_col(width = 0.8) +
  scale_y_continuous(limits = c(0, 35)) +
  scale_fill_manual(values = colours, guide = "none") +
  labs(title = "Neuro. + MR PRED.",
       x = "Pred - True",
       y = "Percentage") +
  theme_bw() +
  theme(axis.title.x = element_text(size = 16),
        axis.title.y = element_text(size = 16),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14),
        plot.title   = element_text(size = 18))

# MR PREDICTS
p3 <- ggplot(df3, aes(x = mrs_90d_diff, y = perc, fill = mrs_90d_diff)) +
  geom_col(width = 0.8) +
  scale_y_continuous(limits = c(0, 35)) +
  scale_fill_manual(values = colours, guide = "none") +
  labs(title = "MR PREDICTS",
       x = "Pred - True",
       y = "Percentage") +
  theme_bw() +
  theme(axis.title.x = element_text(size = 16),
        axis.title.y = element_text(size = 16),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14),
        plot.title   = element_text(size = 18))

# DL model
p4 <- ggplot(df4, aes(x = mrs_90d_diff, y = perc, fill = mrs_90d_diff)) +
  geom_col(width = 0.8) +
  scale_y_continuous(limits = c(0, 35)) +
  scale_fill_manual(values = colours, guide = "none") +
  labs(title = "DL model",
       x = "Pred - True",
       y = "Percentage") +
  theme_bw() +
  theme(axis.title.x = element_text(size = 16),
        axis.title.y = element_text(size = 16),
        axis.text.x  = element_text(size = 14),
        axis.text.y  = element_text(size = 14),
        plot.title   = element_text(size = 18))

# Combine
png("figures/error_analysis_part12_mrs.png", height = 480, width = 1100)

ggarrange(p1, p2, p3, p4,
          ncol = 2,
          nrow = 2,
          labels = c("a", "b", "c", "d"),
          label.x = 0.04,
          label.y = 1,
          font.label = list(size = 18, face = "bold"), 
          align = "hv")

dev.off()


# -----------------------------
# Per rater: Figure S3-S4
# -----------------------------

# define common x-axis levels
diff_levels <- as.character(-6:6)

make_rater_plot <- function(data, rater_id, part = c(1,2)) {
  
  if(part == 1) {
    data$mrs_90d_diff <- data$mrs_90d_diff_part1
  } else {
    data$mrs_90d_diff <- data$mrs_90d_diff_part2
  }
  
  df <- data %>%
    filter(rater == paste0("rater", rater_id),
           !is.na(mrs_90d_diff)) %>%
    count(mrs_90d_diff) %>%
    complete(mrs_90d_diff = diff_levels,  
             fill = list(n = 0)) %>%
    mutate(mrs_90d_diff = factor(mrs_90d_diff, levels = diff_levels),
           perc = 100 * n / sum(n))
  
  ggplot(df, aes(x = mrs_90d_diff, y = perc, fill = mrs_90d_diff)) +
    geom_col(width = 0.8) +
    scale_y_continuous(limits = c(0, 40)) +
    scale_fill_manual(values = colours, guide = "none") +
    labs(title = paste0("Rater ", rater_id, ": mRS 90d"),
         x = "Pred - True",
         y = "Percentage") +
    theme_bw() +
    theme(axis.title.x = element_text(size = 16),
          axis.title.y = element_text(size = 16),
          axis.text.x  = element_text(size = 14),
          axis.text.y  = element_text(size = 14),
          legend.title = element_text(size = 16),
          legend.text = element_text(size = 14),
          plot.title = element_text(size = 18))
}

plots1 <- lapply(1:6, function(i) make_rater_plot(dat, i, part = 1))

png("figures/error_analysis_part1_mrs_rater.png",
    height = 480, width = 1100)

ggarrange(plotlist = plots1, 
          ncol = 3, 
          nrow = 2, 
          labels = c("a", "b", "c", "d", "e", "f"),
          label.x = 0.04,
          label.y = 1,
          font.label = list(size = 18, face = "bold"),
          align = "hv")

dev.off()


plots2 <- lapply(1:6, function(i) make_rater_plot(dat, i, part = 2))

png("figures/error_analysis_part2_mrs_rater.png",
    height = 480, width = 1100)

ggarrange(plotlist = plots2, 
          ncol = 3, 
          nrow = 2, 
          labels = c("a", "b", "c", "d", "e", "f"),
          label.x = 0.04,
          label.y = 1,
          font.label = list(size = 18, face = "bold"),
          align = "hv")

dev.off()



