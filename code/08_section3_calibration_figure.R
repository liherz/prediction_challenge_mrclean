# ------------------------------------------------------------------------------
# 08_revision_analyses.R - Section 3, FIGURE PART (REPLACE from "# Figure S5" to ggsave)
# Calibration plot in the same style as all other figures (code/utils/plot_theme.R)
# Requires: dat_cc, mrp_cc_groin (or the MR PREDICTS version you report), cal_stats()
# ------------------------------------------------------------------------------

source("code/utils/plot_theme.R")

cal_df <- bind_rows(
  data.frame(Model = "MR PREDICTS", p = mrp_cc_groin$mrpred_prob_fav, y = dat_cc$y_bin),  # version you report
  data.frame(Model = "DL model",    p = dat_cc$proba,                  y = dat_cc$y_bin))

# decile groups with exact binomial 95% CI
cal_bins <- cal_df %>%
  group_by(Model) %>% mutate(bin = ntile(p, 10)) %>%
  group_by(Model, bin) %>%
  summarise(p_mean = mean(p), obs = mean(y), n = n(), k = sum(y), .groups = "drop") %>%
  rowwise() %>%
  mutate(lo = binom.test(k, n)$conf.int[1], hi = binom.test(k, n)$conf.int[2]) %>%
  ungroup()

# calibration statistics printed into each panel
cal_lab <- cal_df %>% group_by(Model) %>%
  summarise(s = list(cal_stats(y, p)), .groups = "drop") %>%
  mutate(label = sapply(s, function(v) sprintf(
    "Calibration intercept: %.2f\nCalibration slope: %.2f\nBrier score: %.3f (reference %.3f)",
    v["cal_intercept"], v["cal_slope"], v["brier"], v["brier_prevalence"])))

cal_plot <- function(model, col) {
  d  <- cal_df[cal_df$Model == model, ]
  b  <- cal_bins[cal_bins$Model == model, ]
  lb <- cal_lab$label[cal_lab$Model == model]
  ggplot(d, aes(p, y)) +
    geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = pal$ref, linewidth = 0.4) +
    geom_smooth(method = "loess", formula = y ~ x, se = TRUE, span = 0.9,
                colour = col, fill = col, alpha = 0.15, linewidth = 0.8) +
    geom_errorbar(data = b, aes(x = p_mean, ymin = lo, ymax = hi), inherit.aes = FALSE,
                  width = 0, colour = "grey25", linewidth = 0.35) +
    geom_point(data = b, aes(p_mean, obs), inherit.aes = FALSE,
               shape = 21, size = 1.8, fill = "white", colour = "grey15", stroke = 0.5) +
    geom_rug(data = d, aes(x = p), inherit.aes = FALSE, sides = "b",
             alpha = 0.25, length = unit(1.5, "mm"), colour = col, linewidth = 0.25) +
    annotate("text", x = 0.02, y = 0.98, label = lb, hjust = 0, vjust = 1,
             size = 2.4, lineheight = 0.95, colour = pal$text) +
    scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25), expand = c(0.01, 0.01)) +
    scale_y_continuous(breaks = seq(0, 1, 0.25), expand = c(0.01, 0.01)) +
    coord_cartesian(ylim = c(0, 1)) +
    labs(title = model, x = "Predicted probability of mRS 0\u20132",
         y = "Observed proportion of mRS 0\u20132") +
    theme_paper() + theme(aspect.ratio = 1)
}

figS5 <- arrange_panels(list(cal_plot("MR PREDICTS", pal$mrpred),
                             cal_plot("DL model",    pal$dl)), ncol = 2)
figS5 <- annotate_figure(figS5, bottom = text_grob(
  "Points: deciles of predicted probability with exact 95% CI; line: loess fit with 95% CI; dashed: perfect calibration; ticks: individual predictions (n = 404)",
  size = 7, colour = "grey30"))
save_fig(figS5, "figures/FigureS5_calibration", width_mm = 180, height_mm = 98)
