# ------------------------------------------------------------------------------
# code/utils/plot_theme.R   (NEW)
# One shared style for ALL figures (Figures 2-4, S1-S5)
#   theme_paper()   : ggplot theme
#   pal / rater_cols: colours used consistently across figures
#   arrange_panels(): multi-panel layout with bold panel letters (a, b, c, ...)
#   save_fig()      : 600 dpi PNG + vector PDF at journal width (mm)
# ------------------------------------------------------------------------------

library(ggplot2)
library(ggpubr)

# --- colours -----------------------------------------------------------------
pal <- list(
  accent    = "#2E8B57",   # seagreen: neurologists (mean), correct predictions, fits
  accent_lt = "#A9D5BC",   # light seagreen: CI ribbons
  mrpred    = "#1F4E79",   # dark blue: MR PREDICTS
  dl        = "#B2182B",   # dark red: DL model
  ref       = "grey55",    # reference lines (diagonal, zero)
  text      = "grey15")

rater_cols <- c("Rater 1" = "#1B9E77", "Rater 2" = "#C51B7D", "Rater 3" = "grey20",
                "Rater 4" = "#D4A6C8", "Rater 5" = "#253494", "Rater 6" = "#6BAED6",
                "All" = pal$accent)

# error histograms: symmetric shading around 0 (green = exact)
err_cols <- c("grey10", "grey35", "#5B7F95", "#8FB3C7", "#B9D7E5", "#DCEEF6",
              pal$accent,
              "#DCEEF6", "#B9D7E5", "#8FB3C7", "#5B7F95", "grey35", "grey10")
names(err_cols) <- as.character(-6:6)

cm_low  <- "white"
cm_high <- "#5FA97E"       # confusion-matrix gradient (same green family)

# --- theme -------------------------------------------------------------------
theme_paper <- function(base_size = 9) {
  theme_bw(base_size = base_size, base_family = "sans") +
    theme(
      panel.border      = element_rect(colour = "grey25", linewidth = 0.4),
      panel.grid.major  = element_line(colour = "grey92", linewidth = 0.25),
      panel.grid.minor  = element_blank(),
      axis.ticks        = element_line(colour = "grey25", linewidth = 0.3),
      axis.ticks.length = unit(1.5, "pt"),
      axis.text         = element_text(colour = "black", size = rel(0.9)),
      axis.title        = element_text(colour = "black", size = rel(1)),
      plot.title        = element_text(face = "bold", size = rel(1.05), hjust = 0,
                                       margin = margin(b = 4)),
      strip.background  = element_rect(fill = "grey95", colour = "grey25", linewidth = 0.4),
      strip.text        = element_text(face = "bold", size = rel(0.95)),
      legend.position   = "bottom",
      legend.title      = element_text(face = "bold", size = rel(0.95)),
      legend.text       = element_text(size = rel(0.9)),
      legend.key.size   = unit(3.5, "mm"),
      legend.background = element_blank(),
      legend.box.spacing = unit(2, "mm"),
      plot.margin       = margin(4, 6, 4, 4))
}

# --- layout + export ---------------------------------------------------------
arrange_panels <- function(plots, ncol, nrow = NULL, labels = NULL, ...) {
  if (is.null(labels)) labels <- letters[seq_along(plots)]
  ggarrange(plotlist = plots, ncol = ncol, nrow = nrow, labels = labels,
            font.label = list(size = 11, face = "bold", family = "sans"),
            label.x = 0, label.y = 1, hjust = -0.4, vjust = 1.3, align = "hv", ...)
}

save_fig <- function(p, file, width_mm = 180, height_mm = 100) {
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  ggsave(paste0(file, ".png"), p, width = width_mm, height = height_mm, units = "mm",
         dpi = 600, bg = "white")
  ggsave(paste0(file, ".pdf"), p, width = width_mm, height = height_mm, units = "mm",
         device = if (capabilities("cairo")) cairo_pdf else "pdf", bg = "white")
  invisible(p)
}
