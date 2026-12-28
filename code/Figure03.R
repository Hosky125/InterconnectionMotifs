library(ggplot2)
library(patchwork)

Plot_Stability_Forest <- function(dat, title) {
  
  dat$Stability <- factor(dat$Stability, levels = metrics)
  dat$group <- "ns"
  dat$group[dat$Pvalue < 0.05 & dat$EffectSize > 0] <- "positive"
  dat$group[dat$Pvalue < 0.05 & dat$EffectSize < 0] <- "negative"
  dat$group <- factor(dat$group, levels = c("positive", "negative", "ns"))
  dat$row <- length(motifs) + 1 - match(dat$InterMotifID, motifs)
  
  ink <- "black"
  cols <- c(positive = "#0072B2", negative = "#D55E00", ns = "#767676")
  labels <- c("Significant Positive", "Significant Negative", "Not significant")
  
  ggplot(dat, aes(y = row)) +
    geom_vline(xintercept = c(-0.5, 0.5), colour = "#E6EBEF", linewidth = 0.18) +
    geom_vline(xintercept = 0, colour = "#516371", linewidth = 0.32, linetype = "dashed") +
    geom_segment(aes(x = CI_lower, xend = CI_upper, yend = row, colour = group),
                 linewidth = 0.39, lineend = "round", show.legend = FALSE) +
    geom_point(aes(x = EffectSize, colour = group, fill = group, shape = group),
               size = 1.95, stroke = 0.42) +
    scale_colour_manual(NULL, values = cols, labels = labels, limits = names(cols)) +
    scale_fill_manual(NULL, values = c(cols[1:2], ns = "white"),
                      labels = labels, limits = names(cols)) +
    scale_shape_manual(NULL, values = c(positive = 23, negative = 23, ns = 21),
                       labels = labels, limits = names(cols)) +
    facet_wrap(~ Stability, nrow = 1) +
    # scale_x_continuous(limits = c(-limit, limit),breaks = seq(-limit, limit, by = 0.5),
    #                    expand = expansion(mult = 0.05)) +
    scale_x_continuous(
      limits = c(-limit, limit),
      breaks = c(-0.5, 0, 0.5),
      labels = c("−0.5", "0", "0.5"),
      expand = expansion(mult = 0.05)) +
    scale_y_continuous(limits = c(0.4, length(motifs) + 0.6), expand = c(0, 0),
                       breaks = rev(seq_along(motifs)), labels = sub("^Motif", "M", motifs)) +
    labs(title = title,
         x = "Standardized coefficient", y = NULL,) +
    theme_classic(base_family = "Arial", base_size = 10) +
    theme(plot.title = element_text(hjust = 0, face = "bold", size = 14, colour = ink,
                                    margin = margin(b = 4)),
          strip.background = element_blank(),
          strip.text = element_text(face = "bold", size = 12, colour = ink,
                                    margin = margin(t = 2, b = 5)),
          axis.line.y = element_blank(), axis.ticks.y = element_blank(),
          axis.line.x = element_line(linewidth = 0.27, colour = ink),
          axis.ticks.x = element_line(linewidth = 0.25, colour = ink),
          axis.ticks.length.x = grid::unit(0.9, "mm"),
          axis.text.y = element_text(size = 10, colour = ink, margin = margin(r = 3)),
          axis.text.x = element_text(size = 10, colour = ink),
          axis.title.x = element_text(size = 12, colour = ink, margin = margin(t = 5)),
          panel.spacing.x = grid::unit(2.1, "mm"),
          plot.margin = margin(4, 5, 1, 5))
}

PHP <- read.csv("PHP/PHP_Stability_Effectsize.csv", header = TRUE, check.names = FALSE, stringsAsFactors = FALSE) 
PPH <- read.csv("PPH/PPH_Stability_Effectsize.csv", header = TRUE, check.names = FALSE, stringsAsFactors = FALSE) 

metrics <- c("Resilience", "Resistance", "Reactivity")
motifs <- sort(unique(PHP$InterMotifID))
limit <- ceiling(2 * max(abs(c(PHP$CI_lower, PHP$CI_upper,
                               PPH$CI_lower, PPH$CI_upper)))) / 2

PHP_Stability_Effectsize_plot <- Plot_Stability_Forest(PHP,"A  PHP networks")
PHP_Stability_Effectsize_plot
ggsave("figures/PHP_Effectsize_Standard.tiff", PHP_Stability_Effectsize_plot, width = 18, height = 16, units = "cm", dpi = 300, compression="lzw")

PPH_Stability_Effectsize_plot <- Plot_Stability_Forest(PPH,"B  PPH networks")
PPH_Stability_Effectsize_plot
ggsave("figures/PPH_Effectsize_Standard.tiff", PPH_Stability_Effectsize_plot, width = 18, height = 16, units = "cm", dpi = 300, compression="lzw")


# 共享模体行、横轴标题和图例。每个面板独立显示置信区间。
final_plot <- (PHP_Stability_Effectsize_plot | PPH_Stability_Effectsize_plot) +
  plot_layout(guides = "collect", axes = "collect_y", axis_titles = "collect") &
  theme(legend.position = "bottom", legend.direction = "horizontal",
        legend.text = element_text(family = "Arial", size = 10, colour = "black",
                                   margin = margin(l = 2, r = 5)),
        legend.key.spacing.x = grid::unit(2, "mm"),
        legend.key.size = grid::unit(4.5, "mm"),
        legend.box.spacing = grid::unit(1, "mm"),
        legend.margin = margin(1, 0, 3, 0))
final_plot
ggsave("figures/PHP_PPH_Stability_forest.tiff", final_plot, device = ragg::agg_tiff,
       width = 242, height = 214, units = "mm", dpi = 600, compression = "lzw", bg = "white")
