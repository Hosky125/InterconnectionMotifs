library(ggplot2)
library(dplyr)
library(patchwork)
library(scales)

# 1. 数据与显示顺序
stab_levels <- c("Resilience", "Resistance", "Reactivity")
scale_levels <- c("Macro", "Meso", "Subnetwork", "Full")

fit <- bind_rows(
  read.csv("01_model_fit_PHP.csv"),
  read.csv("01_model_fit_PPH.csv")
) %>%
  mutate(Stability = factor(Stability, levels = stab_levels),
         Scale = factor(Scale, levels = scale_levels))

delta <- bind_rows(
  read.csv("02_scale_delta_R2_PHP.csv"),
  read.csv("02_scale_delta_R2_PPH.csv")
) %>%
  mutate(
    Stability = factor(Stability, levels = stab_levels),
    Scale = factor(Scale, levels = scale_levels[1:3]),
    Signif = case_when(
      p < 0.001 ~ "***",
      p < 0.01  ~ "**",
      p < 0.05  ~ "*",
      p < 0.1   ~ ".",
      TRUE      ~ ""
    ),
    Label = trimws(paste(sprintf("%.3f", Delta_R2), Signif))
  )

# 2. 两种网络共用坐标范围与颜色
scale_colors <- c(Macro = "#477BA8", Meso = "#CE766B",
                  Subnetwork = "#349A83", Full = "#88849A")
heat_colors <- c("#F3F7FA", "#C9DEE8", "#78A6BD", "#2C5D80")
max_delta <- max(delta$Delta_R2, na.rm = TRUE)
fit_min <- min(-0.05, min(fit$Adjusted_R2, na.rm = TRUE) - 0.03)
fit_max <- max(0.85, max(fit$Adjusted_R2, na.rm = TRUE) + 0.06)
delta$TextColor <- ifelse(delta$Delta_R2 > 0.55 * max_delta, "white", "#233746")

# 220 × 175 mm 的字号统一使用 pt，热图列名单独设置，避免挤在一起。
common_theme <- theme(
  legend.position = "bottom",
  legend.title = element_text(size = 12),
  legend.text = element_text(size = 11),
  plot.tag = element_text(face = "bold", size = 14),
  plot.tag.position = c(0.005, 1),
  plot.margin = margin(9, 7, 7, 9)
)

# 3. A、C：调整后的 R²
plot_fit <- function(type, tag) {
  ggplot(filter(fit, Type == type), aes(Stability, Adjusted_R2, fill = Scale)) +
    geom_hline(yintercept = 0, linewidth = 0.35, colour = "#84919D") +
    geom_col(position = position_dodge(width = 0.78), width = 0.68) +
    scale_fill_manual(NULL, values = scale_colors, breaks = scale_levels, drop = FALSE) +
    scale_y_continuous(limits = c(fit_min, fit_max), breaks = seq(0, 0.8, 0.2),
                       expand = expansion(mult = 0)) +
    labs(x = NULL, y = expression(Adjusted~R^2), tag = tag) +
    guides(fill = guide_legend(nrow = 1, byrow = TRUE)) +
    theme_classic(base_size = 12) + common_theme +
    theme(axis.text = element_text(colour = "#354450", size = 11),
          axis.text.x = element_text(size = 12),
          axis.title = element_text(colour = "#273644", size = 13),
          legend.key = element_blank())
}

# 4. B、D：热图。按 Type 分面，右侧标签随面板自动居中
plot_delta <- function(type, tag) {
  ggplot(filter(delta, Type == type), aes(Scale, Stability, fill = Delta_R2)) +
    geom_tile(colour = "white", linewidth = 1, width = 0.96, height = 0.94) +
    geom_text(aes(label = Label, colour = TextColor), size = 11, size.unit = "pt") +
    scale_colour_identity(guide = "none") +
    scale_fill_gradientn(
      colours = heat_colors, limits = c(0, max_delta), oob = scales::squish,
      name = expression(Delta~R^2),
      guide = guide_colourbar(
        direction = "horizontal",
        theme = theme(legend.key.width = grid::unit(5.2, "cm"),
                      legend.key.height = grid::unit(0.28, "cm"),
                      legend.title.position = "top")
      )
    ) +
    scale_x_discrete(limits = scale_levels[1:3], drop = FALSE) +
    scale_y_discrete(limits = rev(stab_levels), drop = FALSE) +
    facet_grid(rows = vars(Type),
               labeller = labeller(Type = function(x) paste(x, "networks"))) +
    labs(x = NULL, y = NULL, tag = tag) +
    theme_minimal(base_size = 12) + common_theme +
    theme(
      panel.grid = element_blank(),
      axis.text = element_text(colour = "#354450", size = 12),
      axis.text.x = element_text(size = 11),
      axis.title = element_blank(),
      strip.background = element_blank(),
      strip.text.y.right = element_text(
        angle = -90, hjust = 0.5, vjust = 0.5,
        size = 13, face = "bold", colour = "#273644",
        margin = margin(l = 4, r = 2)
      )
    )
}

# 5. 分列合并图例
p1_a <- plot_fit("PHP", "A")
p1_b <- plot_delta("PHP", "B")
p1_c <- plot_fit("PPH", "C")
p1_d <- plot_delta("PPH", "D")

left_col <- (p1_a / p1_c) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom")
right_col <- (p1_b / p1_d) + plot_layout(guides = "collect") &
  theme(legend.position = "bottom")
final_plot <- (left_col | right_col) + plot_layout(widths = c(1.6, 1))
if (interactive()) print(final_plot)


ggsave(
  filename = "figures/Figure3_adjusted_R2.tif",
  plot = final_plot,
  device = ragg::agg_tiff,
  width = 220,
  height = 175,
  units = "mm",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)
