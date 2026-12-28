library(ggplot2)
library(dplyr)
library(patchwork)

# ==========================================
# 1. 数据读取及变量名称调整
# ==========================================

df_php <- read.csv("03_indicator_importance_PHP.csv")
df_pph <- read.csv("03_indicator_importance_PPH.csv")

df_php <- df_php %>%
  mutate(
    Variable = dplyr::recode(
      Variable,
      Size1 = "HP_Size",
      Connectance1 = "HP_Connectance",
      Relative_Modularity1 = "HP_Modularity",
      Relative_Nestedness1 = "HP_Nestedness",
      Size2 = "PH_Size",
      Connectance2 = "PH_Connectance",
      Relative_Modularity2 = "PH_Modularity",
      Relative_Nestedness2 = "PH_Nestedness"
    )
  )

df_pph <- df_pph %>%
  mutate(
    Variable = dplyr::recode(
      Variable,
      Size1 = "PH_Size",
      Connectance1 = "PH_Connectance",
      Relative_Modularity1 = "PH_Modularity",
      Relative_Nestedness1 = "PH_Nestedness",
      Size2 = "PP_Size",
      Connectance2 = "PP_Connectance",
      Relative_Modularity2 = "PP_Modularity",
      Relative_Nestedness2 = "PP_Nestedness"
    )
  )


# ==========================================
# 2. 统一颜色和点大小范围
# ==========================================

scale_colors <- c(
  Macro      = "#477BA8",
  Meso       = "#CE766B",
  Subnetwork = "#349A83"
)

size_limits <- range(
  c(df_php$I_perc, df_pph$I_perc) / 100,
  na.rm = TRUE
)


# ==========================================
# 3. 绘图函数
# ==========================================

plot_forest <- function(data, title_name) {
  
  data <- data %>%
    mutate(
      
      # 右侧网络类型标签
      Network = paste(title_name, "networks"),
      
      Scale = factor(
        Scale,
        levels = c("Subnetwork", "Meso", "Macro")
      ),
      
      Stability = factor(
        Stability,
        levels = c(
          "Resilience",
          "Resistance",
          "Reactivity"
        )
      ),
      
      Signif = case_when(
        p < 0.001 ~ "***",
        p < 0.01  ~ "**",
        p < 0.05  ~ "*",
        p < 0.1   ~ ".",
        TRUE      ~ ""
      )
    )
  
  # 保持原有变量排序
  var_levels <- data %>%
    distinct(Variable, Scale) %>%
    arrange(Scale, desc(Variable)) %>%
    pull(Variable)
  
  data$Variable <- factor(
    data$Variable,
    levels = var_levels
  )
  
  ggplot(
    data,
    aes(
      x = Standardized_beta,
      y = Variable,
      colour = Scale
    )
  ) +
    
    # 零效应参考线
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey60",
      linewidth = 0.4
    ) +
    
    # 回归系数及变量贡献
    geom_point(
      aes(size = I_perc / 100),
      alpha = 0.85
    ) +
    
    # 显著性标记
    # 根据圆点大小微调标记高度
    geom_text(
      aes(
        label = Signif,
        vjust = ifelse(
          Signif == ".",
          -0.72,
          0.1 - 1.25 * I_perc / 100
        )
      ),
      size = 12,
      size.unit = "pt",
      colour = "black"
    ) +
    
    # 横向展示三个稳定性指标
    # 右侧竖排展示网络类型
    facet_grid(
      rows = vars(Network),
      cols = vars(Stability)
    ) +
    
    # 统一颜色
    scale_colour_manual(
      values = scale_colors,
      limits = names(scale_colors),
      name = NULL
    ) +
    
    # 统一圆点大小
    scale_size_continuous(
      limits = size_limits,
      range = c(2, 6),
      name = NULL
    ) +
    
    # 保持图例顺序
    guides(
      colour = guide_legend(order = 1),
      size = guide_legend(order = 2)
    ) +
    
    # 避免边缘圆点被裁切
    scale_x_continuous(
      expand = expansion(mult = 0.065)
    ) +
    
    # 为首行显著性标记和末行圆点预留空间
    scale_y_discrete(
      expand = expansion(add = c(0.85, 1.1))
    ) +
    
    labs(
      x = "Standardized coefficient",
      y = NULL
    ) +
    
    theme_bw(base_size = 12) +
    
    theme(
      
      # 网格线
      panel.grid.major.y = element_line(
        colour = "grey90",
        linetype = "dotted"
      ),
      
      panel.grid.minor = element_blank(),
      
      # 分面标签背景
      strip.background = element_rect(
        fill = "white",
        colour = NA
      ),
      
      # Resilience、Resistance、Reactivity
      strip.text.x = element_text(
        face = "bold",
        size = 14
      ),
      
      # PHP networks 和 PPH networks
      strip.text.y.right = element_text(
        angle = -90,
        hjust = 0.5,
        vjust = 0.5,
        face = "bold",
        size = 14,
        margin = margin(l = 5, r = 3)
      ),
      
      # 纵坐标变量名称
      axis.text.y = element_text(
        size = 12.5
      ),
      
      # 横坐标刻度
      axis.text.x = element_text(
        size = 12
      ),
      
      # 横坐标标题
      axis.title.x = element_text(
        size = 14
      ),
      
      # A、B 子图编号
      plot.tag = element_text(
        face = "bold",
        size = 16,
        hjust = 0,
        vjust = 1
      ),
      
      plot.tag.position = c(0.005, 0.995)
      
    )
}


# ==========================================
# 4. 分别绘制 PHP 和 PPH
# ==========================================

p_php <- plot_forest(df_php, "PHP") +
  labs(
    tag = "A",
    x = NULL
  )

p_pph <- plot_forest(df_pph, "PPH") +
  labs(
    tag = "B"
  )


# ==========================================
# 5. 上下拼图，共用图例
# ==========================================

final_plot <- (p_php / p_pph) +
  
  plot_layout(
    guides = "collect",
    heights = c(1, 1)
  ) &
  
  theme(
    
    legend.position = "bottom",
    
    legend.direction = "horizontal",
    
    legend.box = "horizontal",
    
    legend.title = element_text(
      size = 12
    ),
    
    legend.text = element_text(
      size = 12
    ),
    
    plot.margin = margin(
      t = 4,
      r = 4,
      b = 4,
      l = 4
    ),
    
    legend.margin = margin(
      t = 0,
      r = 0,
      b = 0,
      l = 0
    )
    
  )

final_plot


# ==========================================
# 6. 保存高清 TIFF 图片
# ==========================================

ggsave(
  filename = "figures/PHP_PPH_indicator_importance_glmm.tiff",
  plot = final_plot,
  device = ragg::agg_tiff,
  width = 242,
  height = 214,
  units = "mm",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)
