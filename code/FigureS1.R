library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)


df_php <- read.csv("PHP/Meso_PCAVariance_PHP.csv")
df_pph <- read.csv("PPH/Meso_PCAVariance_PPH.csv")

df_php$Dataset <- "PHP"
df_pph$Dataset <- "PPH"

process_data <- function(df) {
  df <- df %>% arrange(PC)
  df$PC_Label <- paste0("PC", df$PC)
  df_final <- df[, c("Dataset", "PC_Label", "Explained")]
  return(df_final)
}

df_plot <- bind_rows(process_data(df_php), process_data(df_pph))

max_pc <- max(as.numeric(gsub("PC", "", df_plot$PC_Label)))
all_pc_levels <- paste0("PC", 1:max_pc)

df_plot$Dataset <- factor(df_plot$Dataset, levels = c("PHP", "PPH"))
df_plot$PC_Label <- factor(df_plot$PC_Label, levels = all_pc_levels)

pc_levels <- levels(df_plot$PC_Label)
n_pcs <- length(pc_levels)


highlight_n <- 5
bright_colors <- c(
  "PC1" = "#9A3B3B", # 复古深砖红
  "PC2" = "#C86B6B", # 柔和珊瑚红
  "PC3" = "#E29B9B", # 干枯玫瑰粉
  "PC4" = "#F0C4C4", # 浅樱粉
  "PC5" = "#F7E7E7"  # 极浅灰粉
)

fade_n <- n_pcs - highlight_n
if (fade_n > 0) {
  fade_colors <- colorRampPalette(c("#F7E7E7", "#FFFFFF"))(fade_n)
  names(fade_colors) <- pc_levels[(highlight_n + 1):n_pcs]
} else {
  fade_colors <- c()
}

my_custom_colors <- c(bright_colors[1:min(highlight_n, n_pcs)], fade_colors)

p <- ggplot(df_plot, aes(x = Dataset, y = Explained, fill = PC_Label)) +
  geom_col(width = 0.6, color = "white", linewidth = 0.1, 
           position = position_stack(reverse = TRUE)) +
  geom_hline(yintercept = 0.70, linetype = "dashed", color = "#3D3D3D", linewidth = 0.5) +
  annotate("text", x = 2.45, y = 0.72, label = "70% Threshold", 
           color = "#3D3D3D", size = 2, fontface = "bold", hjust = 1) +
  scale_y_continuous(labels = percent_format(), 
                     limits = c(0, 1.02),
                     expand = c(0, 0)) +
  scale_fill_manual(values = my_custom_colors) +
  labs(x = NULL, 
       y = "Cumulative Variance Explained", 
       fill = "Principal Components",
       title = "") +
  theme_classic(base_size = 8) +
  theme(legend.position = "none")
p

ggsave("figures/Stacked_Variance_All_PCs.tiff", p, width = 5, height = 8, units = "cm", dpi = 300, compression="lzw")
