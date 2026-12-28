library(ggplot2)
library(patchwork)

summarize_motif_significance <- function(model_list) {
  counts <- do.call(rbind, lapply(names(model_list), function(m) {
    d <- model_list[[m]]
    do.call(rbind, lapply(split(d, d$motif), function(x) {
      valid <- is.finite(x$p_value)
      sig <- valid & x$p_value < 0.05
      z <- x$test_z[sig]
      data.frame(
        model = m, 
        motif = sub("^m", "M", x$motif[1]),
        tested = sum(valid), 
        above = sum(z > 0), 
        below = sum(z < 0),
        ns = sum(valid & !sig), 
        percent = 100 * sum(sig) / sum(valid))
    }))
  }))
  rownames(counts) <- NULL
  counts
}

Plot_NullModel_Circular <- function(d, type, tag) {
  ink <- "#203343"
  pal <- c(above = "#0072B2", below = "#D55E00", ns = "#DCE3E8")
  motifs <- sort(unique(d$motif))
  rings <- unique(d$model)
  gap <- 66
  step <- (360 - gap) / length(motifs)
  angle <- gap / 2 + (seq_along(motifs) - 0.5) * step
  base <- 16.65 + (seq_along(rings) - 1) * 9.25
  max_n <- max(d$tested)
  bar_h <- 3.5  # 每幅图用各自的网络数作满刻度，四个环在 A、B 中对齐
  d$a <- angle[match(d$motif, motifs)]
  d$r <- base[match(d$model, rings)]
  
  xy <- function(a, r) data.frame(x = r * sin(a * pi / 180), y = r * cos(a * pi / 180))
  readable <- function(a) ifelse(a > 180, 270 - a, 90 - a)
  bars <- do.call(rbind, lapply(seq_len(nrow(d)), function(i) {
    v <- unlist(d[i, names(pal)])
    ends <- d$r[i] + c(0, cumsum(v)) * bar_h / max_n
    a <- d$a[i] + seq(-0.40, 0.40, length.out = 9) * step
    do.call(rbind, lapply(which(v > 0), function(j) {
      data.frame(xy(c(a, rev(a)), rep(ends[c(j, j + 1)], each = length(a))),
                 id = paste(i, j), result = names(pal)[j])
    }))
  }))
  arcs <- do.call(rbind, lapply(base, function(r)
    data.frame(xy(seq(gap / 2, 360 - gap / 2, length.out = 500), r), ring = r)))
  pct <- data.frame(xy(d$a, d$r + 6.375), angle = readable(d$a),
                    label = sprintf("%.1f", d$percent))
  ids <- data.frame(xy(angle, 57.15), angle = readable(angle),
                    label = sub("^Motif", "M", motifs))
  labels <- data.frame(model = rings, xy(gap / 2, base + bar_h / 2))
  tick_r <- rep(base, each = 2) + c(0, bar_h)
  ticks <- data.frame(xy(gap / 2, tick_r), label = rep(c(0, max_n), length(base)))
  ticks$x <- ticks$x - rep(c(1.35, 0.5), length(base))
  ticks$y <- ticks$y + rep(c(-1.15, 1.15), length(base))
  axes <- data.frame(xy(gap / 2, base), end = xy(gap / 2, base + bar_h))
  
  ggplot() +
    geom_polygon(data = bars, aes(x, y, group = id, fill = result), colour = NA) +
    geom_path(data = arcs, aes(x, y, group = ring), linewidth = 0.17, colour = "#98AAB6") +
    geom_segment(data = axes, aes(x, y, xend = end.x, yend = end.y),
                 colour = "#728795", linewidth = 0.22) +
    geom_text(data = ticks, aes(x, y, label = label), hjust = 1,
              family = "Arial", size = 7, size.unit = "pt", colour = "#455D6D") +
    geom_segment(data = labels[-1, ], aes(x = -x, xend = -10.4, y = y, yend = y),
                 linewidth = 0.16, colour = "#A8B7C1") +
    geom_text(data = labels, aes(0, y, label = model), fontface = "bold",
              family = "Arial", size = 7.6, size.unit = "pt", colour = ink) +
    geom_text(data = pct, aes(x, y, angle = angle, label = label),
              family = "Arial", size = 7.2, size.unit = "pt", colour = ink) +
    geom_text(data = ids, aes(x, y, angle = angle, label = label), fontface = "bold",
              family = "Arial", size = 8.2, size.unit = "pt", colour = ink) +
    annotate("text", x = 0, y = 2.2, label = paste0(type," networks"), family = "Arial", fontface = "bold",
             size = 12, size.unit = "pt", colour = ink) +
    scale_fill_manual(NULL, values = pal, limits = names(pal),
                      labels = c("Significant Overrepresented", "Significant Underrepresented", "Not significant"),
                      guide = guide_legend(nrow = 1)) +
    coord_fixed(xlim = c(-60.5, 60.5), ylim = c(-60.5, 52), expand = FALSE) +
    labs(tag = tag) +
    theme_void(base_family = "Arial") +
    theme(plot.tag = element_text(face = "bold", size = 14, colour = ink),
          plot.tag.position = c(0.045, 0.95), plot.margin = margin(0, 0, 0, 0))
}

load("PHP/PHP_ZP.RData")
models <- list("Subnetwork P" = PHP_subP_ZP, "Subnetwork Q" = PHP_subQ_ZP,
               "Subnetworks" = PHP_subPQ_ZP, "Connector" = PHP_sauve_ZP)
counts <- summarize_motif_significance(models)
PHP_circular <- Plot_NullModel_Circular(counts,type = "PHP", "A")
PHP_circular

# 计算每种零模型下48种互连模体的平均显著偏离比例
model_order <- names(models)
Table_S1 <- data.frame(
  Null_model = model_order,
  
  PHP = sapply(model_order, function(m) {
    mean(counts$percent[counts$model == m])
  }),
  row.names = NULL
)

load("PPH/PPH_ZP.RData")
models <- list("Subnetwork P" = PPH_subP_ZP, "Subnetwork Q" = PPH_subQ_ZP,
               "Subnetworks" = PPH_subPQ_ZP, "Connector" = PPH_sauve_ZP)
counts <- summarize_motif_significance(models)
PPH_circular <- Plot_NullModel_Circular(counts,type = "PPH", "B")
PPH_circular


Table_S1 <- data.frame(
  Table_S1,
  PPH = sapply(model_order, function(m) {
    mean(counts$percent[counts$model == m])
  }),
  row.names = NULL
)
Table_S1[, 2:3] <- round(Table_S1[, 2:3], 1)


# ggsave("figures/PHP_NullModel.tiff", PHP_circular, width = 180, height = 199, units = "mm", dpi = 300, compression="lzw")
# ggsave("figures/PPH_NullModel.tiff", PPH_circular, width = 180, height = 199, units = "mm", dpi = 300, compression="lzw")

combine_panels <- function(ncol) {
  wrap_plots(PHP_circular, PPH_circular, ncol = ncol, guides = "collect") &
    theme(legend.position = "bottom", legend.direction = "horizontal",
          legend.text = element_text(family = "Arial", size = 9, colour = "#203343"),
          legend.key.size = grid::unit(4, "mm"), legend.box.spacing = grid::unit(1.5, "mm"),
          legend.margin = margin(0, 0, 0, 0), legend.box.margin = margin(0, 0, 2, 0))
}

horizontal <- combine_panels(ncol = 2)  # A 在左，B 在右
horizontal
ggsave("figures/PPH_PHP_NullModel_horizontal.tiff", horizontal, device = ragg::agg_tiff, bg = "white",
       width = 242, height = 121, units = "mm", dpi = 600, compression = "lzw")