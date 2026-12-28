Calculate_ZvaluePvalue_Total <- function(Empirical_InterMotif, NullModel_InterMotif) {
  library(dplyr)
  library(tidyverse)
  Calculate_ZvaluePvalue <- function(Empirical_value, NullModel_value) {
    if (sd(NullModel_value, na.rm = TRUE) == 0) {
      z <- (Empirical_value - mean(NullModel_value, na.rm = TRUE))  # 标准差为0时不除
      pless <- sum(Empirical_value >= NullModel_value, na.rm = TRUE) + 1
      pmore <- sum(Empirical_value <= NullModel_value, na.rm = TRUE) + 1
      p <- 2 * min(pless, pmore)
      p <- min(1, p / (length(NullModel_value) + 1))
      if (Empirical_value == 0 & z == 0) {
        z <- NA
        p <- NA
      }
    } else {
      z <- (Empirical_value - mean(NullModel_value, na.rm = TRUE)) / sd(NullModel_value, na.rm = TRUE)
      pless <- sum(Empirical_value >= NullModel_value, na.rm = TRUE) + 1
      pmore <- sum(Empirical_value <= NullModel_value, na.rm = TRUE) + 1
      p <- 2 * min(pless, pmore)
      p <- min(1, p / (length(NullModel_value) + 1))
    }
    return(c(z = z, p = p))
  }
  
  ZvaluePvalue_Total <- list()
  Number <- length(NullModel_InterMotif)
  for (i in 1:Number) {
    if (!is.null(Empirical_InterMotif[[i]]) & !is.null(NullModel_InterMotif[[i]])) {
      ZvaluePvalue_Total[[i]] <- lapply(as.list(1:48), function(x) {
        Calculate_ZvaluePvalue(Empirical_InterMotif[[i]][x],NullModel_InterMotif[[i]][,x]) %>% t()}) %>%
        list_c() %>% 
        as.data.frame() %>%
        mutate(motif = paste0("motif",sprintf("%02d", 1:48)),network = rep(paste0("network_id",i),48))
    }
  }
  ZvaluePvalue_Total <- list_c(ZvaluePvalue_Total)
  colnames(ZvaluePvalue_Total)[1:2] <- c("test_z","p_value")
  return(ZvaluePvalue_Total)
}