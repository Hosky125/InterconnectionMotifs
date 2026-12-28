Analyze_Macro_Meso_Subnetwork_Stability <- function(type, X, Y) {
  
  model_results <- data.frame()
  scale_results <- data.frame()
  indicator_results <- data.frame()
  
  glmm_hp_data_all <- data.frame()
  for (response in colnames(Y)) {
    y <- Y[[response]]
    fits <- list()
    
    for (model in names(X)) {
      fits[[model]] <- lm(y ~ ., data = data.frame(y = y, X[[model]]))
      z <- summary(fits[[model]])
      model_results <- rbind(model_results, 
                             data.frame(Type = type, 
                                        Stability = response, 
                                        Scale = model, 
                                        R2 = z$r.squared, 
                                        Adjusted_R2 = z$adj.r.squared))
    }
    
    for (scale_name in c("Macro", "Meso", "Subnetwork")) {
      others <- setdiff(c("Macro", "Meso", "Subnetwork"), scale_name)
      reduced <- lm(y ~ ., data = data.frame(y = y, do.call(cbind, X[others])))
      delta <- summary(fits$Full)$r.squared - summary(reduced)$r.squared
      scale_results <- rbind(scale_results, 
                             data.frame(Type = type, 
                                        Stability = response, 
                                        Scale = scale_name,
                                        Delta_R2 = delta,
                                        Partial_R2 = delta / (1 - summary(reduced)$r.squared),
                                        p = anova(reduced, fits$Full)$`Pr(>F)`[2]))
    }
    
    all_x <- X$Full
    beta <- coef(lm(as.numeric(scale(y)) ~ ., data = as.data.frame(scale(all_x))))[-1]
    for (j in seq_len(ncol(all_x))) {
      reduced <- lm(y ~ ., data = data.frame(y = y, all_x[, -j, drop = FALSE]))
      contribution <- summary(fits$Full)$r.squared - summary(reduced)$r.squared
      group <- if (j <= ncol(X$Macro)) "Macro" else
        if (j <= ncol(X$Macro) + ncol(X$Meso)) "Meso" else "Subnetwork"
      indicator_results <- rbind(indicator_results, 
                                 data.frame(Type = type, 
                                            Stability = response, 
                                            Scale = group,
                                            Variable = names(all_x)[j], 
                                            Delta_R2 = contribution,
                                            Standardized_beta = unname(beta[j]),
                                            p = anova(reduced, fits$Full)$`Pr(>F)`[2]))
    }
    library(glmm.hp)
    glmm_hp_data <- glmm.hp(fits$Full, iv = NULL, type = "R2")
    glmm_hp_data_all <- rbind(glmm_hp_data_all,glmm_hp_data$hierarchical.partitioning)
    
    # model_summary <- summary(fits$Full)
    # p_values <- model_summary$coefficients[, "Pr(>|t|)"][-1]
    
  }
  indicator_results <- cbind(indicator_results,glmm_hp_data_all)
  
  # p.adjust, FDR correction
  scale_results$p_FDR <- p.adjust(scale_results$p, "BH")
  indicator_results$p_FDR <- p.adjust(indicator_results$p, "BH")
  
  write.csv(model_results, paste0("01_model_fit_",type,".csv"), row.names = FALSE)
  write.csv(scale_results, paste0("02_scale_delta_R2_",type,".csv"), row.names = FALSE)
  write.csv(indicator_results, paste0("03_indicator_importance_",type,".csv"), row.names = FALSE)
  
  return(list(
    model_results = model_results,
    scale_results = scale_results,
    indicator_results = indicator_results
  ))
}