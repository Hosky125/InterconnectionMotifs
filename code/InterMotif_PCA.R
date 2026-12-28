InterMotif_PCA <- function(type, var_threshold = 0.70) {
  InterMotif_FrePro <- t(as.matrix(read.csv(paste0(type,'/',type, "_InterMotif_FrePro.csv"), 
                                            row.names = 1, check.names = FALSE)))
  Macro_Micro_Data <- read.csv(paste0(type,'/',"Macro_Micro_Data_", type, ".csv"),
                               row.names = 1, check.names = FALSE)
  selected_index <- complete.cases(InterMotif_FrePro) & 
    rowSums(InterMotif_FrePro, na.rm = TRUE) > 0 & complete.cases(Macro_Micro_Data)
  InterMotif_FrePro <- InterMotif_FrePro[selected_index,]
  
  # Meso-scale: Hellinger PCA
  InterMotif_FrePro_Hellinger <- sqrt(InterMotif_FrePro)
  PCA_res <- prcomp(InterMotif_FrePro_Hellinger, center = TRUE, scale. = FALSE)
  Proportion_of_Variance <- PCA_res$sdev^2 / sum(PCA_res$sdev^2)
  Chosen_PCA_axes <- which(cumsum(Proportion_of_Variance) >= var_threshold)[1]
  
  PCAData <- PCA_res$x[, seq_len(Chosen_PCA_axes), drop = FALSE]
  colnames(PCAData) <- paste0("Meso_PC", seq_len(Chosen_PCA_axes))
  
  loadings <- PCA_res$rotation[, seq_len(Chosen_PCA_axes), drop = FALSE]
  colnames(loadings) <- colnames(PCAData)
  
  #PCAData <- data.frame(Network = rownames(PCAData), PCAData)
  loadings <- data.frame(Motif = rownames(loadings), loadings)
  pca_var <- data.frame(
    PC = seq_along(Proportion_of_Variance),
    Explained = Proportion_of_Variance, 
    Cumulative = cumsum(Proportion_of_Variance)
  )
  
  write.csv(data.frame(Network = rownames(PCAData), PCAData),  file = paste0(type,"/Meso_PCAData_",type,".csv"),     row.names = FALSE)
  write.csv(loadings, file = paste0(type,"/Meso_PCALoadings_",type,".csv"), row.names = FALSE)
  write.csv(pca_var,  file = paste0(type,"/Meso_PCAVariance_",type,".csv"), row.names = FALSE)
  
  return(list(
    PCAModel = PCA_res,
    PCAData = PCAData,
    PCAVariance = pca_var,
    PCALoadings = loadings,
    PCANAxes = Chosen_PCA_axes,
    SelectedIndex = selected_index
  ))
}