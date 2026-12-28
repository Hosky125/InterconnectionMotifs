Calculate_EffectSize <- function(InterMotifFrequData,StabilityData,StabilityName) {
  
  InterMotifFrequ_Stability <- data.frame()
  for (NetworkID in 1:dim(StabilityData)[1]) {
    for (InterMotifID in 1:48) {
      if (is.null(InterMotifFrequData[[NetworkID]])){
        InterMotifFrequ_Stability <- rbind(InterMotifFrequ_Stability,
                                           c(Frequency = NA,
                                             FrequencyProportion = NA,
                                             NetworkID = NetworkID,
                                             InterMotifID = paste0("Motif",sprintf("%02d", InterMotifID)),
                                             StabilityData[NetworkID,]))
      } else {
        InterMotifFrequ_Stability <- rbind(InterMotifFrequ_Stability,
                                           c(Frequency = InterMotifFrequData[[NetworkID]][InterMotifID],
                                             FrequencyProportion = InterMotifFrequData[[NetworkID]][InterMotifID]/sum(InterMotifFrequData[[NetworkID]]),
                                             NetworkID = NetworkID,
                                             InterMotifID = paste0("Motif",sprintf("%02d", InterMotifID)),
                                             StabilityData[NetworkID,]))
      }
    }
  }
  
  library(broom)
  EffectSizeData <- data.frame()
  for (InterMotifID in 1:48) {
    Data <- InterMotifFrequ_Stability[which(InterMotifFrequ_Stability$InterMotifID==paste0("Motif",sprintf("%02d", InterMotifID))),]
    Data <- na.omit(Data)
    Data[c("FrequencyProportion",StabilityName)] <- lapply(Data[c("FrequencyProportion",StabilityName)], function(x) as.numeric(scale(x)))
    LModel <- lm(as.formula(paste("FrequencyProportion~", StabilityName)),data = Data)
    
    coef_table <- summary(LModel)$coefficients
    conf_int <- confint( LModel, StabilityName, level = 0.95)
    EffectSize <- coef_table[StabilityName, "Estimate"]
    Pvalue <- coef_table[StabilityName, "Pr(>|t|)"]
    SigStar <- ifelse(Pvalue < 0.001, "***",
                      ifelse(Pvalue < 0.01, "**",
                             ifelse(Pvalue < 0.05, "*",
                                    ifelse(Pvalue < 0.1, ".", " "))))
    
    EffectSizeData <- rbind(EffectSizeData,
                            data.frame(
                              InterMotifID = paste0("Motif",sprintf("%02d", InterMotifID)),
                              Stability = StabilityName,
                              EffectSize = EffectSize,
                              Pvalue = Pvalue,
                              SigStar = SigStar,
                              CI_lower = conf_int[1],
                              CI_upper = conf_int[2]))
  }
  rownames(EffectSizeData) <- NULL
  return(EffectSizeData)
}

