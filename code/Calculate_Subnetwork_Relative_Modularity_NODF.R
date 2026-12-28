Calculate_Subnetwork_Relative_Modularity_NODF <- function(rawdata,nulldata) {
  n <- length(nulldata)
  Subnetwork_Relative_Modularity_NODF <- as.data.frame(matrix(0, n, 4))
  colnames(Subnetwork_Relative_Modularity_NODF) <- c("Relative_Modularity1", "Relative_Nestedness1",
                                                     "Relative_Modularity2", "Relative_Nestedness2")
  
  for (i in 1:n) {
    #  As NODF and modularity are influenced by connectance and network size, 
    #  we calculated relative values as (observed− meannull)/meannull,
    #  where the mean null was derived from 1000 randomized null networks. 
    Subnetwork_Relative_Modularity_NODF[i, 1] <- (rawdata$Modularity1[i]-mean(nulldata[[i]]$Modularity1))/mean(nulldata[[i]]$Modularity1) # Relative_Modularity1
    Subnetwork_Relative_Modularity_NODF[i, 2] <- (rawdata$Nestedness1[i]-mean(nulldata[[i]]$Nestedness1))/mean(nulldata[[i]]$Nestedness1) # Relative_Nestedness1
    Subnetwork_Relative_Modularity_NODF[i, 3] <- (rawdata$Modularity2[i]-mean(nulldata[[i]]$Modularity2))/mean(nulldata[[i]]$Modularity2) # Relative_Modularity2
    Subnetwork_Relative_Modularity_NODF[i, 4] <- (rawdata$Nestedness2[i]-mean(nulldata[[i]]$Nestedness2))/mean(nulldata[[i]]$Nestedness2) # Relative_Nestedness2
    
  }
  return(Subnetwork_Relative_Modularity_NODF)
}