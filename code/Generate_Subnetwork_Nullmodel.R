Generate_Subnetwork_Nullmodel <- function(type = "PHP") {
  filesNames <- list.files(path = type, pattern = "\\.txt$", full.names = TRUE)
  n <- length(filesNames)/2
  
  NullModel_layer1<- vector("list", n)
  names(NullModel_layer1) <- 1:n
  NullModel_layer2<- vector("list", n)
  names(NullModel_layer2) <- 1:n
  
  for (i in 1:n) {
    layer1data <- as.matrix(read.table(filesNames[i]))
    layer1data <- ifelse(layer1data > 0, 1, 0)
    layer2data <- as.matrix(read.table(filesNames[i + n]))
    layer2data <- ifelse(layer2data > 0, 1, 0)
    
    library(vegan)
    #commsim{vegan} Null Model algorithms
    layer1data_null_envir<-nullmodel(layer1data,"quasiswap")
    layer1data_null_total<-simulate(layer1data_null_envir, nsim=1000)
    layer2data_null_envir<-nullmodel(layer2data,"quasiswap")
    layer2data_null_total<-simulate(layer2data_null_envir, nsim=1000)
    
    NullModel_layer1[[i]] <- layer1data_null_total
    NullModel_layer2[[i]] <- layer2data_null_total
  }
  NullModel <- list(NullModel_layer1,NullModel_layer2)
  return(NullModel)
}