Generate_NullModel <- function(Network,nulltype){
  source("Tri_NullModel.R")
  
  NumberOfNetwork <- length(Network)
  
  cl <- makeCluster(40)
  registerDoSNOW(cl)
  
  #clusterExport(cl, c("Network", "nulltype", "Tri_NullModel"))
  
  pb <- txtProgressBar(max=NumberOfNetwork, style=3)
  progress <- function(n) setTxtProgressBar(pb, n)
  opts <- list(progress=progress)
  
  NullModel <- foreach(i =1:NumberOfNetwork, 
                           .errorhandling = "pass", 
                           .packages =c( "ILSM","igraph","vegan"),
                           .export = c("Tri_NullModel"),
                           .options.snow=opts) %dopar% {
                             set.seed(1234)
                             Tri_NullModel(Network[[i]],null_N = 1000,null_type = nulltype,sub_method= "r00")}
  
  close(pb)
  stopCluster(cl)
  return(NullModel)
}
