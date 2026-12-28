Calculate_InterMotif <- function(Network){
  NumberOfNetwork <- length(Network)
  
  cl <- makeCluster(40)
  registerDoSNOW(cl)
  pb <- txtProgressBar(max=NumberOfNetwork, style=3)
  progress <- function(n) setTxtProgressBar(pb, n)
  opts <- list(progress=progress)
  
  Intermotif <- foreach(i =1:NumberOfNetwork, 
                        .errorhandling = "pass", 
                        .packages =c( "ILSM"),
                        .options.snow=opts) %dopar% {
                          a <- ILSM::icmotif_count(Network[[i]])
                          return(t(a[,2]))}
  
  close(pb)
  stopCluster(cl)
  
  Intermotif <- lapply(Intermotif, function(x) {
    if (inherits(x, c("simpleError","error", "condition" ))) {
      return(NULL)
    } else {
      return(x)
    }
  })
}