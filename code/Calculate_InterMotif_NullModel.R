Calculate_InterMotif_NullModel <- function(Network){
  NetworkTotal <- unlist(Network, recursive = FALSE)
  NumberOfNetwork <- length(NetworkTotal)
  
  cl <- makeCluster(40)
  registerDoSNOW(cl)
  pb <- txtProgressBar(max=NumberOfNetwork, style=3)
  progress <- function(n) setTxtProgressBar(pb, n)
  opts <- list(progress=progress)
  
  Intermotif <- foreach(i =1:NumberOfNetwork, 
                        .errorhandling = "pass", 
                        .packages =c( "ILSM"),
                        .options.snow=opts) %dopar% {
                          a <- ILSM::icmotif_count(NetworkTotal[[i]])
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
  
  NullModel_InterMotif <- split(Intermotif, 
                                rep(seq_along(Network),
                                    lengths(Network))) %>% 
    lapply(., function(x){list_c(x)})
}