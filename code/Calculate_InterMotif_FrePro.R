Calculate_InterMotif_FrePro <- function(data) {
  n_networks <- length(data)
  # raw_list <- lapply(data, function(x) as.numeric(x))
  raw_list <- lapply(data, function(x) {
    if (is.null(x)) {
      rep(NA_real_, 48) 
    } else {
      as.numeric(x)
    }
  })
  
  InterMotif_Fre <- do.call(rbind, raw_list)
  InterMotif_FrePro <- InterMotif_Fre / rowSums(InterMotif_Fre)
  
  motif_names <- paste0("Motif", sprintf("%02d", 1:48))
  colnames(InterMotif_Fre)    <- motif_names
  colnames(InterMotif_FrePro) <- motif_names
  
  network_names <- paste0("Network", sprintf("%02d", 1:n_networks))
  rownames(InterMotif_Fre)    <- network_names
  rownames(InterMotif_FrePro) <- network_names
  
  InterMotif_Fre    <- data.frame(t(InterMotif_Fre), check.names = FALSE)
  InterMotif_FrePro <- data.frame(t(InterMotif_FrePro), check.names = FALSE)

  return(list(
    InterMotif_Fre = InterMotif_Fre,
    InterMotif_FrePro = InterMotif_FrePro
  ))
}