Tri_NullModel <- function (trinet, null_N = 100, null_type = c("sauve", "sub_P", "sub_Q", "both_sub"), sub_method) {
  if (!null_type %in% c("sauve", "sub_P", "sub_Q", "both_sub") | length(null_type) != 1) {
    stop("Wrong input for null_type")
  }
  if (null_type %in% c("sub_P", "sub_Q", "both_sub") & missing(sub_method)) {
    stop("sub_method should be provided for subnetwork null models")
  }
  mat <- as.matrix(trinet[])
  matP <- mat[V(trinet)$level == 0, V(trinet)$level == 1]
  matQ <- mat[V(trinet)$level == 1, V(trinet)$level == 2]
  if (null_type == "sub_P") {
    nm <- vegan::nullmodel(matP, sub_method)
    null_list <- simulate(nm, nsim = null_N)
    MAT <- mat
    null_network <- apply(null_list, 3, function(x) {
      MAT[V(trinet)$level == 0, V(trinet)$level == 1] <- x
      Nnetwork <- graph_from_adjacency_matrix(MAT, mode = "upper")
      V(Nnetwork)$name <- V(trinet)$name
      V(Nnetwork)$level <- V(trinet)$level
      dd <- igraph::layout_with_sugiyama(Nnetwork, layers = igraph::V(Nnetwork)$level)$layout
      dd[order(dd[dd[, 2] == 3, 1]), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 3))
      dd[order(dd[dd[, 2] == 2, 1]) + sum(dd[, 2] == 3), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 2))
      dd[order(dd[dd[, 2] == 1, 1]) + sum(dd[, 2] == 3) + sum(dd[, 2] == 2), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 1))
      Nnetwork$layout <- dd
      return(Nnetwork)
    })
  }
  else if (null_type == "sub_Q") {
    nm <- vegan::nullmodel(matQ, sub_method)
    null_list <- simulate(nm, nsim = null_N)
    MAT <- mat
    null_network <- apply(null_list,3, function(x) {
      MAT[V(trinet)$level == 1, V(trinet)$level == 2] <- x
      Nnetwork <- graph_from_adjacency_matrix(MAT, mode = "upper")
      V(Nnetwork)$name <- V(trinet)$name
      V(Nnetwork)$level <- V(trinet)$level
      dd <- igraph::layout_with_sugiyama(Nnetwork, layers = igraph::V(Nnetwork)$level)$layout
      dd[order(dd[dd[, 2] == 3, 1]), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 3))
      dd[order(dd[dd[, 2] == 2, 1]) + sum(dd[, 2] == 3), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 2))
      dd[order(dd[dd[, 2] == 1, 1]) + sum(dd[, 2] == 3) + sum(dd[, 2] == 2), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 1))
      Nnetwork$layout <- dd
      return(Nnetwork)
    })
  }
  else if (null_type == "both_sub") {
    nm_P <- vegan::nullmodel(matP, sub_method)
    null_P_list <- simulate(nm_P, nsim = null_N)
    nm_Q <- vegan::nullmodel(matQ, sub_method)
    null_Q_list <- simulate(nm_Q, nsim = null_N)
    MAT <- mat
    null_network <- lapply(1:null_N, function(x) {
      MAT[V(trinet)$level == 0, V(trinet)$level == 1] <- null_P_list[, , x]
      MAT[V(trinet)$level == 1, V(trinet)$level == 2] <- null_Q_list[, , x]
      Nnetwork <- graph_from_adjacency_matrix(MAT, mode = "upper")
      V(Nnetwork)$name <- V(trinet)$name
      V(Nnetwork)$level <- V(trinet)$level
      dd <- igraph::layout_with_sugiyama(Nnetwork, layers = igraph::V(Nnetwork)$level)$layout
      dd[order(dd[dd[, 2] == 3, 1]), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 3))
      dd[order(dd[dd[, 2] == 2, 1]) + sum(dd[, 2] == 3), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 2))
      dd[order(dd[dd[, 2] == 1, 1]) + sum(dd[, 2] == 3) + sum(dd[, 2] == 2), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 1))
      Nnetwork$layout <- dd
      return(Nnetwork)
    })
  }
  else if (null_type == "sauve") {
    null_list1 <- lapply(1:null_N, function(x) {
      matP[, sample(1:ncol(matP))]
    })
    null_list2 <- lapply(1:null_N, function(x) {
      matQ[sample(1:nrow(matQ)), ]
    })
    MAT <- mat
    null_network <- lapply(1:null_N, function(x) {
      MAT[V(trinet)$level == 0, V(trinet)$level == 1] <- null_list1[[x]]
      MAT[V(trinet)$level == 1, V(trinet)$level == 2] <- null_list2[[x]]
      Nnetwork <- graph_from_adjacency_matrix(MAT, mode = "upper")
      V(Nnetwork)$name <- V(trinet)$name
      V(Nnetwork)$level <- V(trinet)$level
      dd <- igraph::layout_with_sugiyama(Nnetwork, layers = igraph::V(Nnetwork)$level)$layout
      dd[order(dd[dd[, 2] == 3, 1]), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 3))
      dd[order(dd[dd[, 2] == 2, 1]) + sum(dd[, 2] == 3), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 2))
      dd[order(dd[dd[, 2] == 1, 1]) + sum(dd[, 2] == 3) + sum(dd[, 2] == 2), 1] <- seq(min(dd[, 1]), max(dd[, 1]), length.out = sum(dd[, 2] == 1))
      Nnetwork$layout <- dd
      return(Nnetwork)
    })
  }
  else stop("Error: null_type is not a valid input!")
  return(null_network)
}