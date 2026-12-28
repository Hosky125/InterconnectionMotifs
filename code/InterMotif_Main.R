# ILSM包分析三分经验网络
# Plant–Herbivore/Host–Parasitoid (PHP) tripartite networks 87
# Pollinator-Plant-Herbivore (PPH) tripartite networks 45-41
#------------------------------------------------------------------------------#
# interconnection motifs
# 经验网络与零模型网络之间的互连模体的显著性分析
# 4种零模型
# (1)子网P随机化零模型
# (2)子网Q随机化零模型
# (3)双子网同步随机化零模型
# (4)互连节点交换零模型
#------------------------------------------------------------------------------#
library(ILSM)
library(dplyr)
library(tidyverse)
library(foreach)
library(doParallel)
library(doSNOW)
library(ggplot2)
library(tidyr)
#------------------------------------------------------------------------------# 
source("Generate_NullModel.R")

load("PHP/PHP_TripartiteNetworkTotal.RData")
NullModel_PHP_sauve <- Generate_NullModel(PHP_TripartiteNetworkTotal,nulltype = "sauve")
NullModel_PHP_subP <- Generate_NullModel(PHP_TripartiteNetworkTotal,nulltype = "sub_P")
NullModel_PHP_subQ <- Generate_NullModel(PHP_TripartiteNetworkTotal,nulltype = "sub_Q")
NullModel_PHP_subPQ <- Generate_NullModel(PHP_TripartiteNetworkTotal,nulltype = "both_sub")
save(NullModel_PHP_sauve,NullModel_PHP_subP,NullModel_PHP_subQ,NullModel_PHP_subPQ,
     file = "PHP/NullModel_PHP.RData")

load("PPH/PPH_TripartiteNetworkTotal.RData")
NullModel_PPH_sauve <- Generate_NullModel(PPH_TripartiteNetworkTotal,nulltype = "sauve")
NullModel_PPH_subP <- Generate_NullModel(PPH_TripartiteNetworkTotal,nulltype = "sub_P")
NullModel_PPH_subQ <- Generate_NullModel(PPH_TripartiteNetworkTotal,nulltype = "sub_Q")
NullModel_PPH_subPQ <- Generate_NullModel(PPH_TripartiteNetworkTotal,nulltype = "both_sub")
save(NullModel_PPH_sauve,NullModel_PPH_subP,NullModel_PPH_subQ,NullModel_PPH_subPQ,
     file = "PPH/NullModel_PPH.RData")
#------------------------------------------------------------------------------#
source("Calculate_InterMotif.R")

load("PHP/PHP_TripartiteNetworkTotal.RData")
Empirical_InterMotif_PHP <- Calculate_InterMotif(PHP_TripartiteNetworkTotal)
save(Empirical_InterMotif_PHP, file = "PHP/Empirical_InterMotif_PHP.RData")

load("PPH/PPH_TripartiteNetworkTotal.RData")
Empirical_InterMotif_PPH <- Calculate_InterMotif(PPH_TripartiteNetworkTotal)
save(Empirical_InterMotif_PPH, file = "PPH/Empirical_InterMotif_PPH.RData")

source("Calculate_InterMotif_FrePro.R")
PHP_InterMotif_Fre_FrePro <- Calculate_InterMotif_FrePro(Empirical_InterMotif_PHP)
PPH_InterMotif_Fre_FrePro <- Calculate_InterMotif_FrePro(Empirical_InterMotif_PPH)
save(PHP_InterMotif_Fre_FrePro, file = "PHP/PHP_InterMotif_Fre_FrePro.RData")
save(PPH_InterMotif_Fre_FrePro, file = "PPH/PPH_InterMotif_Fre_FrePro.RData")

PHP_InterMotif_Fre <- PHP_InterMotif_Fre_FrePro$InterMotif_Fre
PHP_InterMotif_FrePro <- PHP_InterMotif_Fre_FrePro$InterMotif_FrePro
PPH_InterMotif_Fre <- PPH_InterMotif_Fre_FrePro$InterMotif_Fre
PPH_InterMotif_FrePro <- PPH_InterMotif_Fre_FrePro$InterMotif_FrePro
write.csv(PHP_InterMotif_FrePro, file = "PHP/PHP_InterMotif_FrePro.csv", row.names = TRUE,fileEncoding = "UTF-8")
write.csv(PHP_InterMotif_Fre, file = "PHP/PHP_InterMotif_Fre.csv", row.names = TRUE,fileEncoding = "UTF-8")
write.csv(PPH_InterMotif_FrePro, file = "PPH/PPH_InterMotif_FrePro.csv", row.names = TRUE,fileEncoding = "UTF-8")
write.csv(PPH_InterMotif_Fre, file = "PPH/PPH_InterMotif_Fre.csv", row.names = TRUE,fileEncoding = "UTF-8")
#------------------------------------------------------------------------------#
source("Calculate_InterMotif_NullModel.R")

NullModel_intermotif_PHP_sauve <- Calculate_InterMotif_NullModel(NullModel_PHP_sauve)
NullModel_intermotif_PHP_subP <- Calculate_InterMotif_NullModel(NullModel_PHP_subP)
NullModel_intermotif_PHP_subQ <- Calculate_InterMotif_NullModel(NullModel_PHP_subQ)
NullModel_intermotif_PHP_subPQ <- Calculate_InterMotif_NullModel(NullModel_PHP_subPQ)
save(NullModel_intermotif_PHP_sauve,NullModel_intermotif_PHP_subP,
     NullModel_intermotif_PHP_subQ,NullModel_intermotif_PHP_subPQ, 
     file = "PHP/NullModel_InterMotif_PHP.RData")

NullModel_intermotif_PPH_sauve <- Calculate_InterMotif_NullModel(NullModel_PPH_sauve)
NullModel_intermotif_PPH_subP <- Calculate_InterMotif_NullModel(NullModel_PPH_subP)
NullModel_intermotif_PPH_subQ <- Calculate_InterMotif_NullModel(NullModel_PPH_subQ)
NullModel_intermotif_PPH_subPQ <- Calculate_InterMotif_NullModel(NullModel_PPH_subPQ)
save(NullModel_intermotif_PPH_sauve,NullModel_intermotif_PPH_subP,
     NullModel_intermotif_PPH_subQ,NullModel_intermotif_PPH_subPQ, 
     file = "PPH/NullModel_InterMotif_PPH.RData")
#------------------------------------------------------------------------------# 
source("Calculate_ZvaluePvalue_Total.R")
load("PHP/Empirical_InterMotif_PHP.RData")
load("PHP/NullModel_InterMotif_PHP.RData")
PHP_sauve_ZP <- Calculate_ZvaluePvalue_Total(Empirical_InterMotif_PHP,NullModel_intermotif_PHP_sauve)
PHP_subP_ZP <- Calculate_ZvaluePvalue_Total(Empirical_InterMotif_PHP,NullModel_intermotif_PHP_subP)
PHP_subQ_ZP <- Calculate_ZvaluePvalue_Total(Empirical_InterMotif_PHP,NullModel_intermotif_PHP_subQ)
PHP_subPQ_ZP <- Calculate_ZvaluePvalue_Total(Empirical_InterMotif_PHP,NullModel_intermotif_PHP_subPQ)
save(PHP_sauve_ZP,PHP_subP_ZP,PHP_subQ_ZP,PHP_subPQ_ZP, 
     file = "PHP/PHP_ZP.RData")

load("PPH/Empirical_InterMotif_PPH.RData")
load("PPH/NullModel_InterMotif_PPH.RData")
PPH_sauve_ZP <- Calculate_ZvaluePvalue_Total(Empirical_InterMotif_PPH,NullModel_intermotif_PPH_sauve)
PPH_subP_ZP <- Calculate_ZvaluePvalue_Total(Empirical_InterMotif_PPH,NullModel_intermotif_PPH_subP)
PPH_subQ_ZP <- Calculate_ZvaluePvalue_Total(Empirical_InterMotif_PPH,NullModel_intermotif_PPH_subQ)
PPH_subPQ_ZP <- Calculate_ZvaluePvalue_Total(Empirical_InterMotif_PPH,NullModel_intermotif_PPH_subPQ)
save(PPH_sauve_ZP,PPH_subP_ZP,PPH_subQ_ZP,PPH_subPQ_ZP, 
     file = "PPH/PPH_ZP.RData")
#------------------------------------------------------------------------------#
source("Figure02.R")
#------------------------------------------------------------------------------#

# load InterMotif

load("PHP/Empirical_InterMotif_PHP.RData")
load("PPH/Empirical_InterMotif_PPH.RData")
#------------------------------------------------------------------------------#
# Calculate stability
# MATLAB
PHP_Stability <- read.csv("E:/Hosky's OneDrive/OneDrive/桌面/MATLAB/Hosky/2026-InterMotif/PHP/AA_StabilityMean_AllEmpirical.csv")
PPH_Stability <- read.csv("E:/Hosky's OneDrive/OneDrive/桌面/MATLAB/Hosky/2026-InterMotif/PPH/AM_StabilityMean_AllEmpirical.csv")
PHP_Stability$Resilience <- -PHP_Stability$Resilience
PPH_Stability$Resilience <- -PPH_Stability$Resilience
save(PHP_Stability, file = "PHP/PHP_Stability.RData")
save(PPH_Stability, file = "PPH/PPH_Stability.RData")

rownames(PHP_Stability) <- paste0("Network", sprintf("%02d", 1:dim(PHP_Stability)[1]))
rownames(PPH_Stability) <- paste0("Network", sprintf("%02d", 1:dim(PPH_Stability)[1]))
write.csv(PHP_Stability, file = "PHP/PHP_Stability.csv", row.names = TRUE,fileEncoding = "UTF-8")
write.csv(PPH_Stability, file = "PPH/PPH_Stability.csv", row.names = TRUE,fileEncoding = "UTF-8")
#------------------------------------------------------------------------------#
# Calculate effect size
source("Calculate_EffectSize.R")
PHP_Resilience <- Calculate_EffectSize(Empirical_InterMotif_PHP, PHP_Stability, "Resilience")
PHP_Resistance <- Calculate_EffectSize(Empirical_InterMotif_PHP, PHP_Stability, "Resistance")
PHP_Reactivity <- Calculate_EffectSize(Empirical_InterMotif_PHP, PHP_Stability, "Reactivity")
PHP_Stability_Effectsize <- list(PHP_Resilience_Effectsize = PHP_Resilience, 
                                 PHP_Resistance_Effectsize = PHP_Resistance, 
                                 PHP_Reactivity_Effectsize = PHP_Reactivity)
save(PHP_Stability_Effectsize, file = "PHP/PHP_Stability_Effectsize.RData")
PHP_Stability_Effectsize <- rbind(PHP_Resilience,PHP_Resistance,PHP_Reactivity)
write.csv(PHP_Stability_Effectsize, file.path("PHP/PHP_Stability_Effectsize.csv"), row.names = FALSE)

PPH_Resilience <- Calculate_EffectSize(Empirical_InterMotif_PPH, PPH_Stability, "Resilience")
PPH_Resistance <- Calculate_EffectSize(Empirical_InterMotif_PPH, PPH_Stability, "Resistance")
PPH_Reactivity <- Calculate_EffectSize(Empirical_InterMotif_PPH, PPH_Stability, "Reactivity")
PPH_Stability_Effectsize <- list(PPH_Resilience_Effectsize = PPH_Resilience, 
                                 PPH_Resistance_Effectsize = PPH_Resistance, 
                                 PPH_Reactivity_Effectsize = PPH_Reactivity)
save(PPH_Stability_Effectsize, file = "PPH/PPH_Stability_Effectsize.RData")
PPH_Stability_Effectsize <- rbind(PPH_Resilience,PPH_Resistance,PPH_Reactivity)
write.csv(PPH_Stability_Effectsize, file.path("PPH/PPH_Stability_Effectsize.csv"), row.names = FALSE)
#------------------------------------------------------------------------------#
source("Figure03.R")
#------------------------------------------------------------------------------#
# Calculate Index
# Macro-scale Index 宏观尺度
# coid = Calculate correlation of degree of connector nodes, 
# cois = Calculate correlation of interaction similarity for connector nodes,
# hc = Calculate the proportion of shared node hubs that are connectors, 
# pc = Calculate participation coefficient for connector nodes,
# poc = Calculate the proportion of connector nodes in the shared set of nodes.
# Meso-scale 中尺度InterMotif
# icmotif_count = Counting the frequencies of interconnection motifs for a tripartite interaction network.
library(ILSM)
load("PHP/PHP_TripartiteNetworkTotal.RData")

COID <- lapply(PHP_TripartiteNetworkTotal, ILSM::coid)
COIS <- lapply(PHP_TripartiteNetworkTotal, ILSM::cois)
HC <- lapply(PHP_TripartiteNetworkTotal, ILSM::hc)
PC <- lapply(PHP_TripartiteNetworkTotal, ILSM::pc)
POC <- lapply(PHP_TripartiteNetworkTotal, ILSM::poc)
ICC <- lapply(PHP_TripartiteNetworkTotal, ILSM::node_icc)
Index_PHP <- list(COID = COID,COIS = COIS,HC = HC,PC = PC,POC = POC,ICC = ICC)
save(Index_PHP, file = "PHP/Index_PHP.RData")

load("PHP/Index_PHP.RData")
Macro_Micro_Data_PHP <- data.frame(
  Network = paste0("Network", sprintf("%02d", 1:length(Index_PHP$COID))),
  CoID = unlist(Index_PHP[["COID"]], use.names = FALSE),
  CoIS = unlist(Index_PHP[["COIS"]], use.names = FALSE),
  HC = unlist(Index_PHP[["HC"]], use.names = FALSE),
  PC = unlist(Index_PHP[["PC"]], use.names = FALSE),
  POC = vapply(Index_PHP[["POC"]], function(x) x[1], numeric(1)),
  Connectors = vapply(Index_PHP[["POC"]], function(x) x[2], numeric(1)),
  Shared_nodes = vapply(Index_PHP[["POC"]], function(x) x[3], numeric(1)),
  
  ICC_degree_mean = sapply(Index_PHP[["ICC"]], function(x) mean(x$interconnection_degree, na.rm = TRUE)),
  ICC_degree_median = sapply(Index_PHP[["ICC"]], function(x) median(x$interconnection_degree, na.rm = TRUE)),
  ICC_betweenness_mean = sapply(Index_PHP[["ICC"]], function(x) mean(x$interconnection_betweenness, na.rm = TRUE)),
  ICC_betweenness_median = sapply(Index_PHP[["ICC"]], function(x) median(x$interconnection_betweenness, na.rm = TRUE)),
  ICC_closeness_mean = sapply(Index_PHP[["ICC"]], function(x) mean(x$interconnection_closeness, na.rm = TRUE)),
  ICC_closeness_median = sapply(Index_PHP[["ICC"]], function(x) median(x$interconnection_closeness, na.rm = TRUE))
)
# HC is constant (all ones), and thus excluded from all regressions.
write.csv(Macro_Micro_Data_PHP, file.path("PHP/Macro_Micro_Data_PHP.csv"), row.names = FALSE)

load("PPH/PPH_TripartiteNetworkTotal.RData")
COID <- lapply(PPH_TripartiteNetworkTotal, ILSM::coid)
COIS <- lapply(PPH_TripartiteNetworkTotal, ILSM::cois)
HC <- lapply(PPH_TripartiteNetworkTotal, ILSM::hc)
PC <- lapply(PPH_TripartiteNetworkTotal, ILSM::pc)
POC <- lapply(PPH_TripartiteNetworkTotal, ILSM::poc)
ICC <- lapply(PPH_TripartiteNetworkTotal, ILSM::node_icc)
Index_PPH <- list(COID = COID,COIS = COIS,HC = HC,PC = PC,POC = POC,ICC = ICC)
save(Index_PPH, file = "PPH/Index_PPH.RData")

load("PPH/Index_PPH.RData")
Macro_Micro_Data_PPH <- data.frame(
  Network = paste0("Network", sprintf("%02d", 1:length(Index_PPH$COID))),
  CoID = unlist(Index_PPH[["COID"]], use.names = FALSE),
  CoIS = unlist(Index_PPH[["COIS"]], use.names = FALSE),
  HC = unlist(Index_PPH[["HC"]], use.names = FALSE),
  PC = unlist(Index_PPH[["PC"]], use.names = FALSE),
  POC = vapply(Index_PPH[["POC"]], function(x) x[1], numeric(1)),
  Connectors = vapply(Index_PPH[["POC"]], function(x) x[2], numeric(1)),
  Shared_nodes = vapply(Index_PPH[["POC"]], function(x) x[3], numeric(1)),
  
  ICC_degree_mean = sapply(Index_PPH[["ICC"]], function(x) mean(x$interconnection_degree, na.rm = TRUE)),
  ICC_degree_median = sapply(Index_PPH[["ICC"]], function(x) median(x$interconnection_degree, na.rm = TRUE)),
  ICC_betweenness_mean = sapply(Index_PPH[["ICC"]], function(x) mean(x$interconnection_betweenness, na.rm = TRUE)),
  ICC_betweenness_median = sapply(Index_PPH[["ICC"]], function(x) median(x$interconnection_betweenness, na.rm = TRUE)),
  ICC_closeness_mean = sapply(Index_PPH[["ICC"]], function(x) mean(x$interconnection_closeness, na.rm = TRUE)),
  ICC_closeness_median = sapply(Index_PPH[["ICC"]], function(x) median(x$interconnection_closeness, na.rm = TRUE))
)
# HC is constant (all ones), and thus excluded from all regressions.
write.csv(Macro_Micro_Data_PPH, file.path("PPH/Macro_Micro_Data_PPH.csv"), row.names = FALSE)

source("Calculate_Subnetwork_Index.R")
SubnetworkIndex_PHP <- Calculate_Subnetwork_Index(type = "PHP")
save(SubnetworkIndex_PHP, file = "PHP/SubnetworkIndex_PHP.RData")
SubnetworkIndex_PPH <- Calculate_Subnetwork_Index(type = "PPH")
save(SubnetworkIndex_PPH, file = "PPH/SubnetworkIndex_PPH.RData")
# write.csv(SubnetworkIndex_PHP, file.path("PHP/SubnetworkIndex_PHP.csv"), row.names = FALSE)
# write.csv(SubnetworkIndex_PPH, file.path("PPH/SubnetworkIndex_PPH.csv"), row.names = FALSE)

source("Generate_Subnetwork_Nullmodel.R")
Subnetwork_Nullmodel_PHP <- Generate_Subnetwork_Nullmodel(type = "PHP")
save(Subnetwork_Nullmodel_PHP, file = "PHP/Subnetwork_Nullmodel_PHP.RData")
Subnetwork_Nullmodel_PPH <- Generate_Subnetwork_Nullmodel(type = "PPH")
save(Subnetwork_Nullmodel_PPH, file = "PPH/Subnetwork_Nullmodel_PPH.RData")

source("Calculate_Subnetwork_Nullmodel_Modularity_NODF_Parallel.R")
load("PHP/Subnetwork_Nullmodel_PHP.RData")
Subnetwork_Nullmodel_Modularity_NODF_PHP <- Calculate_Subnetwork_Nullmodel_Modularity_NODF_Parallel(Subnetwork_Nullmodel_PHP, type = "PHP") # Time difference of 10.80876 days
save(Subnetwork_Nullmodel_Modularity_NODF_PHP, file = "PHP/Subnetwork_Nullmodel_Modularity_NODF_PHP_Parallel.RData")
load("PPH/Subnetwork_Nullmodel_PPH.RData")
Subnetwork_Nullmodel_Modularity_NODF_PPH <- Calculate_Subnetwork_Nullmodel_Modularity_NODF_Parallel(Subnetwork_Nullmodel_PPH, type = "PPH") # Time difference of 14.0352 hours
save(Subnetwork_Nullmodel_Modularity_NODF_PPH, file = "PPH/Subnetwork_Nullmodel_Modularity_NODF_PPH_Parallel.RData")

load("PHP/SubnetworkIndex_PHP.RData")
load("PPH/SubnetworkIndex_PPH.RData")
load("PHP/Subnetwork_Nullmodel_Modularity_NODF_PHP_Parallel.RData")
load("PPH/Subnetwork_Nullmodel_Modularity_NODF_PPH_Parallel.RData")

#  As NODF and modularity are influenced by connectance and network size, we calculated relative values as (observed− meannull)/meannull,
#  where the mean null was derived from 1000 randomized null networks. 
source("Calculate_Subnetwork_Relative_Modularity_NODF.R")
Subnetwork_Relative_Modularity_NODF_PHP <- Calculate_Subnetwork_Relative_Modularity_NODF(SubnetworkIndex_PHP,Subnetwork_Nullmodel_Modularity_NODF_PHP)
Subnetwork_Relative_Modularity_NODF_PPH <- Calculate_Subnetwork_Relative_Modularity_NODF(SubnetworkIndex_PPH,Subnetwork_Nullmodel_Modularity_NODF_PPH)
SubnetworkIndex_PHP <- cbind(SubnetworkIndex_PHP, Subnetwork_Relative_Modularity_NODF_PHP)
SubnetworkIndex_PPH <- cbind(SubnetworkIndex_PPH, Subnetwork_Relative_Modularity_NODF_PPH)
write.csv(SubnetworkIndex_PHP, file.path("PHP/SubnetworkIndex_PHP.csv"), row.names = FALSE)
write.csv(SubnetworkIndex_PPH, file.path("PPH/SubnetworkIndex_PPH.csv"), row.names = FALSE)
#------------------------------------------------------------------------------#

source("InterMotif_PCA.R")
PHP_InterMotif_PCA <- InterMotif_PCA(type = "PHP", var_threshold = 0.70)
Meso_Data_PHP <- as.data.frame(PHP_InterMotif_PCA$PCAData)
Meso_Data_PHP <- cbind(Network = row.names(Meso_Data_PHP), Meso_Data_PHP)
Stability_PHP <- read.csv("PHP/PHP_Stability.csv", header = TRUE, row.names = 1, check.names = FALSE, stringsAsFactors = FALSE) 
Stability_PHP <- Stability_PHP[PHP_InterMotif_PCA$SelectedIndex, ]
load("PHP/Index_PHP.RData")
Macro_Data_PHP <- data.frame(
  Network = paste0("Network", sprintf("%02d", 1:length(Index_PHP$COID))),
  CoID = unlist(Index_PHP[["COID"]], use.names = FALSE),
  CoIS = unlist(Index_PHP[["COIS"]], use.names = FALSE),
  PC = unlist(Index_PHP[["PC"]], use.names = FALSE),
  POC = vapply(Index_PHP[["POC"]], function(x) x[1], numeric(1)))
Macro_Data_PHP <- Macro_Data_PHP[PHP_InterMotif_PCA$SelectedIndex, ]
SubnetworkIndex_PHP <- read.csv("PHP/SubnetworkIndex_PHP.csv", header = TRUE, check.names = FALSE, stringsAsFactors = FALSE) 
SubnetworkIndex_PHP <- SubnetworkIndex_PHP[PHP_InterMotif_PCA$SelectedIndex, ]
SubnetworkIndex_PHP <- SubnetworkIndex_PHP[,c(1:2,11:12,5:6,13:14)]
# SubnetworkIndex_PHP <- SubnetworkIndex_PHP[,1:8]

PHP_Macro_Meso_Subnetwork_Data <- list(
  Macro = as.data.frame(Macro_Data_PHP[,2:5]),
  Meso  = as.data.frame(Meso_Data_PHP[,2:5]),
  Subnetwork = as.data.frame(SubnetworkIndex_PHP))
PHP_Macro_Meso_Subnetwork_Data$Full <- cbind(PHP_Macro_Meso_Subnetwork_Data$Macro,
                                             PHP_Macro_Meso_Subnetwork_Data$Meso,
                                             PHP_Macro_Meso_Subnetwork_Data$Subnetwork)


source("Analyze_Macro_Meso_Subnetwork_Stability.R")
PHP_Analyze_Macro_Meso_Micro_Stability <- Analyze_Macro_Meso_Subnetwork_Stability(type = "PHP",
                                                                                  X = PHP_Macro_Meso_Subnetwork_Data, 
                                                                                  Y = Stability_PHP)
#------------------------------------------------------------------------------#
PPH_InterMotif_PCA <- InterMotif_PCA(type = "PPH", var_threshold = 0.70)
Meso_Data_PPH <- as.data.frame(PPH_InterMotif_PCA$PCAData)
Meso_Data_PPH <- cbind(Network = row.names(Meso_Data_PPH), Meso_Data_PPH)
Stability_PPH <- read.csv("PPH/PPH_Stability.csv", header = TRUE, row.names = 1, check.names = FALSE, stringsAsFactors = FALSE) 
Stability_PPH <- Stability_PPH[PPH_InterMotif_PCA$SelectedIndex, ]
load("PPH/Index_PPH.RData")
Macro_Data_PPH <- data.frame(
  Network = paste0("Network", sprintf("%02d", 1:length(Index_PPH$COID))),
  CoID = unlist(Index_PPH[["COID"]], use.names = FALSE),
  CoIS = unlist(Index_PPH[["COIS"]], use.names = FALSE),
  PC = unlist(Index_PPH[["PC"]], use.names = FALSE),
  POC = vapply(Index_PPH[["POC"]], function(x) x[1], numeric(1)))
Macro_Data_PPH <- Macro_Data_PPH[PPH_InterMotif_PCA$SelectedIndex, ]
SubnetworkIndex_PPH <- read.csv("PPH/SubnetworkIndex_PPH.csv", header = TRUE, check.names = FALSE, stringsAsFactors = FALSE) 
SubnetworkIndex_PPH <- SubnetworkIndex_PPH[PPH_InterMotif_PCA$SelectedIndex, ]
SubnetworkIndex_PPH <- SubnetworkIndex_PPH[,c(1:2,11:12,5:6,13:14)]
# SubnetworkIndex_PPH <- SubnetworkIndex_PPH[,1:8]
PPH_Macro_Meso_Subnetwork_Data <- list(
  Macro = as.data.frame(Macro_Data_PPH[,2:5]),
  Meso  = as.data.frame(Meso_Data_PPH[,2:4]),
  Subnetwork = as.data.frame(SubnetworkIndex_PPH))
PPH_Macro_Meso_Subnetwork_Data$Full <- cbind(PPH_Macro_Meso_Subnetwork_Data$Macro,
                                             PPH_Macro_Meso_Subnetwork_Data$Meso,
                                             PPH_Macro_Meso_Subnetwork_Data$Subnetwork)


source("Analyze_Macro_Meso_Subnetwork_Stability.R")
PPH_Analyze_Macro_Meso_Micro_Stability <- Analyze_Macro_Meso_Subnetwork_Stability(type = "PPH",
                                                                                  X = PPH_Macro_Meso_Subnetwork_Data, 
                                                                                  Y = Stability_PPH)
#------------------------------------------------------------------------------#
source("Figure04.R")
source("Figure05.R")
#------------------------------------------------------------------------------#