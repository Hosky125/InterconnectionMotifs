#------------------------------------------------------------------------------#
#Data process-PHP:Plant–Herbivore/Host–Parasitoid (PHP) tripartite networks 87
#------------------------------------------------------------------------------#
PHP_Total<-read.csv("PHP/Plant_host_parasitoids.csv",header = TRUE)

Txt_name_PlantHerbivore<-paste0("PHP/PlantHerbivore_",formatC(1:length(unique(PHP_Total$network_number)), flag = '0', width = 2),".txt")
Txt_name_HostParasitoid<-paste0("PHP/HostParasitoid_",formatC(1:length(unique(PHP_Total$network_number)), flag = '0', width = 2),".txt")
#------------------------------------------------------------------------------#
for (network_number in 1:length(unique(PHP_Total$network_number))) {
  PHP<-PHP_Total[which(PHP_Total$network_number==network_number),]
  
  #预处理，变量名统一赋名：host-ho;plant-pl;parasitoids-pa
  Host_name<-unique(PHP$host)
  Host_name_new<-paste0("ho.",c(1:length(Host_name)))
  
  Plant_name<-unique(PHP$plant)
  if (length(which(Plant_name==""))==0){
    Plant_name<-Plant_name
  }else{
    Plant_name<-Plant_name[-which(Plant_name=="")]
  }
  Plant_name_new<-paste0("pl.",c(1:length(Plant_name)))
  
  Parasitoid_name<-unique(PHP$parasitoid)
  if (length(which(Parasitoid_name==""))==0){
    Parasitoid_name<-Parasitoid_name
  }else{
    Parasitoid_name<-Parasitoid_name[-which(Parasitoid_name=="")]
  }
  Parasitoid_name_new<-paste0("pa.",c(1:length(Parasitoid_name)))
  
  
  for (i in 1:length(Host_name)) {
    PHP[which(PHP$host==Host_name[i]),2]<-Host_name_new[i]
  }
  
  for (i in 1:length(Plant_name)) {
    PHP[which(PHP$plant==Plant_name[i]),1]<-Plant_name_new[i]
  }
  
  for (i in 1:length(Parasitoid_name)) {
    PHP[which(PHP$parasitoid==Parasitoid_name[i]),3]<-Parasitoid_name_new[i]
  }
  #----------------------------------------------------------------------------#
  #构造空数据集
  if (length(which(PHP$plant==""))==0){
    PlantHerbivore<-PHP[,c(2,1)]
    PlantHerbivore_unique<-unique(PHP[,c(2,1)])
    PlantHerbivore_dataframe<-as.data.frame(matrix(0,nrow = length(unique(PlantHerbivore_unique$host)),
                                                   ncol = length(unique(PlantHerbivore_unique$plant))))
    colnames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$plant)
    rownames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$host)
  }else{
    PlantHerbivore<-PHP[,c(2,1)]
    PlantHerbivore_unique<-unique(PHP[-which(PHP$plant==""),c(2,1)])
    PlantHerbivore_dataframe<-as.data.frame(matrix(0,nrow = length(unique(PlantHerbivore_unique$host)),
                                                   ncol = length(unique(PlantHerbivore_unique$plant))))
    colnames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$plant)
    rownames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$host)
  }
  
  if (length(which(PHP$parasitoid==""))==0){
    HostParasitoid<-PHP[,c(2,3)]
    HostParasitoid_unique<-unique(PHP[,c(2,3)])
    HostParasitoid_dataframe<-as.data.frame(matrix(0,nrow = length(unique(HostParasitoid_unique$host)),
                                                   ncol = length(unique(HostParasitoid_unique$parasitoid))))
    colnames(HostParasitoid_dataframe)<-unique(HostParasitoid_unique$parasitoid)
    rownames(HostParasitoid_dataframe)<-unique(HostParasitoid_unique$host)
    
  }else{
    HostParasitoid<-PHP[,c(2,3)]
    HostParasitoid_unique<-unique(PHP[-which(PHP$parasitoid==""),c(2,3)])
    HostParasitoid_dataframe<-as.data.frame(matrix(0,nrow = length(unique(HostParasitoid_unique$host)),
                                                   ncol = length(unique(HostParasitoid_unique$parasitoid))))
    colnames(HostParasitoid_dataframe)<-unique(HostParasitoid_unique$parasitoid)
    rownames(HostParasitoid_dataframe)<-unique(HostParasitoid_unique$host)
    
  }
  #----------------------------------------------------------------------------#
  #空数据集填充
  for (i in 1:length(PlantHerbivore_unique$plant)) {
    Frequency<-length(which(PlantHerbivore$host==PlantHerbivore_unique[i,1] & PlantHerbivore$plant==PlantHerbivore_unique[i,2]))
    PlantHerbivore_dataframe[PlantHerbivore_unique[i,1],PlantHerbivore_unique[i,2]]<-Frequency
  }
  
  for (i in 1:length(HostParasitoid_unique$parasitoid)) {
    Frequency<-length(which(HostParasitoid$host==HostParasitoid_unique[i,1] & HostParasitoid$parasitoid==HostParasitoid_unique[i,2]))
    HostParasitoid_dataframe[HostParasitoid_unique[i,1],HostParasitoid_unique[i,2]]<-Frequency
  }
  
  #画二分网络查看数据是否合适
  # library(bipartite)
  # plotweb(data.matrix(PlantHerbivore_dataframe),method="normal",empty=FALSE)#higher trophic level species (columns)-pollinator(传粉)-herbivore(食草) and lower trophic level species (rows)-plant
  # plotweb(data.matrix(HostParasitoid_dataframe),method="normal",empty=FALSE)
  # 
  # #visweb(data.matrix(PlantHerbivore_dataframe),clear=FALSE)
  # visweb(data.matrix(PlantHerbivore_dataframe),type="none",clear=FALSE)
  # #visweb(data.matrix(HostParasitoid_dataframe),clear=FALSE)
  # visweb(data.matrix(HostParasitoid_dataframe),type="none",clear=FALSE)
  
  #----------------------------------------------------------------------------#
  #写出矩阵格式的数据
  write.table (PlantHerbivore_dataframe, file =Txt_name_PlantHerbivore[network_number], sep =" ", row.names =TRUE, col.names =TRUE, quote =TRUE)
  write.table (HostParasitoid_dataframe, file =Txt_name_HostParasitoid[network_number], sep =" ", row.names =TRUE, col.names =TRUE, quote =TRUE)
}
#------------------------------------------------------------------------------#
# load data
# PHP:Plant–Herbivore/Host–Parasitoid (PHP) tripartite networks 87
PHP_Total<-read.csv("PHP/Plant_host_parasitoids.csv",header = TRUE)
Txt_name_PlantHerbivore<-paste0("PHP/PlantHerbivore_",formatC(1:length(unique(PHP_Total$network_number)), flag = '0', width = 2),".txt")
Txt_name_HostParasitoid<-paste0("PHP/HostParasitoid_",formatC(1:length(unique(PHP_Total$network_number)), flag = '0', width = 2),".txt")

PHP_TripartiteNetworkTotal <- list()
for (network_number in 1:length(unique(PHP_Total$network_number))) {
  PlantHerbivore <- read.table(file = Txt_name_PlantHerbivore[network_number],
                               sep = " ",            # 空格分隔
                               header = TRUE,        # 第一行为列名
                               row.names = 1,        # 第一列为行名
                               stringsAsFactors = FALSE)
  PlantHerbivore <- as.matrix(PlantHerbivore)
  
  HostParasitoid <- read.table(file = Txt_name_HostParasitoid[network_number],
                               sep = " ",            # 空格分隔
                               header = TRUE,        # 第一行为列名
                               row.names = 1,        # 第一列为行名
                               stringsAsFactors = FALSE)
  HostParasitoid <- as.matrix(HostParasitoid)
  
  library(ILSM)
  TripartiteNetwork <- trigraph_from_mat(PlantHerbivore, HostParasitoid, weighted = FALSE)
  PHP_TripartiteNetworkTotal <- append(PHP_TripartiteNetworkTotal, list(TripartiteNetwork))
}
save(PHP_TripartiteNetworkTotal, file = "PHP/PHP_TripartiteNetworkTotal.RData")
# load("PHP/PHP_TripartiteNetworkTotal.RData")
#------------------------------------------------------------------------------#





#------------------------------------------------------------------------------#
#Data process-PPH:Pollinator-Plant-Herbivore (PPH) tripartite networks 45
#------------------------------------------------------------------------------#
PPH_Total<-read.csv("PPH/pollinator_plant_herbivore.csv",header = TRUE)

PPH_Total[which(PPH_Total$herbivore=="ge.48" & PPH_Total$network_number==5),3]<-"he.59"
PPH_Total[which(PPH_Total$herbivore=="pl.15" & PPH_Total$network_number==7),3]<-"he.73"

Txt_name_PollinatorPlant<-paste0("PPH/PollinatorPlant_",formatC(1:length(unique(PPH_Total$network_number)), flag = '0', width = 2),".txt")
Txt_name_PlantHerbivore<-paste0("PPH/PlantHerbivore_",formatC(1:length(unique(PPH_Total$network_number)), flag = '0', width = 2),".txt")
#------------------------------------------------------------------------------#
for (network_number in 1:17) {
  PPH<-PPH_Total[which(PPH_Total$network_number==network_number),]
  #----------------------------------------------------------------------------#
  #构造空数据集
  if (length(which(PPH$pollinator==""))==0){
    PollinatorPlant<-PPH[,c(2,1)]
    PollinatorPlant_unique<-unique(PPH[,c(2,1)])
    PollinatorPlant_dataframe<-as.data.frame(matrix(0,nrow = length(unique(PollinatorPlant_unique$plant)),
                                                    ncol = length(unique(PollinatorPlant_unique$pollinator))))
    colnames(PollinatorPlant_dataframe)<-unique(PollinatorPlant_unique$pollinator)
    rownames(PollinatorPlant_dataframe)<-unique(PollinatorPlant_unique$plant)
    
  }else{
    PollinatorPlant<-PPH[,c(2,1)]
    PollinatorPlant_unique<-unique(PPH[-which(PPH$pollinator==""),c(2,1)])
    PollinatorPlant_dataframe<-as.data.frame(matrix(0,nrow = length(unique(PollinatorPlant_unique$plant)),
                                                    ncol = length(unique(PollinatorPlant_unique$pollinator))))
    colnames(PollinatorPlant_dataframe)<-unique(PollinatorPlant_unique$pollinator)
    rownames(PollinatorPlant_dataframe)<-unique(PollinatorPlant_unique$plant)
    
  }
  
  if (length(which(PPH$herbivore==""))==0){
    PlantHerbivore<-PPH[,c(2,3)]
    PlantHerbivore_unique<-unique(PPH[,c(2,3)])
    PlantHerbivore_dataframe<-as.data.frame(matrix(0,nrow = length(unique(PlantHerbivore_unique$plant)),
                                                   ncol = length(unique(PlantHerbivore_unique$herbivore))))
    colnames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$herbivore)
    rownames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$plant)
    
  }else{
    PlantHerbivore<-PPH[,c(2,3)]
    PlantHerbivore_unique<-unique(PPH[-which(PPH$herbivore==""),c(2,3)])
    PlantHerbivore_dataframe<-as.data.frame(matrix(0,nrow = length(unique(PlantHerbivore_unique$plant)),
                                                   ncol = length(unique(PlantHerbivore_unique$herbivore))))
    colnames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$herbivore)
    rownames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$plant)
    
  }
  #----------------------------------------------------------------------------#
  #空数据集填充
  for (i in 1:length(PollinatorPlant_unique$pollinator)) {
    Frequency<-length(which(PollinatorPlant$plant==PollinatorPlant_unique[i,1] & PollinatorPlant$pollinator==PollinatorPlant_unique[i,2]))
    PollinatorPlant_dataframe[PollinatorPlant_unique[i,1],PollinatorPlant_unique[i,2]]<-Frequency
  }
  
  for (i in 1:length(PlantHerbivore_unique$herbivore)) {
    Frequency<-length(which(PlantHerbivore$plant==PlantHerbivore_unique[i,1] & PlantHerbivore$herbivore==PlantHerbivore_unique[i,2]))
    PlantHerbivore_dataframe[PlantHerbivore_unique[i,1],PlantHerbivore_unique[i,2]]<-Frequency
  }
  
  #画二分网络查看数据是否合适
  # library(bipartite)
  # plotweb(data.matrix(PollinatorPlant_dataframe),method="normal",empty=FALSE)#higher trophic level species (columns)-pollinator(传粉)-herbivore(食草) and lower trophic level species (rows)-plant
  # plotweb(data.matrix(PlantHerbivore_dataframe),method="normal",empty=FALSE)
  # 
  # #visweb(data.matrix(PollinatorPlant_dataframe),clear=FALSE)
  # visweb(data.matrix(PollinatorPlant_dataframe),type="none",clear=FALSE)
  # #visweb(data.matrix(PlantHerbivore_dataframe),clear=FALSE)
  # visweb(data.matrix(PlantHerbivore_dataframe),type="none",clear=FALSE)
  
  #----------------------------------------------------------------------------#
  #写出矩阵格式的数据
  write.table (PollinatorPlant_dataframe, file =Txt_name_PollinatorPlant[network_number], sep =" ", row.names =TRUE, col.names =TRUE, quote =TRUE)
  write.table (PlantHerbivore_dataframe, file =Txt_name_PlantHerbivore[network_number], sep =" ", row.names =TRUE, col.names =TRUE, quote =TRUE)
}

#------------------------------------------------------------------------------#
for (network_number in 18:length(unique(PPH_Total$network_number))) {
  PPH<-PPH_Total[which(PPH_Total$network_number==network_number),]
  
  #预处理，变量名统一赋名：plant-pl;pollinator-po;herbivore-he
  Plant_name<-unique(PPH$plant)
  Plant_name_new<-paste0("pl.",c(1:length(Plant_name)))
  
  Pollinator_name<-unique(PPH$pollinator)
  if (length(which(Pollinator_name==""))==0){
    Pollinator_name<-Pollinator_name
  }else{
    Pollinator_name<-Pollinator_name[-which(Pollinator_name=="")]
  }
  Pollinator_name_new<-paste0("po.",c(1:length(Pollinator_name)))
  
  Herbivore_name<-unique(PPH$herbivore)
  if (length(which(Herbivore_name==""))==0){
    Herbivore_name<-Herbivore_name
  }else{
    Herbivore_name<-Herbivore_name[-which(Herbivore_name=="")]
  }
  Herbivore_name_new<-paste0("he.",c(1:length(Herbivore_name)))
  
  
  for (i in 1:length(Plant_name)) {
    PPH[which(PPH$plant==Plant_name[i]),2]<-Plant_name_new[i]
  }
  
  for (i in 1:length(Pollinator_name)) {
    PPH[which(PPH$pollinator==Pollinator_name[i]),1]<-Pollinator_name_new[i]
  }
  
  for (i in 1:length(Herbivore_name)) {
    PPH[which(PPH$herbivore==Herbivore_name[i]),3]<-Herbivore_name_new[i]
  }
  #----------------------------------------------------------------------------#
  #构造空数据集
  if (length(which(PPH$pollinator==""))==0){
    PollinatorPlant<-PPH[,c(2,1)]
    PollinatorPlant_unique<-unique(PPH[,c(2,1)])
    PollinatorPlant_dataframe<-as.data.frame(matrix(0,nrow = length(unique(PollinatorPlant_unique$plant)),
                                                    ncol = length(unique(PollinatorPlant_unique$pollinator))))
    colnames(PollinatorPlant_dataframe)<-unique(PollinatorPlant_unique$pollinator)
    rownames(PollinatorPlant_dataframe)<-unique(PollinatorPlant_unique$plant)
    
  }else{
    PollinatorPlant<-PPH[,c(2,1)]
    PollinatorPlant_unique<-unique(PPH[-which(PPH$pollinator==""),c(2,1)])
    PollinatorPlant_dataframe<-as.data.frame(matrix(0,nrow = length(unique(PollinatorPlant_unique$plant)),
                                                    ncol = length(unique(PollinatorPlant_unique$pollinator))))
    colnames(PollinatorPlant_dataframe)<-unique(PollinatorPlant_unique$pollinator)
    rownames(PollinatorPlant_dataframe)<-unique(PollinatorPlant_unique$plant)
    
  }
  
  if (length(which(PPH$herbivore==""))==0){
    PlantHerbivore<-PPH[,c(2,3)]
    PlantHerbivore_unique<-unique(PPH[,c(2,3)])
    PlantHerbivore_dataframe<-as.data.frame(matrix(0,nrow = length(unique(PlantHerbivore_unique$plant)),
                                                   ncol = length(unique(PlantHerbivore_unique$herbivore))))
    colnames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$herbivore)
    rownames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$plant)
    
  }else{
    PlantHerbivore<-PPH[,c(2,3)]
    PlantHerbivore_unique<-unique(PPH[-which(PPH$herbivore==""),c(2,3)])
    PlantHerbivore_dataframe<-as.data.frame(matrix(0,nrow = length(unique(PlantHerbivore_unique$plant)),
                                                   ncol = length(unique(PlantHerbivore_unique$herbivore))))
    colnames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$herbivore)
    rownames(PlantHerbivore_dataframe)<-unique(PlantHerbivore_unique$plant)
    
  }
  #----------------------------------------------------------------------------#
  #空数据集填充
  for (i in 1:length(PollinatorPlant_unique$pollinator)) {
    Frequency<-length(which(PollinatorPlant$plant==PollinatorPlant_unique[i,1] & PollinatorPlant$pollinator==PollinatorPlant_unique[i,2]))
    PollinatorPlant_dataframe[PollinatorPlant_unique[i,1],PollinatorPlant_unique[i,2]]<-Frequency
  }
  
  for (i in 1:length(PlantHerbivore_unique$herbivore)) {
    Frequency<-length(which(PlantHerbivore$plant==PlantHerbivore_unique[i,1] & PlantHerbivore$herbivore==PlantHerbivore_unique[i,2]))
    PlantHerbivore_dataframe[PlantHerbivore_unique[i,1],PlantHerbivore_unique[i,2]]<-Frequency
  }
  
  #画二分网络查看数据是否合适
  # library(bipartite)
  # plotweb(data.matrix(PollinatorPlant_dataframe),method="normal",empty=FALSE)#higher trophic level species (columns)-pollinator(传粉)-herbivore(食草) and lower trophic level species (rows)-plant
  # plotweb(data.matrix(PlantHerbivore_dataframe),method="normal",empty=FALSE)
  # 
  # #visweb(data.matrix(PollinatorPlant_dataframe),clear=FALSE)
  # visweb(data.matrix(PollinatorPlant_dataframe),type="none",clear=FALSE)
  # #visweb(data.matrix(PlantHerbivore_dataframe),clear=FALSE)
  # visweb(data.matrix(PlantHerbivore_dataframe),type="none",clear=FALSE)
  
  #----------------------------------------------------------------------------#
  #写出矩阵格式的数据
  write.table (PollinatorPlant_dataframe, file =Txt_name_PollinatorPlant[network_number], sep =" ", row.names =TRUE, col.names =TRUE, quote =TRUE)
  write.table (PlantHerbivore_dataframe, file =Txt_name_PlantHerbivore[network_number], sep =" ", row.names =TRUE, col.names =TRUE, quote =TRUE)
}
#------------------------------------------------------------------------------#
# PPH:Pollinator-Plant-Herbivore (PPH) tripartite networks 45
PPH_Total<-read.csv("PPH/pollinator_plant_herbivore.csv",header = TRUE)
Txt_name_PollinatorPlant<-paste0("PPH/PollinatorPlant_",formatC(1:length(unique(PPH_Total$network_number)), flag = '0', width = 2),".txt")
Txt_name_PlantHerbivore<-paste0("PPH/PlantHerbivore_",formatC(1:length(unique(PPH_Total$network_number)), flag = '0', width = 2),".txt")

PPH_TripartiteNetworkTotal <- list()
for (network_number in 1:length(unique(PPH_Total$network_number))) {
  PollinatorPlant <- read.table(file = Txt_name_PollinatorPlant[network_number],
                                sep = " ",            # 空格分隔
                                header = TRUE,        # 第一行为列名
                                row.names = 1,        # 第一列为行名
                                stringsAsFactors = FALSE)
  PollinatorPlant <- as.matrix(PollinatorPlant)
  
  PlantHerbivore <- read.table(file = Txt_name_PlantHerbivore[network_number],
                               sep = " ",            # 空格分隔
                               header = TRUE,        # 第一行为列名
                               row.names = 1,        # 第一列为行名
                               stringsAsFactors = FALSE)
  PlantHerbivore <- as.matrix(PlantHerbivore)
  
  library(ILSM)
  TripartiteNetwork <- trigraph_from_mat(PollinatorPlant, PlantHerbivore, weighted = FALSE)
  PPH_TripartiteNetworkTotal <- append(PPH_TripartiteNetworkTotal, list(TripartiteNetwork))
}
save(PPH_TripartiteNetworkTotal, file = "PPH/PPH_TripartiteNetworkTotal.RData")
# load("PPH/PPH_TripartiteNetworkTotal.RData")