
# SCRIPT_Plot_inv_date.R" to summarize the FORGENIUS plot inventory data

library(ggplot2)
library("lubridate")
library(dplyr)
library(tidyverse)
library(dtplyr)
library(RcmdrMisc)
library(car)
library(carData)
library(sandwich)
library(readxl)
library("gridExtra")
library("cowplot")


###################################################################################################################################################################
#PART 1 DU SCRIPT: READ DATA INVENTORY IN THE PLOT + CREATION OF NEW VARIABLES: g_ha (m2)
###################################################################################################################################################################

#####################################################################################
# BE CAREFUL TO THE RADIUS OF THE PLOT (15 m in general) / 20 m in some cases 
#####################################################################################




############# POPULUS NIGRA ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Populus_nigra/SvgdeDROPBOX2fev2023/plot/inv")
#setwd("C:/Users/fljean/Dropbox/WP2/DATA/2-Curated_data/Plot/Populus nigra/inv")

data1<-read_excel("AUT00284_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data2<-read_excel("DEU00140_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data3<-read_excel("ESP00072_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data4<-read_excel("ESP00073_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data5<-read_excel("ESP00141_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data6<-read_excel("ESP00360_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data7<-read_excel("ESP00395_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data8<-read_excel("FRA00073_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data9<-read_excel("FRA00074_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data10<-read_excel("FRA00096_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data11<-read_excel("FRA00102_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data12<-read_excel("ITA00045_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data13<-read_excel("ROU00189_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data14<-read_excel("ROU00337_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data15<-read_excel("SVN00043_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")

tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12,data13,data14,data15)
data<-tot[order(tot$GCUCode),]
str(data)


############# PINUS PINASTER ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Pinus_pinaster/Svgde_DROPBOX_26nov2023/Plot_inv")

data1<-read_excel("ESP00050_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data2<-read_excel("ESP00089_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data3<-read_excel("ESP00120_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data4<-read_excel("ESP00128_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data5<-read_excel("ESP00129_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data6<-read_excel("ESP00112_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data7<-read_excel("ESP00186_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data8<-read_excel("FRA00048_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data9<-read_excel("FRA00051_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data10<-read_excel("FRA00105_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data11<-read_excel("ITA00019_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data12<-read_excel("ITA00267_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")

tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12)
data<-tot[order(tot$GCUCode),]
str(data)



############# FAGUS SYLVATICA ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Fagus_sylvatica/Svgde_Dropbox/Plot/inv")

data1<-read_excel("AUT00207_PLOT_INV_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
data2<-read_excel("DEU00071_PLOT_INV_WP2_FIELD_DATA_V4.xlsx",sheet = "CURATED_DATA",na="NA")
data3<-read_excel("ESP00179_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data4<-read_excel("ESP00225_PLOT_INV_WP2__FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data5<-read_excel("ESP00263_PLOT_INV_WP2__FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data6<-read_excel("FRA00029_PLOT_INV_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
data7<-read_excel("FRA00042_PLOT_INV_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
data8<-read_excel("FRA00045_PLOT_INV_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
data9<-read_excel("FRA00046_PLOT_INV_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
data10<-read_excel("ITA00178_PLOT_INV_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
data11<-read_excel("NOR00005_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data12<-read_excel("ROU00077_PLOT_INV_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
data13<-read_excel("ROU00467_PLOT_INV_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
data14<-read_excel("SVN00047_PLOT_INV_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
data15<-read_excel("TUR00264_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")


tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12,data13,data14,data15)
data<-tot[order(tot$GCUCode),]
str(data)

summary(data)





############# PINUS SYLVESTRIS ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Pinus_sylvestris/SvgdeDROPBOX_17janv2023/plot/inv")

data1<-read_excel("AUT00032_PLOT_INV_WP2_FIELD_DATA_V2_pjd.xlsx",sheet = "CURATED_DATA",na="NA")
data2<-read_excel("DEU00011_PLOT_INV_WP2_FIELD_DATA_V2_pjd.xlsx",sheet = "CURATED_DATA",na="NA")
data3<-read_excel("ESP00113_PLOT_INV_WP2_FIELD_DATA.xlsx",sheet = "CURATED_DATA",na="NA")
data4<-read_excel("ESP00170_PLOT_INV_WP2_FIELD_DATA.xlsx",sheet = "CURATED_DATA",na="NA")
data5<-read_excel("ESP00393_PLOT_INV_WP2_FIELD_DATA.xlsx",sheet = "CURATED_DATA",na="NA")
data6<-read_excel("FIN00001_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data7<-read_excel("FRA00097_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data8<-read_excel("FRA00101_PLOT_INV_WP2_FIELD_DATA_V2_pjd.xlsx",sheet = "CURATED_DATA",na="NA")
data9<-read_excel("GBR00001_PLOT_INV_WP2_FIELD_DATA.xlsx",sheet = "CURATED_DATA",na="NA")
data10<-read_excel("ITA00155_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data11<-read_excel("ITA00198_PLOT_INV_WP2_FIELD_DATA_V2_pjd.xlsx",sheet = "CURATED_DATA",na="NA")
data12<-read_excel("ROU00415_PLOT_INV_WP2_FIELD_DATA_V2_pjd.xlsx",sheet = "CURATED_DATA",na="NA")
data13<-read_excel("TUR00027_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data14<-read_excel("TUR00179_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")

tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12,data13,data14)
data<-tot[order(tot$GCUCode),]
str(data)

summary(data)



############# QUERCUS ROBUR ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Quercus robur/svgde_DropBox_01mars24/CURATED_DATA/Plot/Inv")

data1<-read_excel("AUT00104_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data2<-read_excel("AUT00272_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data3<-read_excel("DEU00146_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data4<-read_excel("ESP00242_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data5<-read_excel("ESP00274_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data6<-read_excel("FIN00042_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data7<-read_excel("GBR00015_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data8<-read_excel("ITA00011_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data9<-read_excel("ITA00045_QR_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data10<-read_excel("ROU00137_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data11<-read_excel("ROU00181_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data12<-read_excel("ROU00269_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data13<-read_excel("SVN00009_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")

tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12,data13)
data<-tot[order(tot$GCUCode),]
str(data)

summary(data)


############# PICEA ABIES ##############  

#To do



############# ABIES ALBA ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Abies alba/Svgde_DROPBOX_14nov2024/Inv/CURATED_DATA")

data1<-read_excel("AUT00215_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data2<-read_excel("ESP000339_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data3<-read_excel("FRA00004_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data4<-read_excel("FRA00005_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data5<-read_excel("FRA00019_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data6<-read_excel("ITA00260_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data7<-read_excel("ITA00271_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data8<-read_excel("ROU00104_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data9<-read_excel("ROU00477_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data10<-read_excel("SVN00023_PLOT_INV_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")

tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10)
data<-tot[order(tot$GCUCode),]
str(data)

summary(data)


################# NEW VARIABLES ###############################################

# dead tree (1) or not (0 = living tree)
data$dead_tree<-0
data[grep("dead",data$rmk,fixed=FALSE),]$dead_tree<-1
data[grep("stump",data$rmk,fixed=FALSE),]$dead_tree<-1


# G/HA 

# BE CAREFUL >> g/ha plot area calculation (ha) for a 15m radiius BE CAREFUL to check the radius of the plot
data$R<-15
#data$R<-ifelse(data$GCUCode%in% c("ITA00011","ITA00045","SVN00009")==TRUE,20,15) #Quercus robur
data$g_ha=(((data$cbh/100)^2)/(4*pi))/((pi*data$R^2)/10000)
str(data)






#######################################################################
#OUTPUT : compilation + calculation of G/ha per plot and per species
#######################################################################


#COMPILATION DES INVENTAIRES DE TOUTES LES GCUS par espèce



#POPULUS NIGRA

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Populus nigra")

# Compilation of plot inventory
write.table(data,"plot_inv_Populus_nigra.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")

#CACUL DU G/HA TOTAL PAR GCU toutes espèces condondus(dead/alive)
#g_ha all species dead or alive
gha_gcu<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu)=c("GCUCode","dead","g_ha")
gha_gcu<-gha_gcu[order(gha_gcu$GCUCode),]
gha_gcu
write.table(gha_gcu,"plot_inv_g_ha_perGCU_Populus_nigra.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")

#SYNTHESE DES G/HA PAR ESPECE (dead/alive) PAR GCU 
#g_ha all species dead or alive
gha_gcu_sp<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,species=data$species,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu_sp)=c("GCUCode","species","dead","g_ha")
gha_gcu_sp<-gha_gcu_sp[order(gha_gcu_sp$GCUCode,gha_gcu_sp$species,gha_gcu_sp$dead),]
gha_gcu_sp
write.table(gha_gcu_sp,"plot_inv_g_ha_per_species_perGCU_Populus_nigra.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")




#PIN MARITIME

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Pinus pinaster")

# Compilation of plot inventory
write.table(data,"plot_inv_Pinus_pinaster.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")

#CACUL DU G/HA TOTAL PAR GCU toutes espèces condondus  (dead/alive)
#g_ha all species dead or alive
gha_gcu<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu)=c("GCUCode","dead","g_ha")
gha_gcu<-gha_gcu[order(gha_gcu$GCUCode),]
gha_gcu
write.table(gha_gcu,"plot_inv_g_ha_perGCU_Pinus_pinaster.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")

#SYNTHESE DES G/HA PAR ESPECE (dead/alive) PAR GCU 
#g_ha all species dead or alive
gha_gcu_sp<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,species=data$species,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu_sp)=c("GCUCode","species","dead","g_ha")
gha_gcu_sp<-gha_gcu_sp[order(gha_gcu_sp$GCUCode,gha_gcu_sp$species,gha_gcu_sp$dead),]
gha_gcu_sp
write.table(gha_gcu_sp,"plot_inv_g_ha_per_species_perGCU_Pinus_pinaster.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")




#PIN SYLVESTRE

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Pinus sylvestris")

# Compilation of plot inventory
write.table(data,"plot_inv_Pinus_sylvestris.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")

#CACUL DU G/HA TOTAL PAR GCU toutes espèces condondus  (dead/alive)
#g_ha all species dead or alive
gha_gcu<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu)=c("GCUCode","dead","g_ha")
gha_gcu<-gha_gcu[order(gha_gcu$GCUCode),]
gha_gcu
write.table(gha_gcu,"plot_inv_g_ha_perGCU_Pinus_sylvestris.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")

#SYNTHESE DES G/HA PAR ESPECE (dead/alive) PAR GCU 
#g_ha all species dead or alive
gha_gcu_sp<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,species=data$species,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu_sp)=c("GCUCode","species","dead","g_ha")
gha_gcu_sp<-gha_gcu_sp[order(gha_gcu_sp$GCUCode,gha_gcu_sp$species,gha_gcu_sp$dead),]
gha_gcu_sp
write.table(gha_gcu_sp,"plot_inv_g_ha_per_species_perGCU_Pinus_sylvestris.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")




#FAGUS SYLVATICA

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Fagus sylvatica")

# Compilation of plot inventory
write.table(data,"plot_inv_Fagus_sylvatica.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")


data<- data[which(!is.na(data$cbh)),]

#CACUL DU G/HA TOTAL PAR GCU toutes espèces condondus  (dead/alive)
#g_ha all species dead or alive
gha_gcu<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu)=c("GCUCode","dead","g_ha")
gha_gcu<-gha_gcu[order(gha_gcu$GCUCode),]
gha_gcu
write.table(gha_gcu,"plot_inv_g_ha_perGCU_Fagus_sylvatica.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")

#SYNTHESE DES G/HA PAR ESPECE (dead/alive) PAR GCU 
#g_ha all species dead or alive
gha_gcu_sp<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,species=data$species,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu_sp)=c("GCUCode","species","dead","g_ha")
gha_gcu_sp<-gha_gcu_sp[order(gha_gcu_sp$GCUCode,gha_gcu_sp$species,gha_gcu_sp$dead),]
gha_gcu_sp
write.table(gha_gcu_sp,"plot_inv_g_ha_per_species_perGCU_Fagus_sylvatica.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")



#QUERCUS ROBUR


setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Quercus robur")

# not to take into account the g_ha for stump (case of Quercus robur)
data[grep("stump",data$rmk,fixed=FALSE),]$g_ha<-0

# Compilation of plot inventory
write.table(data,"plot_inv_Quercus_robur.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")


data<- data[which(!is.na(data$cbh)),]


#CACUL DU G/HA TOTAL PAR GCU toutes espèces condondus  (dead/alive)
#g_ha all species dead or alive

gha_gcu<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu)=c("GCUCode","dead","g_ha")
gha_gcu<-gha_gcu[order(gha_gcu$GCUCode),]
gha_gcu

write.table(gha_gcu,"plot_inv_g_ha_perGCU_Quercus_robur.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")



#SYNTHESE DES G/HA PAR ESPECE (dead/alive) PAR GCU 
#g_ha all species dead or alive

gha_gcu_sp<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,species=data$species,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu_sp)=c("GCUCode","species","dead","g_ha")
gha_gcu_sp<-gha_gcu_sp[order(gha_gcu_sp$GCUCode,gha_gcu_sp$species,gha_gcu_sp$dead),]
gha_gcu_sp

write.table(gha_gcu_sp,"plot_inv_g_ha_per_species_perGCU_Quercus_robur.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")




#ABIES ALBA


setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Abies alba")

# not to take into account the g_ha for stump
data[grep("stump",data$rmk,fixed=FALSE),]$g_ha<-0
str(data)

# Compilation of plot inventory
write.table(data,"plot_inv_Abies_alba.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")


data<- data[which(!is.na(data$cbh)),]
str(data)


#CACUL DU G/HA TOTAL PAR GCU toutes espèces condondus  (dead/alive)
#g_ha all species dead or alive

gha_gcu<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu)=c("GCUCode","dead","g_ha")
gha_gcu<-gha_gcu[order(gha_gcu$GCUCode),]
gha_gcu

write.table(gha_gcu,"plot_inv_g_ha_perGCU_Abies_alba.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")



#SYNTHESE DES G/HA PAR ESPECE (dead/alive) PAR GCU 
#g_ha all species dead or alive

gha_gcu_sp<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode,species=data$species,dead_tree=data$dead_tree),FUN=sum)
colnames(gha_gcu_sp)=c("GCUCode","species","dead","g_ha")
gha_gcu_sp<-gha_gcu_sp[order(gha_gcu_sp$GCUCode,gha_gcu_sp$species,gha_gcu_sp$dead),]
gha_gcu_sp

write.table(gha_gcu_sp,"plot_inv_g_ha_per_species_perGCU_Abies_alba.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")





##################################
# GRAPHS 
##################################

# BOX PLOT

explore<-data<- data[which(!is.na(data$cbh)),]

boxplot(explore$cbh~tolower(explore$GCUCode), xlab='', ylab="cbh", las=2, main="Abies alba",cex.axis=0.9, vertical=TRUE, col=terrain.colors(13), explore=explore)
with(explore, stripchart(explore$cbh~tolower(explore$GCUCode),vertical=TRUE, method = 'jitter', jitter=0.3, pch = 1, col = "red", add = TRUE))

# for the target species

explore<-data<- data[which(!is.na(data$cbh)&(data$species %in% c("Abies alba")=='TRUE')),]

boxplot(explore$cbh~tolower(explore$GCUCode), xlab='', ylab="cbh", las=2, main="Abies alba",cex.axis=0.9, vertical=TRUE, col=terrain.colors(13), explore=explore)
with(explore, stripchart(explore$cbh~tolower(explore$GCUCode),vertical=TRUE, method = 'jitter', jitter=0.3, pch = 1, col = "red", add = TRUE))



#PIE G/ha PER GCU (all species: alive or dead)#########################################

gha_gcu_all<-aggregate(data$g_ha, by=list(GCUCode=data$GCUCode),FUN=sum)
colnames(gha_gcu_all)=c("GCUCode","g_ha")
gha_gcu_all<-gha_gcu_all[order(gha_gcu_all$GCUCode),]
gha_gcu_all


temp1=gha_gcu
temp1<-gha_gcu[order(gha_gcu$GCUCode,gha_gcu$dead),]
str(temp1)

par(mfrow=c(2,3), mar=c(1,1,1.5,1), mgp = c(0.3, 0.5, 0),cex.lab=0.5)

# to harmonize the colour of the pie : need to have 3 values by GCU for dead = 0,1 and 2
# and need to add an obs in the file to have the same dimension of the pie per GCU i.e reference of 70 m2/ha

for (i in levels(as.factor(temp1$GCUCode)))
{
  temp2=temp1[(temp1$GCUCode==i),]
  temp0=gha_gcu_all[(gha_gcu_all$GCUCode==i),]
  
  if (nrow(temp2)==2){
    ref<-data.frame(GCUCode=c(temp2$GCUCode[1]), dead= 2,g_ha=(70-temp0$g_ha))
    temp3<-rbind(temp2,ref)
  }else{
    ref<-data.frame(GCUCode=c(temp2$GCUCode[1]), dead= 2,g_ha=(70-temp0$g_ha))
    ref2<-data.frame(GCUCode=c(temp2$GCUCode[1]), dead= 1,g_ha=0)
    temp3<-rbind(temp2,ref,ref2)
  }
  
  temp4<-temp3[order(temp3$dead),]
  
  
  
  # pie per GCU
  lbls <- ifelse((temp4$dead %in% c(2)==TRUE),"",paste(round(temp4$g_ha)))
  pie(temp4$g_ha, labels=lbls,ps=1,cex=1.2,col=c("chartreuse4","bisque4","white"),
      main=unique(temp4$GCUCode),cex.main=1.3)
  legend(x="bottomleft", legend=c("alive","dead"), cex=0.9,fill=c("chartreuse4","bisque4"))
}




