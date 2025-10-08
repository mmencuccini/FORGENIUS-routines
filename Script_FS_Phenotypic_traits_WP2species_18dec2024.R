
#Script_FS_Phenotypic_traits_WP2species_4march2024.R" to check the FORGENIUS WP2 field data, to summarize and making graphs at FS tree level


library(ggplot2)
library(gplots)
library("lubridate")
library(dplyr)
library(tidyverse)
library(dtplyr)
library(RcmdrMisc)
library(car)
library(carData)
library(sandwich)
library(readxl)


###################################################################################################################################################################
#PART 1 DU SCRIPT: READ DATA
###################################################################################################################################################################
# 
# 
# 
# ############# POPULUS NIGRA ##############  
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Populus_nigra/SvgdeDROPBOX2fev2023")
# #setwd("C:/Users/fljean/Dropbox/WP2/DATA/2-Curated_data/FS-trees/Populus nigra")
# 
# data1<-read_excel("AUT00284_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data2<-read_excel("DEU00140_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data3<-read_excel("ESP00072_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data4<-read_excel("ESP00073_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data5<-read_excel("ESP00141_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data6<-read_excel("ESP00360_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data7<-read_excel("ESP00395_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data8<-read_excel("FRA00073_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data9<-read_excel("FRA00074_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data10<-read_excel("FRA00096_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data11<-read_excel("FRA00102_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data12<-read_excel("ITA00045_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data13<-read_excel("ROU00189_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data14<-read_excel("ROU00337_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data15<-read_excel("SVN00043_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# 
# tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12,data13,data14,data15)
# data<-tot[order(tot$country,tot$GCUCode,tot$type,tot$TreeCode),]
# str(data)
# #bark_lg estimated with Pinus sylvestris value because bark_lg no measured in the field
# data$bark_lg=10/100*data$core_lg
# str(data)
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Populus nigra")
# write.table(data,"field_data_Populus_nigra__FS_GS_28nov2023.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
# 
# FS<-data[data$type=="FS",]
# str(FS)
# write.table(FS,"field_data_Populus_nigra_FS_28nov2023.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
# 
# 
# 
# 
# ######## PINUS PINASTER ############## 
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Pinus_pinaster/Svgde_DROPBOX_26nov2023/FS_GS")
# #setwd("C:/Users/fljean/Dropbox/WP2/DATA/2-Curated_data/FS-trees/Pinus pinaster")
# 
#   data1<-read_excel("ITA00267_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data1)
#   data2<-read_excel("ITA00019_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data2)
#   data3<-read_excel("ESP00120_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data3)
#   data4<-read_excel("FRA00105_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data4)
#   data5<-read_excel("ESP00050_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data5)
#   data6<-read_excel("FRA00051_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data6)
#   data7<-read_excel("FRA00048_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data7)
#   data8<-read_excel("ESP00186_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data8)
#   data9<-read_excel("ESP00129_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data9)
#   data10<-read_excel("ESP00128_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data10)
#   data11<-read_excel("ESP00112_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data11)
#   data12<-read_excel("ESP00089_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   str(data12)
#   
# tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12)
# data<-tot[order(tot$country,tot$GCUCode,tot$type,tot$TreeCode),]
# str(data)
# 
# #bark_lg estimated with Pinus pinaster core_lg value because bark_lg no measured in the field
# data$bark_lg=7/100*data$core_lg
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Pinus pinaster")
# write.table(data,"field_data_Pinus_pinaster_FS_GS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#   
# FS<-data[data$type=="FS",]
# str(FS)
# write.table(FS,"field_data_Pinus_pinaster_FS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#   
# 
#   
# ######### FAGUS SYLVATICA ############# 
#   
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Fagus_sylvatica/Svgde_Dropbox/FS_GS")
# #setwd("C:/Users/fljean/Dropbox/WP2/DATA/2-Curated_data/FS-trees/Fagus sylvatica")
# 
#   data1<-read_excel("AUT00207_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   data2<-read_excel("DEU00071_FS_GS_WP2_FIELD_DATA_V4.xlsx",sheet = "CURATED_DATA",na="NA")
#   data3<-read_excel("ESP00179_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
#   data4<-read_excel("ESP00225_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
#   data5<-read_excel("ESP00263_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
#   data6<-read_excel("FRA00029_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
#   data7<-read_excel("FRA00042_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   data8<-read_excel("FRA00045_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
#   data9<-read_excel("FRA00046_FS_GS_WP2_FIELD_DATA_V6.xlsx",sheet = "CURATED_DATA",na="NA")
#   data10<-read_excel("ITA00178_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
#   data11<-read_excel("NOR00005_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
#   data12<-read_excel("ROU00077_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
#   data13<-read_excel("ROU00467_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
#   data14<-read_excel("SVN00047_FS_GS_WP2_FIELD_DATA_V4.xlsx",sheet = "CURATED_DATA",na="NA")
#   data15<-read_excel("TUR00264_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
# 
# tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12,data13,data14,data15)
# str(tot)
# data<-tot[order(tot$country,tot$GCUCode,tot$type,tot$TreeCode),]
# str(data)
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Fagus sylvatica")
# 
# write.table(data,"field_data_Fagus_sylvatica_FS_GS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
# 
# FS<-data[data$type=="FS",]
# str(FS)
# write.table(FS,"field_data_Fagus_sylvatica_FS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
# 
# 
# 
# 
# ###### PINUS SYLVESTRIS ############# 
# 
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Pinus_sylvestris/SvgdeDROPBOX_17janv2023")
# #setwd("C:/Users/fljean/Dropbox/WP2/DATA/2-Curated_data/FS-trees/Pinus sylvestris")
# 
# data1<-read_excel("AUT00032_FS_GS_WP2_FIELD_DATA_V5.xlsx",sheet = "CURATED_DATA",na="NA")
# data2<-read_excel("DEU00011_FS_GS_WP2_FIELD_DATA_V4.xlsx",sheet = "CURATED_DATA",na="NA")
# data3<-read_excel("ESP00113_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
# data4<-read_excel("ESP00170_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
# data5<-read_excel("ESP00393_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
# data6<-read_excel("FIN00001_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
# data7<-read_excel("FRA00097_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
# data8<-read_excel("FRA00101_FS_GS_WP2_FIELD_DATA_V4.xlsx",sheet = "CURATED_DATA",na="NA")
# data9<-read_excel("GBR00001_FS_GS_WP2_FIELD_DATA_V4.xlsx",sheet = "CURATED_DATA",na="NA")
# data10<-read_excel("ITA00155_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data11<-read_excel("ITA00198_FS_GS_WP2_FIELD_DATA_V5.xlsx",sheet = "CURATED_DATA",na="NA")
# data12<-read_excel("ROU00415_FS_GS_WP2_FIELD_DATA_V4.xlsx",sheet = "CURATED_DATA",na="NA")
# data13<-read_excel("TUR00027_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data14<-read_excel("TUR00179_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# 
# tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12,data13,data14)
# data<-tot[order(tot$country,tot$GCUCode,tot$type,tot$TreeCode),]
# str(data)
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Pinus sylvestris")
# write.table(data,"field_data_Pinus_sylvestris_FS_GS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
# 
# FS<-data[data$type=="FS",]
# write.table(FS,"field_data_Pinus_sylvestris_FS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
# 
# 
# 
# 
# 
# 
# ############# QUERCUS ROBUR ##############  
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Quercus robur/svgde_DropBox_01mars24/CURATED_DATA/FS")
# 
# data1<-read_excel("AUT00104_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data2<-read_excel("AUT00272_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data3<-read_excel("DEU00146_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data4<-read_excel("ESP00242_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data5<-read_excel("ESP00274_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data6<-read_excel("FIN00042_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data7<-read_excel("GBR00015_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data8<-read_excel("ITA00011_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data9<-read_excel("ITA00045_QR_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data10<-read_excel("ROU00137_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data11<-read_excel("ROU00181_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data12<-read_excel("ROU00269_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data13<-read_excel("SVN00009_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# 
# tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12,data13)
# tot<-tot[order(tot$country,tot$GCUCode,tot$type,tot$id),]
# str(tot)
# 
# # reading the Frederic LAGANE'file (PHENOBOIS platform) for CoreYear
# age<-read_excel("WP2_WP3_Quercus_core_identification_From_Frederic_LAGANE.xlsx",sheet = "identifiant_WP3_WP2_cores_R",na="NA")
# age<-age[order(age$id),c("id","CoreYear")]
# str(age)
# 
# data<-merge(tot,age,by="id",all=TRUE)
# str(data)
# 
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Quercus robur")
# write.table(data,"field_data_Quercus_robur_FS_GS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
# 
# FS<-data[data$type=="FS",]
# write.table(FS,"field_data_Quercus_robur_FS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
# 
# 
# 
# 
# 
# 
# ############# PICEA ABIES ##############  
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Picea abies/Svgde_DropBox_15mars2024/FS/CURATED_DATA")
# 
# data1<-read_excel("AUT00032_FS_GS_WP2_FIELD_DATA_V4.xlsx",sheet = "CURATED_DATA",na="NA")
# data2<-read_excel("BIH00016_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data3<-read_excel("DEU00103_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data4<-read_excel("DEU00152_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data5<-read_excel("FIN00045_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data6<-read_excel("FRA00083_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data7<-read_excel("FRA00092_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# data8<-read_excel("ITA00014_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data9<-read_excel("LTU00120_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data10<-read_excel("ROU00058_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data11<-read_excel("ROU00415_PA_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
# data12<-read_excel("SVN00002_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
# 
# tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10,data11,data12)
# tot<-tot[order(tot$country,tot$GCUCode,tot$type,tot$id),]
# str(tot)
# 
# # reading the Frederic LAGANE'file (PHENOBOIS platform) for CoreYear
# age<-read_excel("WP2_WP3_Picea_abies_core_identification_From_Frederic_LAGANE_V1.xlsx",sheet = "identifiant_WP3_WP2_cores_R",na="NA")
# age<-age[order(age$id),c("id","CoreYear")]
# str(age)
# 
# data<-merge(tot,age,by="id",all=TRUE)
# str(data)
# 
# 
# setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Picea abies")
# write.table(data,"field_data_Picea_abies_FS_GS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
# 
# FS<-data[data$type=="FS",]
# write.table(FS,"field_data_Picea_abies_FS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
# 
# 
# 
# 



############ ABIES ALBA ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Abies alba/Svgde_DROPBOX_14nov2024/FS_GS/CURATED_DATA")

data1<-read_excel("AUT00215_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
data2<-read_excel("ESP00339_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
data3<-read_excel("FRA00004_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
data4<-read_excel("FRA00005_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
data5<-read_excel("FRA00019_FS_GS_WP2_FIELD_DATA_V2.xlsx",sheet = "CURATED_DATA",na="NA")
data6<-read_excel("ITA00260_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data7<-read_excel("ITA00271_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")
data8<-read_excel("ROU00104_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
data9<-read_excel("ROU00477_FS_GS_WP2_FIELD_DATA_V3.xlsx",sheet = "CURATED_DATA",na="NA")
data10<-read_excel("SVN00023_FS_GS_WP2_FIELD_DATA_V1.xlsx",sheet = "CURATED_DATA",na="NA")


tot<-bind_rows(data1,data2,data3,data4,data5,data6,data7,data8,data9,data10)
tot<-tot[order(tot$country,tot$GCUCode,tot$type,tot$TreeCode),]
str(tot)


# reading the Frederic LAGANE'file (PHENOBOIS platform) for CoreYear
setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP3/DT284 FORGENIUS")
age<-read_excel("Donnees épaisseurs DT284_V2.xlsx",sheet = "from Fredo with year",na="NA")
str(age)
age<-age[order(age$id),c("id","CoreYear","Flag")]
str(age)

data<-merge(tot,age,by="id",all=TRUE)
str(data)

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Abies alba")
write.table(data,"field_data_Abies_alba_FS_GS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")

FS<-data[data$type=="FS",]
write.table(FS,"field_data_Abies_alba_FS.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")





#################################################################################################################
# #PART 2 DU SCRIPT: CREATION OF NEW VARIABLES + GRAPHS TO CHECK DATA
#################################################################################################################


###################################
# NEW VARIABLES
###################################

# new variables: crow area (m2), crown vol (m3), sapwood area (cm2) ...
data$CrownArea=((data$n_crown+data$s_crown)/2)*((data$e_crown+data$w_crown)/2)*pi #ellipse
# BE CAREFUL formula to see with scientists
#data$CrownVol=4/3*data$CrownArea*(data$ht-data$hbc)/2 #ellipsoide for broadleaves ?
data$CrownVol=1/3*data$CrownArea*(data$ht-data$hbc) # cone for  gymnosperms ?
data$lg_crown=data$ht-data$hbc
#data$percent_bark=(data$bark_lg/(data$core_lg+data$bark_lg))*100

# Sapwood area calculation (en  cm2) measured on the core and weighted by cbh

#sapwood area measured on the core
data$SapAreaCore=(pi*(data$core_lg)^2)-(pi*(data$core_lg-data$sap_lg)^2)
data$TotalAreaCore=pi*((data$core_lg+data$bark_lg)^2)

#calculation of sapwood area weighted by cbh
#total area calculated with cbh
data$TotalAreaCbh=data$cbh^2/(4* pi)
data$SapAreaWeighted=(data$SapAreaCore*data$TotalAreaCbh)/data$TotalAreaCore
data$ratio_sapwood=(data$SapAreaWeighted/  data$TotalAreaCbh)*100

# Plot to take a look at core_lg // cbh

data$c_estimated=2*pi*(data$core_lg+data$bark_lg)

plot(data$cbh,data$c_estimated,trace.label = NULL, panel.first = grid(),
     #xlim=c(0,350),ylim=c(0,350),
     xlab="cbh", ylab="c_estimated",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1.5, main="cbh compare to c with core", cex=1)
text(data$cbh,data$c_estimated,data$id, cex=0.5, pos=1, col="black")
abline(1,1, col="grey")


data$age=2023-data$CoreYear
flag<-data[which(is.na(data$Flag)=="FALSE"),]
str(flag)

summary(data)



#################################################################################################################
# #PART 3 DU SCRIPT: GRAPHS TO CHECK DATA
#################################################################################################################


# ht f(cbh)

plot(data$cbh,data$ht,trace.label = NULL, xlab="cbh", ylab="ht",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,#xlim=c(0,350),ylim=c(0,50),
     las=1, tck=0.01, cex.axis=1.5, main="", cex=1)
text(data$cbh,data$ht,data$id, cex=0.5, pos=1, col="black")


for (i in levels(as.factor(data$GCUCode)))  
{
  temp=data[(data$GCUCode==i),]
  plot(temp$cbh,temp$ht,col="green",pch=16,main=paste("GCUCode: ",unique(temp$GCUCode)),xlab="cbh", ylab="ht",cex.lab=1.4,xlim=c(0,400),ylim=c(0,50))
  text(temp$cbh,temp$ht,temp$id, cex=0.5, pos=1, col="black")
}


#hbc f(ht)

plot(data$ht,data$hbc,trace.label = NULL, xlab="ht", ylab="hbc",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,#xlim=c(0,45),ylim=c(0,45),
     las=1, tck=0.01, cex.axis=1.5, main="", cex=1)
text(data$ht,data$hbc,data$id, cex=0.5, pos=1, col="black")

plot(data$ht,data$ht-data$hbc,trace.label = NULL, xlab="ht", ylab="ht-hbc",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,#xlim=c(0,45),ylim=c(0,45),
     las=1, tck=0.01, cex.axis=1.5, main="", cex=1)
text(data$ht,data$ht-data$hbc,data$id, cex=0.5, pos=1, col="black")

for (i in levels(as.factor(data$GCUCode)))  
{
  temp=data[(data$GCUCode==i),]
  plot(temp$ht,temp$hbc,col="green",pch=16,main=paste("GCUCode: ",unique(temp$GCUCode)),xlab="ht", ylab="hbc",cex.lab=1.4, xlim=c(10,50),ylim=c(0,30))
  text(temp$ht,temp$hbc,temp$id, cex=0.5, pos=1, col="black")
}


plot(data$cbh,data$ht-data$hbc,trace.label = NULL, xlab="cbh", ylab="ht-hbc",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1.5, main="", cex=1)
text(data$cbh,data$ht-data$hbc,data$id, cex=0.5, pos=1, col="black")



# age f(ht)

plot(y=data$age,x=data$ht,trace.label = NULL, xlab="ht", ylab="age",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,#xlim=c(0,45),ylim=c(0,45),
     las=1, tck=0.01, cex.axis=1.5, main="", cex=1)
text(data$ht,data$age,data$id, cex=0.5, pos=1, col="black")
points(y=flag$age,x=flag$ht,pch=20, col="red")


plot(y=data$cbh,x=data$age,trace.label = NULL, xlab="age", ylab="cbh",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,#xlim=c(0,45),ylim=c(0,45),
     las=1, tck=0.01, cex.axis=1.5, main="", cex=1)
text(data$age,data$cbh,data$id, cex=0.5, pos=1, col="black")
points(y=flag$cbh,x=flag$age,pch=20, col="red")

plot(y=data$age,x=data$core_lg,trace.label = NULL, xlab="core_lg", ylab="age",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,#xlim=c(0,45),ylim=c(0,45),
     las=1, tck=0.01, cex.axis=1.5, main="", cex=1)
text(data$core_lg,data$age,data$id, cex=0.5, pos=1, col="black")
points(y=flag$age,x=flag$core_lg,pch=20, col="red")


for (i in levels(as.factor(data$GCUCode)))  
{
  temp=data[(data$GCUCode==i),]
  plot(x=temp$cbh,y=temp$age,col="green",pch=16,main=paste("GCUCode: ",unique(temp$GCUCode)),xlab="cbh", ylab="age",cex.lab=1.4, xlim=c(0,400),ylim=c(0,300))
  text(temp$cbh,temp$age,temp$id, cex=0.5, pos=1, col="black")
  points(x=temp[which(is.na(temp$Flag)=="FALSE"),]$cbh,y=temp[which(is.na(temp$Flag)=="FALSE"),]$age,pch=20, col="red")
}

explore<-data[which(!is.na(data$age)),]
boxplot(explore$age~tolower(explore$GCUCode), xlab='', ylab="age", las=2, main="Abies alba",cex.axis=0.9, vertical=TRUE, col=terrain.colors(13), explore=explore)
with(explore, stripchart(explore$age~tolower(explore$GCUCode),vertical=TRUE, method = 'jitter', jitter=0.3, pch = 1, col = "red", add = TRUE))


#age checking with new variables

plot(data$CoreYear,data$SapAreaWeighted,trace.label = NULL, panel.first = grid(),
     xlab="Core Year", ylab="sapwood area weighted by cbh (cm2)",cex.lab=1,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1, main=" ", cex=1)
text(data$CoreYear,data$SapAreaWeighted,data$id, cex=0.5, pos=1, col="black")

plot(data$age,data$SapAreaWeighted,trace.label = NULL, panel.first = grid(),
     xlab="age", ylab="sapwood area weighted by cbh (cm2)",cex.lab=1,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1, main=" ", cex=1)
text(data$age,data$SapAreaWeighted,data$id, cex=0.5, pos=1, col="black")




#sap_lg ft(core_lg)

# flag (red dot) when data$sap_lg_reading=="no"

plot(x=data$core_lg,y=data$sap_lg,trace.label = NULL, xlab="core_lg", ylab="sap_lg",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1.5, main="check", cex=1)
text(data$core_lg,data$sap_lg,data$id, cex=0.5, pos=1, col="black")
points(x=data[which(data$sap_lg_reading=="no"),]$core_lg,y=data[which(data$sap_lg_reading=="no"),]$sap_lg,pch=20, col="red")

plot(data$core_lg,data$bark_lg,trace.label = NULL, xlab="core_lg", ylab="bark_lg",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1.5, main="check", cex=1)
text(data$core_lg,data$bark_lg,data$id, cex=0.5, pos=1, col="black")

plot(data$TotalAreaCore,data$SapAreaCore,trace.label = NULL, panel.first = grid(),
     xlab="Total Area from core measurement (cm2)", ylab="sapwood area from core measurements (cm2)",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1, main="", cex=1)
text(data$TotalAreaCore,data$SapAreaCore,data$id, cex=0.5, pos=1, col="black")

plot(data$TotalAreaCbh,data$SapAreaWeighted,trace.label = NULL, panel.first = grid(),
     xlab="Total Area from cbh measurement (cm2)", ylab="sapwood area from core measurements weighted by cbh values (cm2) ",cex.lab=1,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1, main="", cex=1)
text(data$TotalAreaCbh,data$SapAreaWeighted,data$id, cex=0.5, pos=1, col="black")

plot(data$CrownArea,data$SapAreaWeighted,trace.label = NULL, panel.first = grid(),
     xlab="Crown area (m2)", ylab="sapwood area weighted by cbh (cm2)",cex.lab=1,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1, main=" ", cex=1)
text(data$CrownArea,data$SapAreaWeighted,data$id, cex=0.5, pos=1, col="black")

plot(x=data$CrownArea,y=data$SapAreaWeighted,trace.label = NULL, xlab="Crown area (m2)", ylab="sapwood area weighted by cbh (cm2)",cex.lab=1,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1, main="check", cex=1)
text(data$CrownArea,data$SapAreaWeighted,data$id, cex=0.5, pos=1, col="black")
points(x=data[which(data$sap_lg_reading=="no"),]$CrownArea,y=data[which(data$sap_lg_reading=="no"),]$SapAreaWeighted,pch=20, col="red")

plot(data$CrownVol,data$SapAreaWeighted,trace.label = NULL, panel.first = grid(),
     xlab="Crown Volume (m3)", ylab="sapwood area weighted by cbh (cm2)",cex.lab=1,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1, main=" ", cex=1)
text(data$CrownVol,data$SapAreaWeighted,data$id, cex=0.5, pos=1, col="black")


# projected_crown

FS<-data[which(data$type=="FS"),]

for (i in levels(as.factor(FS$id)))  
{
temp=FS[(FS$id==i),]
test<-data.frame(v=1:5, x=c(0,0,temp$e_crown,0,-temp$w_crown), y= c(0,temp$n_crown,0,-temp$s_crown,0))
test$id<-temp$id
plot(test$x,test$y,col="green",pch=17,main=paste("id: ",unique(test$id)))
}


#CORRECTIONS
##############

#some corrections done for Pinus pinaster
# ESP0089_08  ht          corrected 20,5 instead of 30.5
# ITA00267    ht/hbc      unit corrected *100 !
# ESP0089_10  lg_tot      14.4 (according to Joan) instead of 40.4
# ESP0050_10  hbc         8.1 instead of 81

#some corrections for Fagus to see:
# Pour la ROU00077_005 : la hbc > ht
# colonne Gha du même fichier

#some comments for Populus nigra:
#lg_sap seems very large for AUPO51_377, DEU00140_009, ROU00189_004
# ESP00395_004 s_crown 3.962 instead of 39.62 m 


# some comments for Quercus robur:
# ht for ITA00011_002 = 16.1 to confirm regarding the cbh and hbc values. 26.1 ?
# sap_lg quite big for ESP00274 and GBR00015: to see the age of these GCUs
# DEU00146_075 (see the graphs below) sap_lg value seems to be a bit strong.

# no comment for Picea abies

# For Abies alba

# to see avec Joan the ht of the ROU00104_016 (24.8 or 34.8 ?):
#Joan'comments : Yes, I remember climbing this tree and it having very large forks and upward branching
#(my guess is that at some point it broke and kep growing from these branches), 
#thus being thicker for the same height. I added this to the FS_GS file remarks.
# in AUT00215 hbh very low (free growth ?):
#  Joan'comments : The forest there had been cleared at some point
#(I think it was reflected in the core rings very clearly) and thus the trees had indeed very low competition 
#and low crowns in consequence.
# For CoreYear pb of tree identification: in Fredo file: no n°008 but n°10 and in our file: the opposite ! correction in Fredo file
#problem on some age value : I add a flag in the Fredo data file : Donnees épaisseurs DT284_V2.xls
# Fredo'comments to take into account 
# to replace age of ROU00477_002 by NA + strange points for ROU trres of cbh>300 for ages of  about 150: ROU00104_015 and 016 : flag_age = pb
# Relationship between total area from cbh and sapwood area from cbh. 
# There are a couple of strange points for ROU00477_023 and 028. MM double checked whether they correspond to very tall trees with larger canopies and they do not,
#in fact they have smaller canopies. They also do not correspond to unusual heights, 
#so it looks as if there is a problem with the sapwood data of these two trees. Maybe NA?
# be careful with G_ha_living for AUT00215 and ROU00477 seems to be underestimated compared to Gha assessed with the plot inventory. we should probably use the plot data here.




  
  

  
#################################################################################################################
  # #PART 4 DU SCRIPT: OUTPUT 
#################################################################################################################



######## OUTPUT CSV DATA FILE


# Completed FS/GS data file

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Abies alba")

#write.table(data,"field_data_Pinus_sylvestris_FS_GS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#write.table(data,"field_data_Fagus_sylvatica_FS_GS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#write.table(data,"field_data_Populus_nigra_FS_GS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#write.table(data,"field_data_Pinus_pinaster_FS_GS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#write.table(data,"field_data_Quercus_robur_FS_GS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#write.table(data,"field_data_Picea_abies_FS_GS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
write.table(data,"field_data_Abies_alba_FS_GS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")

FS<-data[data$type=="FS",]
str(FS)
#write.table(FS,"field_data_Pinus_sylvestris_FS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#write.table(FS,"field_data_Fagus_sylvatica_FS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#write.table(FS,"field_data_Populus_nigra_FS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#write.table(FS,"field_data_Pinus_pinaster_FS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#write.table(FS,"field_data_Quercus_robur_FS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
#write.table(FS,"field_data_Picea_abies_FS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
write.table(FS,"field_data_Abies_alba_FS_with_elaborated_variables.csv",sep=";",col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")


summary(FS)

  
#MEANS per GCUs for Gha and ht
  

  temp<-data[(which(!is.na(data$g_living_ha))),]
  Gmean<-aggregate(temp$g_living_ha, by=list(GCUCode=temp$GCUCode,species=temp$species),FUN=mean)
  Gha_GCU<-as.data.frame(Gmean[order(Gmean$GCUCode),])
  colnames(Gha_GCU)=c("GCUCode","species","Gha_mean")
  
  temp<-data[(which(!is.na(data$ht))),]
  ht_mean<-aggregate(temp$ht, by=list(GCUCode=temp$GCUCode),FUN=mean)
  ht_GCU<-as.data.frame(ht_mean[order(ht_mean$GCUCode),])
  colnames(ht_GCU)=c("GCUCode","ht_mean")
  ht_GCU
  
  Gha_ht_mean_GCU<-merge(Gha_GCU,ht_GCU,by="GCUCode",all=TRUE)
  Gha_ht_mean_GCU
  
  #write.table(Gha_ht_mean_GCU,"ht_G_mean_per_GCU_Fagus_sylvatica.csv", sep=";", col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
  #write.table(Gha_ht_mean_GCU,"ht_G_mean_per_GCU_Pinus_sylvestris.csv", sep=";", col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
  #write.table(Gha_ht_mean_GCU,"ht_G_mean_per_GCU_Populus_nigra.csv", sep=";", col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
  #write.table(Gha_ht_mean_GCU,"ht_G_mean_per_GCU_Pinus_pinaster.csv", sep=";", col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
  #write.table(Gha_ht_mean_GCU,"ht_G_mean_per_GCU_Quercus_robur.csv", sep=";", col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
  #write.table(Gha_ht_mean_GCU,"ht_G_mean_per_GCU_Picea_abies.csv", sep=";", col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
  write.table(Gha_ht_mean_GCU,"ht_G_mean_per_GCU_Abies_alba.csv", sep=";", col.names=TRUE, row.names=FALSE, quote=TRUE, na="NA")
  
  
  
  
  
  
##########################################################################################################################################################
#PART 4 DU SCRIPT: SYNTHETIC GRAPHS
###################################################################################################################################################################


##### GRAPHS (need to change the name of the species in the tittle of each graph)

  
setwd("C:/home/fljean/Foret heterogene/FORGENIUS/DATA/Tournee_Terrain/Analyse/graphs/Abies alba")

# PLOT ht (m)= f(t) cbh (cm)
  explore<-data[which(!is.na(data$ht)& !is.na(data$cbh)),]
  str(explore)

# BOX PLOT ht per GCUCode
  boxplot(explore$ht~tolower(explore$GCUCode), xlab='', ylab="Total height (m) of FS trees ", las=2, main="Abies alba",cex.axis=0.9, vertical=TRUE, col=terrain.colors(15), explore=explore)
  with(explore, stripchart(explore$ht~tolower(explore$GCUCode),vertical=TRUE, method = 'jitter', jitter=0.3, pch = 1, col = "red", add = TRUE))

# BOX PLOT cbh per GCUCode
  boxplot(explore$cbh~tolower(explore$GCUCode), xlab='', ylab="cbh (cm) of FS trees ", las=2, main="Abies alba",cex.axis=0.9, vertical=TRUE, col=terrain.colors(15), explore=explore)
  with(explore, stripchart(explore$cbh~tolower(explore$GCUCode),vertical=TRUE, method = 'jitter', jitter=0.3, pch = 1, col = "red", add = TRUE))

# BOX PLOT lg_crown
  explore<-data[which(!is.na(data$lg_crown)),]
  boxplot(explore$lg_crown~tolower(explore$GCUCode), xlab='', ylab="lg_crown", las=2, main="Abies alba",cex.axis=0.9, vertical=TRUE, col=terrain.colors(15), explore=explore)
  with(explore, stripchart(explore$lg_crown~tolower(explore$GCUCode),vertical=TRUE, method = 'jitter', jitter=0.3, pch = 1, col = "red", add = TRUE))

  # BOX PLOT crown_area
  explore<-data[which(!is.na(data$CrownArea)),]
  boxplot(explore$CrownArea~tolower(explore$GCUCode), xlab='', ylab="CrownArea (m2)", las=2, main="Abies alba",cex.axis=0.9, vertical=TRUE, col=terrain.colors(15), explore=explore)
  with(explore, stripchart(explore$CrownArea~tolower(explore$GCUCode),vertical=TRUE, method = 'jitter', jitter=0.3, pch = 1, col = "red", add = TRUE))
  
  
# BOX PLOT (age)
  
  explore<-data[which(!is.na(data$age)),]
  boxplot(explore$age~tolower(explore$GCUCode), xlab='', ylab="age", las=2, main="Abies alba",cex.axis=0.9, vertical=TRUE, col=terrain.colors(13), explore=explore)
  with(explore, stripchart(explore$age~tolower(explore$GCUCode),vertical=TRUE, method = 'jitter', jitter=0.3, pch = 1, col = "red", add = TRUE))
  

# PLOT: ht/lg_crown/hbc

data$GCUCode<-as.factor(data$GCUCode)
  
  par(las=2,cex.axis=0.7,cex.lab=0.7)
  
  plotmeans(ht ~ GCUCode, data = data, error.bars="conf.int",level=0.95, col="chartreuse4",barcol="chartreuse4",lwd=4, xlab="",ylab="", ylim=c(0,45),main=NULL)
  par(new=TRUE)
  
  plotmeans(hbc ~ GCUCode, data = data, error.bars="conf.int",level=0.95, col="green", barcol="green",lty=2, xlab="",ylab="",lwd=3,ylim=c(0,45),main=NULL)
  par(new=TRUE)
  
  axis(4)
  mtext("hbc",side=5,line=3)
  title(main="Abies alba")
  legend("topright",col=c("chartreuse4","green"), lwd=2,lty=1,legend=c("ht","hbc"))

    
  
# boxplot sapwood
    explore<-data[which(!is.na(data$SapAreaWeighted)),]
    boxplot(explore$SapAreaWeighted~tolower(explore$GCUCode), xlab='', ylab="Weighted sapwood area (cm2) at breast height", las=2, main="Abies alba",cex.axis=0.9, vertical=TRUE, col=terrain.colors(4), explore=explore)
    with(explore, stripchart(explore$SapAreaWeighted~tolower(explore$GCUCode),vertical=TRUE, method = 'jitter', jitter=0.3, pch = 1, col = "red", add = TRUE))

    explore<-data[which(!is.na(data$ratio_sapwood)),]
    boxplot(explore$ratio_sapwood~tolower(explore$GCUCode), xlab='', ylab="sapwood area/total area (cm2)", las=2, main="Abies alba",cex.axis=1,vertical=TRUE, col=terrain.colors(4), explore=explore)
    with(explore, stripchart(explore$ratio_sapwood~tolower(explore$GCUCode),vertical=TRUE, method = 'jitter', jitter=0.3, pch = 1, col = "red", add = TRUE))

    
# Graph for DIEBACK INDEX
    counts <- table(data$dieback, data$GCUCode)
    barplot(counts, main="Dieback index in Abies alba GCUs", cex.main=1,
            xlab="",ylab="number of FS tree per category", las=2,cex.lab=0.6,col=c("darkolivegreen2","khaki1","darkgoldenrod1","brown2"), ylim= c(0,10),
            legend=(c("0","1","2","3")))
    

# Graph for REGE INDEX
    counts <- table(data$rege, data$GCUCode)
    barplot(counts, main="Presence/abundance of natural regeneration in Abies alba GCUs", cex.main=1,
            xlab="",ylab="number of FS tree per category", las=2,cex.lab=0.8,col=c("cornsilk1","darkolivegreen2", "darkolivegreen3","darkolivegreen4"), ylim= c(0,10),
            legend=(c("0","1","2","3")))    

# Graph for dead trees
    explore<-data[which(!is.na(data$dead_trees)),]
    counts <- table(explore$dead_trees, explore$GCUCode)
    barplot(counts, main="Presence or not of dead trees in Abies alba GCUs", cex.main=1,
            xlab="",ylab="number of FS tree with dead trees around (for target specie)", las=2,cex.lab=0.7,col=c("darkolivegreen2", "bisque4"), ylim= c(0,10),
            legend=(c("alive","dead")))
    
    
    
# G/ha wiew with pie (be careful, change the size of the pie with the reference cf temp0 below)
    
    summary(data)
    
    explore<-data[which(!is.na(data$g_living_ha)),]
    g_living_ha<-aggregate(explore$g_living_ha,by=list(GCUCode=explore$GCUCode),mean)
    colnames(g_living_ha)=c("GCUCode","g_living_ha")
    g_living_ha

    explore<-data[which(!is.na(data$g_dead_ha)),]
    g_dead_ha   <-aggregate(explore$g_dead_ha,by=list(GCUCode=explore$GCUCode),mean)
    colnames(g_dead_ha)=c("GCUCode","g_dead_ha")
    g_dead_ha
    
    temp0<-merge(g_living_ha,g_dead_ha,by="GCUCode")
    temp0$x=70-(temp0$g_living_ha+temp0$g_dead_ha)
    temp0
    
    temp1<-reshape(temp0, varying=list(2:4),v.names="G_ha", timevar="type", times=c("living","dead","x"),idvar="GCUCode", ids=row.names(temp0),direction="long")
    temp2<-as.data.frame(temp1)
    temp2<-temp2[order(temp2$GCUCode),]
    str(temp2)
    
    # with pie (reference of total pie = 60 m2/ha)
    
    par(mfrow=c(3,3), mar=c(1,1,1.5,1), mgp = c(0.3, 0.5, 0),cex.lab=0.5) # mgp = emplacement des légents/annotations/graduations dans les marges
 
    for (i in levels(as.factor(temp2$GCUCode)))  
    {
      temp3=temp2[temp2$GCUCode==i,]
      lbls <- ifelse((temp3$type %in% c("x")==TRUE),"",paste(round(temp3$G_ha)))
      pie(temp3$G_ha, labels=lbls,ps=1,cex=1.2,col=c("chartreuse4","bisque4","white"),
          main=unique(temp3$GCUCode),cex.main=1.3)
      legend(x="bottomleft", legend=c("living","dead"), cex=0.9,fill=c("chartreuse4","bisque4"))
    }  
    
    
    
# Florence, Version 18 décembre 2024 avec toutes les espèces de 2021, 2022, 2023 and Abies alba (2024)
    