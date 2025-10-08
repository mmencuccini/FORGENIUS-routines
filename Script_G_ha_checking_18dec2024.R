
# SCRIPT_Phenotypic_traits.R" to compare G/ha measured inside a circular plot or around each FS tree with Bitterlish relascop (tool, app) or plate with chain

library(ggplot2)
library("lubridate")
library(dplyr)
#install.packages("tidyverse")
library(tidyverse)
library(dtplyr)
library(RcmdrMisc)
library(car)
library(carData)
library(sandwich)
#install.packages("readxl")
library(readxl)



###################################################################################################################################################################
#PART 1 DU SCRIPT: READ DATA
###################################################################################################################################################################



############# POPULUS NIGRA ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Populus nigra")
G_ha_plot<-read.csv("plot_inv_g_ha_perGCU_Populus_nigra.csv", h=T, sep=";", dec=".")
G_ha_plot<-G_ha_plot[order(G_ha_plot$GCUCode),]
str(G_ha_plot)

setwd("D:/fljean/Foret heterogene/FORGENIUS/Data_managment_traceability/D2.1/Populus nigra/csv")
G_ha_FS<-read.csv("WP2_field_data_Populus_nigra_ind_level_13dec2023.csv", h=T, sep=";", dec=".")
G_ha_FS<-G_ha_FS[order(G_ha_FS$GCUCode),]
str(G_ha_FS)


############# PINUS PINASTER ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Pinus pinaster")
G_ha_plot<-read.csv("plot_inv_g_ha_perGCU_Pinus_pinaster.csv", h=T, sep=";", dec=".")
G_ha_plot<-G_ha_plot[order(G_ha_plot$GCUCode),]
str(G_ha_plot)

setwd("D:/fljean/Foret heterogene/FORGENIUS/Data_managment_traceability/D2.1/Pinus pinaster")
G_ha_FS<-read.csv("WP2_field_data_PinusPinaster_ind_level_13dec2023.csv", h=T, sep=";", dec=".")
G_ha_FS<-G_ha_FS[order(G_ha_FS$GCUCode),]
str(G_ha_FS)


############# FAGUS SYLVATICA ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Fagus sylvatica")
G_ha_plot<-read.csv("plot_inv_g_ha_perGCU_Fagus_sylvatica.csv", h=T, sep=";", dec=".")
G_ha_plot<-G_ha_plot[order(G_ha_plot$GCUCode),]
str(G_ha_plot)

setwd("D:/fljean/Foret heterogene/FORGENIUS/Data_managment_traceability/D2.1/Fagus sylvatica")
G_ha_FS<-read.csv("WP2_field_data_Fagus_sylvatica_ind_level_13dec2023.csv", h=T, sep=";", dec=".")
G_ha_FS<-G_ha_FS[order(G_ha_FS$GCUCode),]
str(G_ha_FS)


############# PINUS SYLVESTRIS ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Pinus sylvestris")
G_ha_plot<-read.csv("plot_inv_g_ha_perGCU_Pinus_sylvestris.csv", h=T, sep=";", dec=".")
G_ha_plot<-G_ha_plot[order(G_ha_plot$GCUCode),]
str(G_ha_plot)

setwd("D:/fljean/Foret heterogene/FORGENIUS/Data_managment_traceability/D2.1/Pinus sylvestris")
G_ha_FS<-read.csv("WP2_field_data_Pinus_sylvestris_ind_level_13dec2023.csv", h=T, sep=";", dec=".")
G_ha_FS<-G_ha_FS[order(G_ha_FS$GCUCode),]
str(G_ha_FS)


############# QUERCUS ROBUR ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Quercus robur")
G_ha_plot<-read.csv("plot_inv_g_ha_perGCU_Quercus_robur.csv", h=T, sep=";", dec=".")
G_ha_plot<-G_ha_plot[order(G_ha_plot$GCUCode),]
str(G_ha_plot)

setwd("D:/fljean/Foret heterogene/FORGENIUS/Data_managment_traceability/D2.1/Quercus robur")
G_ha_FS<-read.csv("WP2_field_data_Quercus_robur_ind_level_4March24.csv", h=T, sep=";", dec=".")
G_ha_FS<-G_ha_FS[order(G_ha_FS$GCUCode),]
str(G_ha_FS)



############# ABIES ALBA ##############  

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Abies alba")
G_ha_plot<-read.csv("plot_inv_g_ha_perGCU_Abies_alba.csv", h=T, sep=";", dec=".")
G_ha_plot<-G_ha_plot[order(G_ha_plot$GCUCode),]
str(G_ha_plot)
G_ha_plot

setwd("D:/fljean/Foret heterogene/FORGENIUS/DATA/WP2/Analyse/output/Abies alba")
G_ha_FS<-read.csv("field_data_Abies_alba_FS_with_elaborated_variables.csv", h=T, sep=";", dec=".")
G_ha_FS<-G_ha_FS[order(G_ha_FS$GCUCode),c("id","species","GCUCode","TreeCode","type","g_living_ha","g_dead_ha","rmk")]
str(G_ha_FS)



#############################################################################
# #PART 2 DU SCRIPT: GRAPHS TO CHECK DATA
#############################################################################


#g_ha all species dead or alive assessed in the circular plot
G_ha_plot_alive<-G_ha_plot[which(G_ha_plot$dead==0),]
G_ha_plot_alive<-G_ha_plot_alive[order(G_ha_plot_alive$GCUCode),]
G_ha_plot_alive


#g_ha average around FS trees all species alive
G_ha_FS<-G_ha_FS[!is.na(G_ha_FS$g_living_ha),]
G_ha_FS<-aggregate(G_ha_FS$g_living_ha, by=list(GCUCode=G_ha_FS$GCUCode),FUN=mean)
colnames(G_ha_FS)=c("GCUCode","g_ha")
G_ha_FS<-G_ha_FS[order(G_ha_FS$GCUCode),]
G_ha_FS

G_ha_FS$diff <- (G_ha_plot_alive$g_ha-G_ha_FS$g_ha)/G_ha_plot_alive$g_ha*100
G_ha_FS

#graph

plot(G_ha_FS$g_ha,G_ha_plot_alive$g_ha,trace.label = NULL, panel.first = grid(),
     xlim=c(0,70),ylim=c(0,70),
     xlab="g_ha (FS average)", ylab="g_ha (plot)",cex.lab=1.4,lwd=1,  pty="m",col="green",pch=16,
     las=1, tck=0.01, cex.axis=1.5, main="Abies alba: g_ha (m2/ha) measured in the plot or around FS", cex=1)
text(G_ha_FS$g_ha, G_ha_plot_alive$g_ha,G_ha_FS$GCUCode, cex=0.4, pos=1, col="black")
abline(1,1, col="grey")


    
