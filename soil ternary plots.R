library(ggplot2)
library(tidyverse)
library(plyr)
library(ggtern)

meanNA   <- function(x) mean(x, na.rm=TRUE)
meanNAN  <- function(x) mean(na.omit(x))
sdNA     <- function(x) sqrt(var(x,na.rm=TRUE))
sterr    <- function(x) sqrt(var(x,na.rm=TRUE)/length(na.omit(x)))
medianNA <- function(x) median(x, na.rm=TRUE)
maxNA    <- function(x) max(x, na.rm=TRUE)
minNA    <- function(x) min(x, na.rm=TRUE)
MinNA    <- function(x) if(x>0) { x - min(x, na.rm=TRUE) } else {x=0 }


setwd("D:/Mencuccini Dropbox/Maurizio Mencuccini/WP2/DATA/2-Curated_Data/Soil Texture")

soil_data <- openxlsx::read.xlsx('soil_texture analysis_all_species_V6.xlsx', sheet = "CURATED_DATA")


soil_data <- soil_data %>% 
  mutate(Sand = (p_cs + p_fs) / (p_cs + p_fs + p_s + p_c) *100,
         Silt = (p_s) / (p_cs + p_fs + p_s + p_c) *100,
         Clay = (p_c) / (p_cs + p_fs + p_s + p_c )*100 )
  
  
  soil_data_red <- soil_data %>% 
  group_by(species, GCUCode) %>% 
  summarise(Sand = medianNA(Sand),
            Silt = medianNA(Silt),
            Clay = medianNA(Clay)
  )



#Put tile labels at the midpoint of each tile.
USDA.LAB <- ddply(USDA,"Label",function(df){
  apply(df[,1:3],2,mean)
})

#Tweak
USDA.LAB$Angle = sapply(as.character(USDA.LAB$Label),function(x){
  switch(x,"Loamy Sand"=-35,0)
})





ggtern(data = USDA, aes(x = Sand, z = Silt, y = Clay)) +
  geom_polygon(aes(fill = Label), color = "black", alpha = 0.1) + # USDA soil classes
  geom_point(data = soil_data_red, aes(x = Sand, z = Silt, y = Clay, 
                                   color = species, shape = species), size = 3)  +
  scale_shape_manual(values = c(15:19, 15:19)) +
  labs(title = "Soil Texture Triangle with Sample Sites") +
  geom_text(data=USDA.LAB,aes(label=Label,angle=Angle),color="black",size=3.5) +
  theme_minimal() +
  guides(fill = guide_legend(title = "USDA Soil Class")) 


Pipi_data <- soil_data_red %>% 
  filter(species == 'Pinus pinaster')


ggtern(data = USDA, aes(x = Sand, z = Silt, y = Clay)) +
  geom_polygon(aes(fill = Label), color = "black", alpha = 0.1) + # USDA soil classes
  geom_point(data = Pipi_data, aes(x = Sand, z = Silt, y = Clay, 
                                   color = GCUCode, shape = GCUCode), size = 3)  +
  scale_shape_manual(values = c(15:19, 15:19, 15, 16)) +
  labs(title = "Soil Texture Triangle with Sample Sites") +
  geom_text(data=USDA.LAB,aes(label=Label,angle=Angle),color="black",size=3.5) +
  theme_minimal() +
  guides(fill = guide_legend(title = "USDA Soil Class")) 




