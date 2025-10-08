

### SCRIPT FOR ANALYSIS OF FORGENIUS WP2 PHENOTYPIC DATA
### created MENCUCCINI MAURIZIO July 2021
# 1) routines for importing and merging of data frames
# 2) initial whisker plots on data distribution
# 3) initial regression analysis of predictors of individual variability
# 4) calculation for Gmin from capacitance data
### changes made in March 2022
# 5) routines for exporting regression results of capacitance on RWC, leaf area or dry mass basis
# 6) preliminary PCA analysis of all traits on two species
### changes made in November 2022
### further changes in February 2023 (Sonia + Maurizio)


####### Declare libraries #####
library(moments) # calculates kurtosis and skewness
library(gamlss) # compares distribution; needs the other two
library(gamlss.dist)
library(gamlss.add)
library(fitdistrplus) # fits alternative distributions
library(gsl)
library(rootSolve)
library(lme4)
library(nlme)
library(lmerTest)
library(nls2)
library(lattice)
library(car)
library(nlstools)
library(arm)
library(lmerTest) # this gives lsmeans; otherwise use emmeans package with more options
library(tidyverse)
library('gridExtra')
library(data.table) # loads data.table and set functions from library
library(tibble)
library(lubridate)
library(dplyr)
library(ggplot2)
library(cowplot)
library(MuMIn)
library(grid)
library(effects)
library(stringr)
library(stringi)
library(visreg)
library(splines)
library(lattice)
library(latticeExtra)
library(sjPlot)
library(emmeans) # use CLD for compact letter display (uses 'multcomp::cld')
library(ggformula)
library(ggforce)
library(conflicted)
library(finalfit)
library(fitplc)
library(gamm4)
library(itsadug)
library(gratia)
library("mgcViz")
# library("xlsx")  
library("readxl")
library(bigleaf)
library(smatr)
library(ggrepel)
library(performance)
library(RGraphics)
library(ggbreak)

meanNA   <- function(x) mean(x, na.rm=TRUE)
meanNAN  <- function(x) mean(na.omit(x))
sdNA     <- function(x) sqrt(var(x,na.rm=TRUE))
sterr    <- function(x) sqrt(var(x,na.rm=TRUE)/length(na.omit(x)))
medianNA <- function(x) median(x, na.rm=TRUE)
maxNA    <- function(x) max(x, na.rm=TRUE)
minNA    <- function(x) min(x, na.rm=TRUE)
MinNA    <- function(x) if(x>0) { x - min(x, na.rm=TRUE) } else {x=0 }


# is.NaN method for data frames
is.nan.data.frame <- function(x)
{
  do.call(cbind, lapply(x, is.nan))
} 



# library conflicts  _____####
conflict_prefer("select", "dplyr")
conflict_prefer("mutate", "dplyr")
conflict_prefer("unique", "BiocGenerics")
conflict_prefer("lmer", "lmerTest")
conflict_prefer("cbind", "BiocGenerics")
conflict_prefer("rbind", "BiocGenerics")
conflict_prefer("as.data.frame", "BiocGenerics")
conflict_prefer("scores", "vegan")
conflict_prefer("pvalue", "coin")
conflict_prefer("filter", "dplyr")
conflict_prefer("which", "BiocGenerics")
conflict_prefer("qqnorm", "mgcViz")
conflict_prefer("paste", "base")
conflict_prefer("summarise", "dplyr")
conflict_prefer("summarize", "dplyr")
conflict_prefer("setdiff", "BiocGenerics")
conflict_prefer("year", "lubridate")
conflict_prefer("rename", "dplyr") 
conflict_prefer("mean", 'base')
conflict_prefer("sd", 'stats')
conflict_prefer("%+%", "ggplot2")
conflict_prefer("arrange", "dplyr")
conflict_prefer("extract", "raster")
conflict_prefer("arrange", "dplyr")
conflict_prefer("geom_errorbarh", "ggplot2")
conflict_prefer("extract", "tidyr")
conflict_prefer("map", "purrr")
conflict_prefer("mask", "raster")
conflict_prefer("arrange", "dplyr") 
conflict_prefer('recode', 'dplyr')
conflict_prefer('first', 'dplyr')
conflict_prefer('transpose', 'purrr')
conflict_prefer("date", 'lubridate')
conflict_prefer("intersect", 'lubridate')
conflict_prefer("setdiff", 'lubridate')
conflict_prefer("union", 'lubridate')
conflict_prefer("last", "dplyr")
conflict_prefer("loadings", "stats")

### IMPORT ALL DATA ######
{
####### Import data (FS trees folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/FS_trees")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/FS_trees', all_dirs, sep='/')


all_dirs_names <- all_dirs_names[-1] # excludes Abies alba
all_dirs_names <- all_dirs_names[-2] # excludes Malus sylvestris
all_dirs_names <- all_dirs_names[-2] # excludes Picea abies
all_dirs_names <- all_dirs_names[-2] # excludes pinus halepensis
all_dirs_names <- all_dirs_names[-3] # excludes Pinus pinea
all_dirs_names <- all_dirs_names[-5] # excludes Quercus robur


setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
IndivTree <- tibble(header) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode)),
         lat = as.numeric(lat),
         pith = as.character(NA))


for(l in all_dirs_names) {
  
  setwd(l)
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
    data_sh <- data_sh %>%
      mutate(TreeCode = as.factor(as.numeric(TreeCode)),
             cbh = as.numeric(cbh),
             lat = as.numeric(lat),
             ht = as.numeric(ht),
             hbc = as.numeric(hbc),
             status = as.character(status),
             rmk = as.character(rmk),
             g_dead_ha = as.numeric(g_dead_ha)) %>%
      mutate(pith = if("pith" %in% names(.)) as.character(pith) else NA)
    
    data_sh <- data_sh %>% filter(type == 'FS')
    IndivTree <- dplyr::full_join(IndivTree, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }
}

# select only data for FSA, as opposed to GS, trees
IndivTree <- IndivTree %>%
  mutate(TreeCode = as.factor(TreeCode)) %>%
  rename(Species = species) %>%
  filter(type == 'FS')

####### Import data (CAP folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/CAP")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/CAP', substring(all_dirs, first = 3), sep='/')

all_dirs_names <- all_dirs_names[-2] # excludes Picea abies
all_dirs_names <- all_dirs_names[-5] # excludes Quercus robur

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Capacitance", rows= 1:2)
capacitance <- tibble(header) %>%
  mutate(notes = as.character(notes)) %>%
  mutate(species = as.factor(species)) %>%
  mutate(country = as.factor(country)) %>%
  mutate(GCUCode = as.factor(GCUCode)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode)))
header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Dry_Weight", rows = 1:2)
dryweights <- tibble(header) %>%
  mutate(species = as.factor(species)) %>%
  mutate(country = as.factor(country)) %>%
  mutate(GCUCode = as.factor(GCUCode)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode)))
header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Tissue_Partitioning", rows = 1:2)
partitioning <- tibble(header) %>%
  mutate(notes = as.character(notes)) %>%
  mutate(species = as.factor(species)) %>%
  mutate(country = as.factor(country)) %>%
  mutate(GCUCode = as.factor(GCUCode)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode)))
header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Upscaling", rows = 1:2)
upscaling <- tibble(header) %>%
  mutate(species = as.factor(species)) %>%
  mutate(country = as.factor(country)) %>%
  mutate(GCUCode = as.factor(GCUCode)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode)))
  


for(l in all_dirs_names) {
  
  setwd(l)
  
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  # all_file_names <- all_file_names[all_file_names!="Synthesis_CAP.xlsx"]
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Capacitance") 
      data_sh <- data_sh %>%
        mutate(notes = as.character(notes)) %>%
        mutate(species = as.factor(species)) %>%
        mutate(country = as.factor(country)) %>%
        mutate(GCUCode = as.factor(GCUCode)) %>%
        mutate(TreeCode = as.factor(as.numeric(TreeCode)))
      capacitance <- full_join(capacitance, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }


    for(i in 1:length(all_file_names) ) {
      data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Dry_Weight")
      data_sh <- data_sh %>%
        mutate(species = as.factor(species)) %>%
        mutate(country = as.factor(country)) %>%
        mutate(GCUCode = as.factor(GCUCode)) %>%
        mutate(TreeCode = as.factor(as.numeric(TreeCode)))
      dryweights <- dplyr::full_join(dryweights, data_sh) %>%
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }


    for(i in 1:length(all_file_names) ) {
      data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Tissue_Partitioning")
      data_sh <- data_sh %>%
        mutate(notes = as.character(notes)) %>%
        mutate(species = as.factor(species)) %>%
        mutate(country = as.factor(country)) %>%
        mutate(GCUCode = as.factor(GCUCode)) %>%
        mutate(TreeCode = as.factor(as.numeric(TreeCode)))
      partitioning <- dplyr::full_join(partitioning, data_sh) %>%
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }


    for(i in 1:length(all_file_names) ) {
      data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Upscaling")
      data_sh <- data_sh %>%
        mutate(species = as.factor(species)) %>%
        mutate(country = as.factor(country)) %>%
        mutate(GCUCode = as.factor(GCUCode)) %>%
        mutate(TreeCode = as.factor(as.numeric(TreeCode)))
      upscaling <- dplyr::full_join(upscaling, data_sh) %>%
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }

}


####### Import data (CAV folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/CV")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/CV', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 
all_file_names <- if(length(all_file_names)>1) tail(all_file_names)[-1] else all_file_names

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "individual", rows = 1:2)
CAV <- tibble(header) 
CAV <- CAV %>%
  mutate(species = as.factor(species)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode))) %>%
  mutate(GCUCode  = as.factor(GCUCode)) %>%
  mutate(country = as.factor(country))


for(l in all_dirs_names) {
  
  setwd(l)
  all_file_names <- list.files(pattern = "*.xlsx") 
  all_file_names <- if(length(all_file_names)>1) tail(all_file_names)[-1] else all_file_names
  
  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "individual")
    data_sh <- data_sh %>%
      mutate(species = as.factor(species)) %>%
      mutate(GCUCode  = as.factor(GCUCode)) %>%
      mutate(TreeCode = as.factor(as.numeric(TreeCode)))
    CAV <- dplyr::full_join(CAV, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }
  
}


####### Import data (Gmin folder) #####


setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/Gmin")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/Gmin', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 


Gmin_Pn <- openxlsx::read.xlsx(all_file_names[1], sheet = "Populus_nigra")
Gmin_Pn <- Gmin_Pn  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode)))

Gmin_Pp <- openxlsx::read.xlsx(all_file_names[1], sheet = "Pinus_pinaster")
Gmin_Pp <- Gmin_Pp  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode)))

Gmin <- dplyr::full_join(Gmin_Pn, Gmin_Pp) %>% 
  distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
  drop_na(GCUCode)

Gmin_Fs <- openxlsx::read.xlsx(all_file_names[1], sheet = "Fagus_sylvatica")
Gmin_Fs <- Gmin_Fs %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode)))

Gmin <- dplyr::full_join(Gmin, Gmin_Fs) %>% 
  distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
  drop_na(GCUCode)

Gmin_Ps <- openxlsx::read.xlsx(all_file_names[1], sheet = "Pinus_sylvestris")
Gmin_Ps <- Gmin_Ps  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode)))

Gmin <- dplyr::full_join(Gmin, Gmin_Ps) %>% 
  distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
  drop_na(GCUCode)

####### Import data (HV folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/HV")
  all_dirs <- list.dirs(path = '.')[-1]
  all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/HV', all_dirs, sep='/')
  
  all_dirs_names <- all_dirs_names[-2] # excludes Picea abies
  all_dirs_names <- all_dirs_names[-5] # excludes Quercus robur
  
  
  setwd(all_dirs_names[1])
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
  HV <- tibble(header) %>%
    mutate(TreeCode = as.factor(as.numeric(TreeCode)))
  
  for(l in all_dirs_names) {
    
    setwd(l)
    all_file_names <- list.files(pattern = "*.xlsx") 
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
      data_sh <- data_sh %>%
        mutate(TreeCode = as.factor(as.numeric(TreeCode)))
      HV <- dplyr::full_join(HV, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
  }
  
 # HV <- HV %>%
   # dplyr::select(! c( "Filename.scanner"))
  
####### Import data (HV DRY LEAVES folder) #####
  
  # setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/HV_dry_samples/Pinus pinaster S1")
  # 
  # all_file_names <- list.files(pattern = "*.xlsx") 
  # 
  # header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Ind_Measures", rows = 1:2)
  # HV_dry <- tibble(header) %>%
  #   mutate(TreeCode = as.factor(as.numeric(TreeCode)))
  # 
  # 
  #   for(i in 1:length(all_file_names) ) {
  #     
  #     GCU_name <- strsplit(all_file_names[i],'_')[[1]][1]
  #     
  #     data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Ind_Measures")
  #     data_sh <- data_sh %>%
  #       mutate(GCUCode = GCU_name) %>%
  #       mutate(TreeCode = as.factor(as.numeric(TreeCode)))
  #     
  #     HV_dry <- dplyr::full_join(HV_dry, data_sh) %>% 
  #       distinct(.keep_all = TRUE) # this avoids replicating values from previous merges
  #   
  #   }
  # 
  # 
  # setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/HV/Pinus pinaster")
  # 
  # all_file_names <- list.files(pattern = "*.xlsx") 
  # 
  # header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Ind_Measures", rows = 1:2)
  # HV_fresh <- tibble(header)
  # 
  #   for(i in 1:length(all_file_names) ) {
  #     
  #     GCU_name <- strsplit(all_file_names[i],'_')[[1]][1]
  #     
  #     data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Ind_Measures")
  #     data_sh <- data_sh %>%
  #       mutate(GCUCode = GCU_name)
  #     
  #     HV_fresh <- dplyr::full_join(HV_fresh, data_sh) %>% 
  #       distinct(.keep_all = TRUE) # this avoids replicating values from previous merges
  #   }
  # 
  # HV_compare <- full_join(HV_fresh %>%
  #                           mutate(status = 'fresh'), 
  #                         HV_dry %>%
  #                           mutate(status = 'dry'))
  
####### Import data (PV folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/PV")
  all_dirs <- list.dirs(path = '.')[-1]
  all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/PV', all_dirs, sep='/')
  
  setwd(all_dirs_names[1])
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Data_PV", rows = 1:2)
  PV <- tibble(header) %>%
    mutate(remark_PV = as.character(remark_PV)) %>%
    mutate(TreeCode = as.factor(as.numeric(TreeCode)))
  
  for(l in all_dirs_names) {
    
    setwd(l)
    all_file_names <- list.files(pattern = "*.xlsx") 
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Data_PV")
      data_sh <- data_sh %>%
        mutate(TreeCode = as.factor(as.numeric(TreeCode)))
      PV <- dplyr::full_join(PV, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
  }
  
  
####### Import data (SLA folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/SLA")
  all_dirs <- list.dirs(path = '.')[-1]
  all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/SLA', all_dirs, sep='/')

  all_dirs_names <- all_dirs_names[-2] # excludes Picea abies
  all_dirs_names <- all_dirs_names[-5] # excludes Quercus robur
  
  
  setwd(all_dirs_names[1])
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
  SLA <- tibble(header) %>%
    mutate(TreeCode = as.factor(as.numeric(TreeCode)))
  
  for(l in all_dirs_names) {
    
    setwd(l)
    all_file_names <- list.files(pattern = "*.xlsx") 
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
      data_sh <- data_sh %>%
        mutate(TreeCode = as.factor(as.numeric(TreeCode)))
      SLA <- dplyr::full_join(SLA, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
  }
  
  
####### Import data (TLP folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/TLP")
  all_dirs <- list.dirs(path = '.')[-1]
  all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/TLP', all_dirs, sep='/')

  all_dirs_names <- all_dirs_names[-2] # excludes Picea abies

    
  setwd(all_dirs_names[1])
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  
  header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
  TLP <- tibble(header) %>%
    mutate(TreeCode = as.factor(as.numeric(TreeCode)))
  
  
  for(l in all_dirs_names) {
    
    setwd(l)
    all_file_names <- list.files(pattern = "*.xlsx") 
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
      data_sh <- data_sh %>%
        mutate(TreeCode = as.factor(as.numeric(TreeCode)))
      TLP <- dplyr::full_join(TLP, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
    
  }
  
  TLP <- TLP %>%
    mutate(Raw_osm  = measured_osm,     
           Dilution = dilution_coeficient,
           Final_Osm   = adj_osm) %>%
    dplyr::select(! c("measured_osm", "dilution_coeficient", 
                      "adj_osm",    
                      "d_weight"))
  
####### Import data (WD folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/WD")
  all_dirs <- list.dirs(path = '.')[-1]
  all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/WD', all_dirs, sep='/')
  
  all_dirs_names <- all_dirs_names[-2] # excludes Picea abies
  all_dirs_names <- all_dirs_names[-5] # excludes Quercus robur
  
  
  setwd(all_dirs_names[1])
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
  WD <- tibble(header) %>%
    mutate(notes_WD = as.character(notes_WD)) %>%
    mutate(TreeCode = as.factor(as.numeric(TreeCode)))
  
  for(l in all_dirs_names) {
    
    setwd(l)
    all_file_names <- list.files(pattern = "*.xlsx") 
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
      data_sh <- data_sh %>%
        mutate(notes_WD = as.character(notes_WD)) %>%
        mutate(TreeCode = as.factor(as.numeric(TreeCode)))
      WD <- dplyr::full_join(WD, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
  }
  
  
  WD <- WD %>%
    mutate(TreeCode  = as.factor(TreeCode))
  
####### Import data (isotope folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/1-Raw_Data/Isotopes/Fagus sylvatica")
  isotope <- read.csv('Fagus_sylvatica.csv',  header = TRUE)

  # 
  #   all_dirs <- list.dirs(path = '.')[-1]
  # all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/WD', all_dirs, sep='/')
  # 
  # setwd(all_dirs_names[1])
  # all_file_names <- list.files(pattern = "*.xlsx")
  # 
  # header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
  # WD <- tibble(header) %>%
  #   mutate(notes_WD = as.character(notes_WD)) %>%
  #   mutate(TreeCode = as.factor(as.numeric(TreeCode)))
  # 
  # for(l in all_dirs_names) {
  # 
  #   setwd(l)
  #   all_file_names <- list.files(pattern = "*.xlsx")
  # 
  #   for(i in 1:length(all_file_names) ) {
  #     data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
  #     data_sh <- data_sh %>%
  #       mutate(notes_WD = as.character(notes_WD)) %>%
  #       mutate(TreeCode = as.factor(as.numeric(TreeCode)))
  #     WD <- dplyr::full_join(WD, data_sh) %>%
  #       distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
  #       drop_na(GCUCode)
  #   }
  # }
  # 
  # 
#   WD <- WD %>%
#     mutate(TreeCode  = as.factor(TreeCode))
#   
#   
}


### DATA MANIPULATION ####
{

  ####### ANALYSIS CAPACITANCE DATA ####
  ####### CAPACITANCE ####
  capacitance <- capacitance %>%
    group_by(GCUCode, TreeCode) %>%
    drop_na(GCUCode) %>% 
    replace((.)<0, NA ) %>% # eliminates first negative
    mutate(WP = (-0.1) * water_pot) %>%
    mutate(desiccation.time = replace_na(des_time, 0)) %>%
    mutate(cum.desicc.time = cumsum(des_time)) %>%
    mutate(cum.desicc.time = cum.desicc.time - first(cum.desicc.time) ) %>% # subtracts 1st value
    mutate(CumTime = scale(cum.desicc.time, center = FALSE, scale = TRUE)) %>%
    select(!c('id')) %>%
    ungroup()
  ####### partitioning ####

  partitioning <- partitioning %>%
    mutate(RWD_bark_up = (s_weight_bark_up - f_weight_bark_up) / 
             (s_weight_bark_up - d_weight_bark_up),
           RWD_bark_low = (s_weight_bark_low - f_weight_bark_low) / 
             (s_weight_bark_low - d_weight_bark_low),
           RWD_wood_up = (s_weight_wood_up - f_weight_wood_up) / 
             (s_weight_wood_up - d_weight_wood_up),
           RWD_wood_low = (s_weight_wood_low - f_weight_wood_low) / 
             (s_weight_wood_low - d_weight_wood_low)
    ) %>%
    mutate(WP_fresh = (-0.1) * f_leaf_wp) %>%
    mutate(WP_satur = (-0.1) * s_leaf_wp) %>%
    drop_na(GCUCode)
  ####### dryweights ####
  dryweights <- dryweights %>%
    rename(d_weight_stem_tot = d_weight_branch_stem) %>%
    dplyr::select(country, species, GCUCode, TreeCode, d_weight_stem_tot) %>%
    drop_na(GCUCode)
  ####### upscaling ####
  upscaling <- upscaling %>%
    mutate(pct_s_mass_leaf_branch = 100*s_mass_leaves /(s_mass_bark + s_mass_wood + s_mass_leaves)) %>%
    mutate(pct_d_mass_leaf_branch = 100*d_mass_leaves /(d_mass_bark + d_mass_wood + d_mass_leaves)) %>%
    mutate(d_mass_branch = d_mass_bark + d_mass_wood + d_mass_leaves) %>%
    drop_na(GCUCode)
  ####### HV ####
  
  HV <- HV %>%
    rename(under_bark_diameter_HV = under_bark_diameter) %>%
    rename(over_bark_diameter_HV = over_bark_diameter) %>%
    # SLA in m2/g; Sylvain's formula gives half the total surface area for conifers
    mutate(LA.uncorr = leaf_area_sample * d_weight_total /(d_weight_sample)) %>%
    mutate(Leaf.area.HV = case_when(
        species == "Fagus sylvatica" | species == "Populus nigra" ~ LA.uncorr,
        species == "Pinus pinaster" | species == "Pinus sylvestris" ~ LA.uncorr)) %>%
    #  ub_CSA transformed from mm2 to cm2
    mutate(Uncorr_ub_CSA = (under_bark_diameter_HV * under_bark_diameter_HV) * pi / (4 * 100) ) %>%
    mutate(Corr_ub_CSA   = Uncorr_ub_CSA * ratio_active_vases) %>%
    # HV in cm2/cm2
    mutate(Uncorr_HV     = Uncorr_ub_CSA / Leaf.area.HV) %>%
    mutate(Wood_HV       = Corr_ub_CSA / Leaf.area.HV) %>%
    # HV mass in cm2/g
    mutate(Wood_HV_mass  = Corr_ub_CSA / d_weight_total) %>%
    #  ob_CSA transformed from mm2 to cm2
    mutate(ov_CSA        = (over_bark_diameter_HV * over_bark_diameter_HV) * pi / (4 * 100)) %>%
    mutate(Bark_CSA      = ov_CSA - Uncorr_ub_CSA) %>%
    mutate(Bark_HV       = Bark_CSA / Leaf.area.HV) %>%
    mutate(Bark_HV_mass  = Bark_CSA / d_weight_total) %>%
    # SLA in m2/g in total surface area
    mutate(SLA_from_HV           = Leaf.area.HV / (10000 * d_weight_total)) %>%
    mutate(GCUCode = as.factor(HV$GCUCode)) %>%
    mutate(species = as.factor(HV$species)) %>%
    mutate(TreeCode = as.factor(HV$TreeCode)) %>%
    dplyr::select(!c(d_weight_sample, leaf_area_sample, huber_value)) %>%
    drop_na(GCUCode)  %>%
    select(!c('id', 'LA.uncorr', 'leaf_area_total'))
  
  ####### WD ####
  WD <- WD %>%
    rename(under_bark_diameter_WD = under_bark_diameter) %>%
    rename(over_bark_diameter_WD = over_bark_diameter) %>%
    mutate(species  = as.factor(WD$species)) %>%
    mutate(GCUCode = as.factor(WD$GCUCode)) %>%
    mutate(TreeCode = as.factor(WD$TreeCode)) %>%
    mutate(Diameter.over.bark_WD = over_bark_diameter_WD / 10) %>% # from mm to cm
    mutate(Diameter.under.bark_WD = under_bark_diameter_WD / 10) %>% # from mm to cm
    mutate(bark_csa = bark_csa / 100) %>% # from mm2 to cm2
    mutate(wood_csa = wood_csa / 100) %>% # from mm2 to cm2
    drop_na(GCUCode)
  
  ####### TLP ####
  TLP <- TLP %>%
    mutate(species = as.factor(TLP$species)) %>%
    mutate(GCUCode  = as.factor(TLP$GCUCode)) %>%
    mutate(TreeCode = as.factor(TLP$TreeCode)) %>%
    mutate(P0       = Final_Osm    / 1000 * (-2.469)) %>% # from mosm/kg to MPa of P0
    mutate(TLP      = 0.832 * P0 -0.631) %>% # from P0 to TLP
    dplyr::select(!c(id, Dilution, Final_Osm)) %>%
    drop_na(GCUCode)
  
  
  # pippo <- TLP %>%  only useful to examine variability across individuals
  #         group_by(Species, GCUCode) %>% 
  #         summarise(across(.cols = P0:TLP, 
  #                          list(mean=meanNA,
  #                               sd=sdNA)))
  ####### CAV ####   
  
  
  CAV <- CAV %>%
    drop_na(GCUCode) %>%
    mutate(country = as.factor(CAV$country)) %>%
    # Kmax originally in units of m2 MPa-1 s-1=m3 m-1 MPa-1 s-1 = t H2O m-1 MPa-1 s-1
    # now converted to kg H2O m-1 MPa-1 s-1
    mutate(Kmax = 1000 * Kmax) %>%
    select(!c('id', 'site', 'individual'))
  
  ####### PV ####
  
  PV <- PV %>%
    mutate(species = as.factor(species)) %>%
    mutate(GCUCode  = as.factor(GCUCode)) %>%
    mutate(country = as.factor(country)) %>%
    # SLA in m2/g; Sylvain's formula gives half the total surface area for conifers
    mutate(SLA_from_PV = case_when(
      species == "Fagus sylvatica" | species == "Populus nigra" ~ SLA,
      species == "Pinus pinaster" | species == "Pinus sylvestris" ~ SLA)) %>%
    mutate(LMA_from_PV = 1 / SLA_from_PV) %>% # in g/m2
    mutate(Pi100 = (-1) * Pi100) %>%
    mutate(Pitlp = (-1) * Pitlp) %>%
    select(!c(SLA, LMA, id)) %>%
    drop_na(GCUCode)
  
  ####### SLA ####
  
  SLA <- SLA %>%
    # SLA in m2/g; Sylvain's formula gives half the total surface area for conifers
    mutate(LA.uncorr = sla_hv) %>%
    mutate(sla_hv = case_when(
      species == "Fagus sylvatica" | species == "Populus nigra" ~ LA.uncorr,
      species == "Pinus pinaster" | species == "Pinus sylvestris" ~ LA.uncorr)) %>%
    mutate(species  = as.factor(species)) %>%
    mutate(GCUCode  = as.factor(GCUCode)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    mutate(country = as.factor(country)) %>%
    drop_na(GCUCode) %>%
    select(!c('id', 'LA.uncorr'))
  
  ####### Gmin ####
  
  Gmin <- Gmin %>%
    mutate(SLA  = as.numeric(SLA)) %>%
    # SLA in m2/g; Sylvain's formula gives half the total surface area for conifers
    mutate(SLA_from_Gmin = case_when(
      species == "Fagus sylvatica" | species == "Populus nigra" ~ SLA,
      species == "Pinus pinaster" | species == "Pinus sylvestris" ~ SLA)) %>%
    mutate(LMA_from_Gmin  = 1 / SLA_from_Gmin) %>%
    select(!c(SLA, LMA)) %>%
    drop_na(GCUCode)  %>%
    select(!c('id'))
  
  ####### isotope ####
  
isotope <- isotope %>% 
  rename(GCUCode = site.code) %>% 
  select(!plate)
  
  }



### FINAL DATA FRAMES ####
{
  ####### TimeExpdata ####
  
  TimeExpdata <- full_join(SLA, capacitance)
  
  
  TimeExpdata <- full_join(TimeExpdata, dryweights) %>%
    group_by(species, GCUCode, TreeCode) %>%
    #mutate(n.lvs = length(WP)) %>%
    #mutate(onelfWP.wgt = d_weight_leaf_wp / n.lvs) %>%
    # rev add dry mass WP leaves sampled from beginning to end of experiment
    #mutate(dry_cumlfWP.wgt = rev(cumsum(onelfWP.wgt))) %>%
    # this dry varying leaf weight useful later on to scale transpiration by actual leaf areas
    dplyr::select(!c(measure_num, eq_time)) %>%
    drop_na(GCUCode)
  
  
  TimeExpdata <- full_join(TimeExpdata, upscaling) 
  
  TimeExpdata <- full_join(TimeExpdata, partitioning)
  
  TimeExpdata <- full_join(TimeExpdata, HV)
  
  TimeExpdata <- TimeExpdata %>%
    group_by(species, GCUCode, TreeCode) %>%
    drop_na(GCUCode) %>% 
    mutate(Leaf.area.CAP = sla_hv * d_mass_leaves) %>%
    mutate(Cum_water_loss = first(weight) - weight)  %>% # subtracts saturated weight
    # mutate_at(c('Cum_water_loss'), ~.- nth(., 2))  %>% # -nth(2) subtracts the second number from water loss by group
    mutate(Cum_water_loss.LA = (first(weight) - weight) / Leaf.area.CAP ) %>% # subtracts saturated weight
    mutate(Cum_water_loss.mass = (first(weight) - weight) / d_mass_leaves ) %>% # subtracts saturated weight
    mutate(M_br_fresh = s_mass_branch - Cum_water_loss) %>%
    mutate(M_br_dry = d_mass_bark + d_mass_wood + d_mass_leaves ) %>%
    mutate(WC_branch = (M_br_fresh - M_br_dry)) %>%
    mutate(RWC_branch = (M_br_fresh - M_br_dry) / (s_mass_branch - M_br_dry)) %>%
    mutate(RWD_branch = 100 * (1 - RWC_branch)) %>%
    mutate(inv_postv_WP = -1 / WP)
  
  TimeExpdata <- full_join(TimeExpdata, Gmin)
  
  
  
  ####### TreeData #####
  
  
  TreeData <- full_join(WD, dryweights)
  TreeData <- full_join(TreeData, upscaling)
  TreeData <- full_join(TreeData, partitioning)
  TreeData <- full_join(TreeData, TLP)
  TreeData <- full_join(TreeData, CAV)
  # TreeData <- full_join(TreeData, PV)
  TreeData <- full_join(TreeData, SLA)
  TreeData <- full_join(TreeData, HV)
  TreeData <- full_join(TreeData, Gmin)
  
  
  IndivTree <- IndivTree %>%
    mutate(Species = as.character(Species)) %>%
    rename(species = Species) %>%
    mutate(country = as.factor(country)) %>%
    mutate(GCUCode = as.factor(GCUCode)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    mutate(Asw = pi * (core_lg^2 - (core_lg - sap_lg)^2) ) %>%
    mutate(Crwn_Sz  = (e_crown + w_crown) * (s_crown + n_crown) ) %>%
    mutate(Crwn_Vol = Crwn_Sz * ht) %>%
    dplyr::select(! c(n_crown, e_crown, s_crown, w_crown,
                      core_lg, sap_lg, id, type, status, rmk, pith) ) %>%
    drop_na(GCUCode)
  
  
  TreeData <- full_join(TreeData, IndivTree)
  
  
  # water mass fractions by tissues
  TreeData <- TreeData %>%
    mutate(pct_bark_stem_drymass    = d_mass_bark_in_stem * 100) %>%
    mutate(pct_bark_stem_freshmass  = f_mass_bark_in_stem * 100) %>%
    mutate(pct_bark_stem_saturmass  = s_mass_bark / s_mass_stem * 100) %>%
    rename(pct_release_bark    = release_bark) %>%
    rename(pct_release_wood    = release_wood) %>%
    rename(pct_release_leaves  = release_leaves) %>%
    mutate(d_mass_stem = (d_mass_bark + d_mass_wood)) %>%
    mutate(d_mass_branch = (d_mass_bark + d_mass_wood + d_mass_leaves)) %>% 
    mutate(pct_leaf_stem_drymass = 100 * d_mass_leaves / d_mass_stem) %>%
    mutate(pct_leaf_branch_drymass = 100 * d_mass_leaves / d_mass_branch) %>%
    # KL remains in Kmax units of kg H2O m-1 MPa-1 s-1, since HV ub units of cm2/cm2
    # kg H2O m-1 MPa-1 s-1 = 1000 * g H2O m m-2 MPa-1 s-1, where m-2 is now of leaf area
    mutate(KL = 1000 * Kmax * Uncorr_HV) %>%
    # Kh converted to g H2O m MPa-1 s-1 (wood csa in cm2)
    mutate(Kh = 1000 * Kmax * wood_csa/10000) %>%
    rename(WD = wood_density) %>%
    dplyr::select(!c(wat_loss_wood_sample, wat_loss_1_leaf_sample, wat_loss_bark_sample,
                     f_mass_bark_in_stem, s_mass_stem)) %>%
    mutate(pct_leaf_branch_saturmass = 100 * s_mass_leaves / s_mass_branch,
           pct_bark_branch_saturmass = 100 * s_mass_bark   / s_mass_branch,
           pct_wood_branch_saturmass = 100 * s_mass_wood   / s_mass_branch)
  
  
  TreeData <- full_join(TreeData, 
                        TimeExpdata %>%
                          group_by(species, GCUCode, TreeCode) %>%
                          summarise(Leaf_area_CAP = meanNA(Leaf.area.CAP))
  )
  
  
    CAP0 <- TimeExpdata %>%
    group_by(species, GCUCode, TreeCode) %>%
    drop_na(GCUCode, WP, Cum_water_loss) %>% 
    do(as.data.frame(rbind((-1) * summary(lm(Cum_water_loss ~ WP,data=.))$coefficients[-1,]))) %>%
    select(!c('Std. Error', 't value', 'Pr(>|t|)')) %>%
    rename(Cap = Estimate)
  
  
  CAP1 <- TimeExpdata %>%
    group_by(species, GCUCode, TreeCode) %>%
    drop_na(GCUCode, WP, RWC_branch) %>% 
    # gives almost the same result as following line
    # mutate(Cap = water.release.branch / (fresh.leaf.WP-saturated.leaf.WP)) %>%
    do(as.data.frame(rbind(summary(lm(RWC_branch ~ WP,data=.))$coefficients[-1,]))) %>%
    select(!c('Std. Error', 't value', 'Pr(>|t|)')) %>%
    rename(Cap_RWC = Estimate) 

  
  CAP2 <- TimeExpdata %>%
    group_by(species, GCUCode, TreeCode) %>%
      mutate(Cap_mass = Cum_water_loss / d_weight_total) %>%
      drop_na(GCUCode, Cap_mass, WP) %>% 
      do(as.data.frame(rbind((-1) * summary(lm(Cap_mass ~ WP,data=.))$coefficients[-1,]))) %>%
    select(!c('Std. Error', 't value', 'Pr(>|t|)')) %>%
    rename(Cap_mass = Estimate) 
  
    
  CAP3 <- TimeExpdata %>%
      group_by(species, GCUCode, TreeCode) %>%
      mutate(Cap_LA = Cum_water_loss / Leaf.area.CAP ) %>%
      drop_na(GCUCode, Cap_LA, WP) %>% 
      do(as.data.frame(rbind((-1) * summary(lm(Cap_LA ~ WP,data=.))$coefficients[-1,]))) %>%
      select(!c('Std. Error', 't value', 'Pr(>|t|)')) %>%
      rename(Cap_LA = Estimate) 
    
  
  TreeData <- full_join(TreeData, CAP0)
  TreeData <- full_join(TreeData, CAP1)
  TreeData <- full_join(TreeData, CAP2)
  TreeData <- full_join(TreeData, CAP3)
  
  
  
  # standardise the data
  TreeData_std <- TreeData %>%
    select(c(species, GCUCode, TreeCode,
             Uncorr_HV,
             Cap, Cap_RWC, Cap_LA, Cap_mass,
             P50, P88, slope, Kmax, KL, Kh,
             sla_hv, WD, gminSlope)) %>%
    rename(SLA = sla_hv,
           HV = Uncorr_HV,
           Gmin = gminSlope) %>%
    pivot_longer(., cols = c(
      HV,
      Cap, Cap_RWC, Cap_LA, Cap_mass, 
      P50, P88, slope, Kmax, KL, Kh,
      SLA, WD, Gmin),
      names_to = 'variable', values_to = 'values') %>%
    group_by(species, GCUCode, variable) %>%
    mutate(values = (values - meanNA(values)) / sdNA(values)) %>%
    group_by(species, GCUCode, TreeCode) %>%
    pivot_wider(., names_from = 'variable', values_from = 'values') 

  # standardise the data
  TreeData_scld <- TreeData %>%
    select(c(species, GCUCode, TreeCode,
             Uncorr_HV,
             Cap, Cap_RWC, Cap_LA, Cap_mass,
             P50, P88, slope, Kmax, KL, Kh,
             sla_hv, WD, gminSlope)) %>%
    rename(SLA = sla_hv,
           HV = Uncorr_HV,
           Gmin = gminSlope) %>%
    pivot_longer(., cols = c(
      HV,
      Cap, Cap_RWC, Cap_LA, Cap_mass, 
      P50, P88, slope, Kmax, KL, Kh,
      SLA, WD, Gmin),
      names_to = 'variable', values_to = 'values') %>%
    group_by(species, GCUCode, variable) %>%
    mutate(values = (values - meanNA(values))) %>%
    group_by(species, GCUCode, TreeCode) %>%
    pivot_wider(., names_from = 'variable', values_from = 'values') 
  
}

pippo <- TreeData %>% 
  select('country','species', 'GCUCode', 'TreeCode','id',
         'P0', 'TLP', 'P50', 'P12', 'P88', 'slope', 'Kmax', 
         'sla_hv', 'Uncorr_HV', 'Wood_HV', 'SLA_from_HV', 'WD', 
         'gminSlope', 'Cap_RWC', 'Cap_mass', 'Cap_LA')




setwd("D:/Dropbox/WP2/Data/2-Curated_data")
write.csv(pippo, file='deliverable.csv')



  ####### __________PCA ANALYSIS ALL TRAITS ___________________________________________ #####
  
  library("factoextra")
  

  pcr_GCU <- TreeData %>%
    mutate(species = as.factor(species)) %>%
    rename(SLA = sla_hv,
           HV = Uncorr_HV,
           Gmin = gmin) %>%
    select(c(species, GCUCode,
             HV,
             Cap_RWC, Cap_LA, 
             P50, P88, slope, Kmax, 
             SLA, WD, Gmin)) %>%
    group_by(species, GCUCode) %>%
    # select(!TreeCode) %>%
  drop_na(c(species, GCUCode,
            HV,
            Cap_RWC, Cap_LA, 
            P50, P88, slope, Kmax, 
            SLA, WD, Gmin)) %>%
    summarise(across(.cols = everything(), meanNA)) %>% 
    ungroup() 
  
  
  pcr_Tree <- TreeData_std %>%
    mutate(species = as.factor(species)) %>%
    # rename(SLA = sla_hv,
    #        HV = Uncorr_HV,
    #        Gmin = gmin) %>%
    select(c(species, GCUCode,
           HV,
           Cap_RWC, Cap_LA, 
           P50, P88, slope, Kmax, 
           SLA, WD, Gmin)) %>%
    drop_na(c(species, GCUCode,
              HV,
              Cap_RWC, Cap_LA, 
              P50, P88, slope, Kmax, 
              SLA, WD, Gmin)) %>%
    ungroup()
  
  summary(prcomp(pcr_GCU %>%
                     select(!c(species, GCUCode)), scale = TRUE))
  prcomp(pcr_GCU %>%
                      select(!c(species, GCUCode)), scale = TRUE)$rotation
  
  summary(prcomp(pcr_Tree %>%
                     select(!c(species, 
                               TreeCode,
                               GCUCode)), scale = TRUE))
  
  prcomp(pcr_Tree %>%
                      select(!c(species, 
                                TreeCode,
                                GCUCode)), scale = TRUE)$rotation
  
  res.pca <- prcomp(pcr_Tree %>%
                      select(!c(species, 
                                TreeCode,
                                GCUCode)), scale = TRUE)
  
  biplot(prcomp(pcr_Tree%>%
                  select(!c(species, GCUCode)), scale = TRUE))
  
  fviz_pca_biplot(res.pca, repel = TRUE, geom = c("point"),
                  col.var = "#2E9FDF", # Variables color
                  col.ind = "#696969"  # Individuals color
  )
  
  pca_GCU <- cbind(pcr_GCU,
                   data.frame(princomp(pcr_GCU%>%
                                         select(!c(species, GCUCode)),
                                     scale = TRUE)$scores[,1:4])) %>%
    rename(Score1 =Comp.1,
           Score2 =Comp.2,
           Score3 =Comp.3,
           Score4 =Comp.4) %>%
    group_by(species) %>%
    select(!c(GCUCode)) %>%
    summarise(across(.cols = everything(), meanNA))


  pca_Tree <- cbind(pcr_Tree,
                    data.frame(princomp(pcr_Tree%>%
                                          select(!c(species, 
                                                    TreeCode,
                                                    GCUCode)))$scores[,1:4])) %>%
    rename(Score1 =Comp.1,
           Score2 =Comp.2,
           Score3 =Comp.3,
           Score4 =Comp.4)
  
  loads <-  data.frame(princomp(pcr_Tree%>%
                                  select(!c(species, 
                                            TreeCode,
                                            GCUCode)))$loadings[1:10,1:4]) %>%
    rename(Load1 =Comp.1,
           Load2 =Comp.2,
           Load3 =Comp.3,
           Load4 =Comp.4) %>%
    rownames_to_column()

  
  
  My_Theme = theme(
    axis.title.x = element_text(size=rel(1.0)),
    axis.text.x  = element_text(size=rel(1.5)),
    axis.title.y = element_text(size=rel(1.0)),
    axis.text.y  = element_text(size=rel(1.5)),
    title = element_text(size=rel(2.0)))
  
  
  amplftion <- 10
  pca_Tree %>%
    mutate(Spp = fct_recode(species, 'Pp'='Pinus pinaster')) %>%
    mutate(Spp = fct_recode(Spp, 'Pn'='Populus nigra')) %>%
    ggplot()  + 
    geom_point(aes(x=Score1, # divide by variance of eigenvectors
                   y=Score2,
                   color=species,
                   shape = species),
               size=4) +
    # geom_point(data =pca_GCU, aes(x=Score1, # divide by variance of eigenvectors
    #                               y=Score2),
    #            size=6) +
    # geom_text_repel(aes(x=Score1/2.56^2, # divide by variance of eigenvectors
    #                     y=Score2/1.34^2,
    #                     group=species,
    #                     label = Spp),
    #                 box.padding   = 0.35,
    #               point.padding = 0.2,
    #                 segment.color = 'white') +
    # geom_text_repel(data=loads, aes(x=Load1*amplftion,
    #                                 y=Load2*amplftion,
    #                                 label = rowname),
    #                 size=6,
    #                 box.padding   = 0.35,
    #                 point.padding = 0.5,
    #                 segment.color = 'white') +
    geom_segment(data=loads, aes(x=0,
                                 y=0,
                                 xend=Load1*amplftion,
                                 yend=Load2*amplftion),
                 color='black',
                 arrow = arrow(type = "closed", ends = "last",
                               length=unit(0.3, "cm"))
    ) +
    theme_classic() +
    My_Theme + 
    guides(colour = guide_legend(override.aes = list(size=4))) +
    # xlim(0,500) +
    # ylim(-5,1) +
    labs(title = "Trait covariation") +
    labs(x = expression('PCA Axis 1 (' ~ R^2 ~ '= 24%)'),
         y = expression('PCA Axis 2 (' ~ R^2 ~ '= 17%)'))
  
  
  ####### __________ANOVA ANALYSIS LEAF/WOOD ECONOMICS TRAITS _________________________ #####

My_Theme2 = theme(
  axis.title.x = element_text(size=rel(1.2)),
  axis.text.x = element_text(size=rel(1.2)),
  axis.title.y = element_text(size=rel(1.5)),
  axis.text.y = element_text(size=rel(2)),
  title = element_text(size=rel(2.0)))



# Wood density
{
  
m <- lm(wood_density  ~ GCUCode, data = TreeData)

#pippo <- TreeData %>% filter(Species=='Pinus pinaster')
#anova(lm(wood_density ~ GCUCode, data = pippo))
#pippo <- TreeData %>% filter(Species=='Populus nigra')
#anova(lm(wood_density ~ GCUCode, data = pippo))
#pippo <- TreeData %>% filter(Species=='Pinus sylvestris')
#anova(lm(wood_density ~ GCUCode, data = pippo) 
#pippo <- TreeData %>% filter(Species=='Fagus sylvatica')
#anova(lm(wood_density ~ GCUCode, data = pippo)) 
m1<- as.data.frame(emmeans(m, specs = 'GCUCode'))

m1 <- left_join(m1, TreeData %>% 
                  select( Species, GCUCode) %>%
                  group_by(Species) %>%
                  summarise(Species = unique(Species),
                            GCUCode = unique(GCUCode)), by = 'GCUCode')

vp <- viewport(x = 0.3,
  w = 0.8, h = 0.8, 
               angle = 90, gp = gpar(col="black"))

p1 <- m1 %>%
  filter(Species=='Pinus pinaster') %>%
  ggplot(aes(x = GCUCode, y = emmean, color = GCUCode)) +
  geom_bar(stat = "identity", fill="white")+
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL, 
                    color = GCUCode),
                width=0.2, size=2) +
  ggtitle("Pinus pinaster")  +
  xlab("") +
  ylab("") +
  annotate("text", 
           x = c(11),
           y = c(0.55),
           color = "black", 
           size = 6, 
           angle =0, 
           label = 'P < 0.0001' ) +
  theme_classic() +
  scale_y_continuous(breaks = c(seq(from = 0, to = 0.5, by = 0.1))) +
  scale_y_break(c(0.1, 0.3), ticklabels = c(0.3, 0.4, 0.5)) +
  My_Theme2 +
  theme(legend.position="none")

p2 <- m1 %>%
  filter(Species=='Populus nigra') %>%
  ggplot(aes(x = GCUCode, y = emmean, color = GCUCode)) +
  geom_bar(stat = "identity", fill="white")+
  geom_errorbar(aes(ymin = lower.CL,
                    ymax = upper.CL, 
                    color = GCUCode),
                width=0.2, size=2) +
  ggtitle("Populus nigra")  +
  ylab("") +
  annotate("text", 
           x = c(14),
           y = c(0.55),
           color = "black", 
           size = 6, 
           angle =0, 
           label = 'P < 0.0001' ) +
  theme_classic() +
  scale_y_continuous(breaks = c(seq(from = 0, to = 0.5, by = 0.1))) +
  scale_y_break(c(0.1, 0.3), ticklabels = c(0.3, 0.4, 0.5)) +
  My_Theme2 +
  theme(legend.position="none")

p0 <- grid.text("Wood density, g/cm3", x = 0.5,
                y = 1.15, just = c("center", "bottom"),
                gp = gpar(fontsize=24), vp = vp)


  lay <- rbind(c(1, 2),
               c(1, 3)
  )
  
  grid.arrange(p0, 
               p1, p2,
               nrow =2, ncol = 2, 
               widths = c(0.04, 1), 
               heights= c(1, 1),
               layout_matrix = lay)
  
  
}

# SLA
{
  
  m <- lm(sla_hv  ~ GCUCode, data = TreeData)
  
  pippo <- TreeData %>% filter(Species=='Pinus pinaster')
  anova(lm(sla_hv ~ GCUCode, data = pippo))
  pippo <- TreeData %>% filter(Species=='Populus nigra')
  anova(lm(sla_hv ~ GCUCode, data = pippo))
  pippo<-TreeData %>% filter(Species=='Fagus sylvatica')
  anova(lm(sla_hv ~ GCUCode, data = pippo))
  pippo<-TreeData %>% filter(Species=='Pinus sylvestris')
  anova(lm(sla_hv ~ GCUCode, data = pippo))
  
  m1<- as.data.frame(emmeans(m, specs = 'GCUCode'))
  
  m1 <- left_join(m1, TreeData %>% 
                    select( Species, GCUCode) %>%
                    group_by(Species) %>%
                    summarise(Species = unique(Species),
                              GCUCode = unique(GCUCode)), by = 'GCUCode')
  
  vp <- viewport(x = 0.3,
                 w = 0.8, h = 0.8, 
                 angle = 90, gp = gpar(col="black"))
  
  p1 <- m1 %>%
    filter(Species=='Pinus pinaster') %>%
    ggplot(aes(x = GCUCode, y = emmean, color = GCUCode)) +
    geom_bar(stat = "identity", fill="white")+
    geom_errorbar(aes(ymin = lower.CL,
                      ymax = upper.CL, 
                      color = GCUCode),
                  width=0.2, size=2) +
    ggtitle("Pinus pinaster")  +
    xlab("") +
    ylab("") +
    annotate("text", 
             x = c(11),
             y = c(0.012),
             color = "black", 
             size = 6, 
             angle =0, 
             label = 'P < 0.0001' ) +
    theme_classic() +
    My_Theme2 +
    scale_y_continuous(breaks = c(seq(from = 0, to = 0.015, by = 0.005))) +
    scale_y_break(c(0.001, 0.004), ticklabels = c(0.005, 0.010)) +
    theme(legend.position="none")
  
  p2 <- m1 %>%
    filter(Species=='Populus nigra') %>%
    ggplot(aes(x = GCUCode, y = emmean, color = GCUCode)) +
    geom_bar(stat = "identity", fill="white")+
    geom_errorbar(aes(ymin = lower.CL,
                      ymax = upper.CL, 
                      color = GCUCode),
                  width=0.2, size=2) +
    ggtitle("Populus nigra")  +
    ylab("") +
    annotate("text", 
             x = c(14),
             y = c(0.015),
             color = "black", 
             size = 6, 
             angle =0, 
             label = 'P < 0.0001' ) +
    theme_classic() +
    scale_y_continuous(breaks = c(seq(from = 0, to = 0.015, by = 0.005))) +
    scale_y_break(c(0.002, 0.008), ticklabels = c(0.010, 0.015)) +
    My_Theme2 +
    theme(legend.position="none")
  
  
  lay <- rbind(c(1, 2),
               c(1, 3)
  )
  
  grid.arrange(p0, 
               p1, p2,
               nrow =2, ncol = 2, 
               widths = c(0.02, 1), 
               heights= c(1, 1),
               layout_matrix = lay)
  
  p0 <- grid.text("Specific leaf area, cm2/g", 
                  y = 1.15, just = c("center", "top"),
                  gp = gpar(fontsize=24), vp = vp)
  
}


  
####### __________ density plots across main variables ________________________________ ####
  
  # data distribution analysis ##
  
  # SKEWNESS
  # A negative skewness indicates that the distribution is left skewed and the mean of the data 
  # is less than the median value. A positive skewness would indicate the reverse; that a distribution 
  # is right skewed, .i.e., biased towards higher values.
  
  # KURTOSIS
  # Negative kurtosis indicates a thin tailed distribution, positive kurtosis a fat tailed distribution.
  
  
  Kurt_Skew_tests <- TreeData %>%
    select(species, GCUCode, Cap, P50, Kmax, lma_hv, Uncorr_HV, WD) %>%
    rename(LMA = lma_hv,
           HV = Uncorr_HV) %>%
    group_by(species, GCUCode) %>%
    drop_na()  %>%
    summarise(across(
      where(is.numeric),
      list(K = kurtosis, S = skewness),
      .names = '{col}_{fn}')) %>%
    group_by(species) %>%
    summarise(across(
      where(is.numeric),
      list(mn = meanNA),
      .names = '{col}'))
  
  Kurt_Skew_tests <-   full_join (
    Kurt_Skew_tests %>%
    select(species, Cap_K, P50_K, Kmax_K, LMA_K, HV_K, WD_K) %>%
    pivot_longer(., 
                 cols = c(Cap_K, P50_K, Kmax_K, LMA_K, HV_K, WD_K),
                 names_to = 'variable', values_to = 'Kurtosis') %>% 
      mutate(variable = fct_relabel(variable, .fun = ~ gsub("_K", "", .x, fixed = TRUE) ) ) ,
    Kurt_Skew_tests %>%
      select(species, Cap_S, P50_S, Kmax_S, LMA_S, HV_S, WD_S) %>%
      pivot_longer(., 
                   cols = c(Cap_S, P50_S, Kmax_S, LMA_S, HV_S, WD_S),
                   names_to = 'variable', values_to = 'Skewness') %>% 
      mutate(variable = fct_relabel(variable, .fun = ~ gsub("_S", "", .x, fixed = TRUE) ) )
  ) %>%
    mutate(Kurtosis = round(Kurtosis, 2),
           Skewness = round(Skewness, 2))
    

        
  #____________________________________________________________________________-
  
  TreeData_long <-  TreeData %>%
    select(species, Cap, P50, Kmax, lma_hv, Uncorr_HV, WD) %>%
    rename(LMA = lma_hv,
           HV = Uncorr_HV) %>%
    pivot_longer(., 
                 cols = c(Cap, P50, Kmax, LMA, HV, WD),
      names_to = 'variable', values_to = 'values') %>%
    group_by(species, variable) %>%
    mutate(values = (values - meanNA(values)) / sdNA(values))
  
  
  ggplot(TreeData_long, aes(x=values, 
                            fill=variable)) + 
    geom_density(alpha=0.5) +
    geom_text(data = Kurt_Skew_tests,
              mapping = aes(x = -4, y = 0.45, label = Kurtosis),
              hjust   = 'right',
              vjust   = -1) +
    annotate("text", x= -4.5, y= 0.8, label= "Kurt", size = 4) +
    geom_text(data = Kurt_Skew_tests,
              mapping = aes(x = 5, y = 0.45, label = Skewness),
              hjust   = 'right',
              vjust   = -1) +
    annotate("text", x= 4, y= 0.8, label= "Skew", size = 4) +
    theme(
      strip.text.x = element_text(size = 14, face = "bold"),
      strip.text.y = element_text(size = 14, face = "bold") ) +
    facet_grid(variable ~ species)
  
  
### TRADE-OFF ANALYSES ####
  {
    ##### SAFETY-WOOD DENSITY trade-off ____________________________________________________####
    TreeData <- full_join(TreeData, TreeData %>%
                            group_by(species, GCUCode) %>%
                            select(species, GCUCode, TreeCode, 
                                   Kmax, KL, Kh, P50, Cap, Cap_LA, Cap_mass, WD) %>%
                            summarise(across(where(is.numeric),
                                             meanNA, 
                                             .names = 'GCU_{col}'))
    )
    
    TreeData <- TreeData %>%
      mutate(ind_Kmax = Kmax -         GCU_Kmax,
             ind_KL       = KL -       GCU_KL,
             ind_Kh       = Kh -       GCU_Kh,
             ind_P50      = P50 -      GCU_P50,
             ind_Cap      = Cap -      GCU_Cap,
             ind_Cap_LA   = Cap_LA -   GCU_Cap_LA,
             ind_Cap_mass = Cap_mass - GCU_Cap_mass,
             ind_WD       = WD -       GCU_WD )
    
    # using individual departures for both x and y variable
    m0 <-  lmer(P50 ~ GCU_WD + ind_WD  +
                  (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    # using individual departures only for x variable
    m0 <-  lmer(Kmax ~ GCU_WD + ind_WD  + 
                  (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    # using individual departures for both x and y variable
    m0 <-  lmer(KL ~ GCU_WD + ind_WD  +
                  (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    # GCU_WD also HIGHLY significant
    m0 <-  lmer(Kh ~ GCU_WD + ind_WD  + 
                  (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    # using individual departures only for x variable
    m0 <-  lmer(Cap ~ GCU_WD + ind_WD  + 
                  (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    # using individual departures only for x variable
    m0 <-  lmer(Cap_LA ~ GCU_WD + ind_WD  + 
                  (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    # using individual departures only for x variable
    m0 <-  lmer(Cap_mass ~ GCU_WD + ind_WD  + 
                  (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    fit <- m0@frame
    fit$fit <-predict(m0, re.form= ~ (1|species:GCUCode), 
                      na.action = na.pass)
    
    
    pippo <- TreeData %>%
      group_by(species, GCUCode) %>%
      select(Kmax, KL, Kh, P50, Cap, Cap_LA, Cap_mass, WD) %>%
      summarise(across(where(is.numeric),meanNA, 
                       .names = '{col}'))
    
    # proportion of tissue remains important (% leaf in branch)
    m1 <-  lmer(P50 ~ WD +
                  (1 |species), 
                na.action = na.omit, data = pippo, REML = TRUE)
    
    m1 <-  lmer(Kmax ~ WD +
                  (1 |species), 
                na.action = na.omit, data = pippo, REML = TRUE)
    
    m1 <-  lmer(KL ~ WD +
                  (1 |species), 
                na.action = na.omit, data = pippo, REML = TRUE)
    
    m1 <-  lmer(Kh ~ WD +
                  (1 |species), 
                na.action = na.omit, data = pippo, REML = TRUE)
    
    m1 <-  lmer(Cap ~ WD +
                  (1 |species), 
                na.action = na.omit, data = pippo, REML = TRUE)
    
    m1 <-  lmer(Cap_LA ~ WD +
                  (1 |species), 
                na.action = na.omit, data = pippo, REML = TRUE)
    
    m1 <-  lmer(Cap_mass ~ WD +
                  (1 |species), 
                na.action = na.omit, data = pippo, REML = TRUE)
    
    fit1 <- m1@frame
    fit1$fit <-predict(m1, re.form= ~ (1|species), 
                       na.action = na.pass)
    
    anova(m0)
    summary(m0)
    AIC(m0)
    r.squaredGLMM(m0)
    ranova(m0, reduce.terms = TRUE)
    confint(m0)
    
    My_Theme = theme(
      axis.title.x = element_text(size=rel(1.2)),
      axis.text.x = element_text(size=rel(1.2)),
      axis.title.y = element_text(size=rel(1.2)),
      axis.text.y = element_text(size=rel(2)),
      title = element_text(size=rel(2.0)))
    
    # tree level
    p0<-  TreeData %>%
      ggplot(aes(x = ind_WD,
                 y = Kmax,
                 color = species)) +
      geom_point(size=2) +
      geom_line(data=fit, 
                aes(x=ind_WD, 
                    y=fit,
                    group=GCUCode,
                    color=species), 
                size=0.2, show.legend = FALSE) +
      theme_classic() +
      My_Theme +
      labs(title = expression('Hydraulic efficiency-Wood ES trade-off, ' ~ R^2 ~ '=0.01 (0.35)')) +
      xlab('Wood density') +
      ylab('Xylem specific conductivity') +
      annotate("text", x= -0.16, y= 4.2, label= "light wood", size =6) +
      annotate("text", x= -0.16, y= 4, label= "efficient", size =6) +
      annotate("text", x= 0.2, y= 1.0, label= "dense wood", size =6) +
      annotate("text", x= 0.2, y= 0.8, label= "inefficient", size =6) +
      xlim(-0.25,0.25) +
      ylim(0,6)
    
    # GCU level
    p1<-  TreeData %>%
      group_by(species, GCUCode) %>%
      select(P50, WD) %>%
      summarise(across(where(is.numeric),meanNA, 
                       .names = '{col}')) %>%
      drop_na() %>%
      ggplot(aes(x = WD,
                 y = P50,
                 color = species)) +
      geom_point(size=4) +
      geom_line(data=fit1, 
                aes(x=WD, y=fit,
                    group=species,
                    color=species), 
                size=0.2, show.legend = FALSE) +
      theme_classic() +
      My_Theme +
      labs(title = "Hydraulic safety-Wood ES trade-off") +
      xlab('Wood density') +
      ylab(expression('Vulnerability to embolism')) + 
      annotate("text", x= 0.4, y= -1.6, label= "vulnerable", size =6) +
      annotate("text", x= 0.4, y= -1.7, label= "light wood", size =6) +
      annotate("text", x= 0.6, y= -3.9, label= "safe", size =6) +
      annotate("text", x= 0.6, y= -4.0, label= "dense wood", size =6) +
      annotate("text", x=0.6, y= -2, 
               label= list('paste(R^2, "= 0.03 (0.95)")'),
               parse = TRUE, size = 16 / .pt) +
      xlim(0.38,0.65) +
      ylim(-4,-1.6)
    
    # GCU level
    TreeData %>%
      group_by(species, GCUCode) %>%
      select(Cap, WD) %>%
      summarise(across(where(is.numeric),meanNA, 
                       .names = '{col}')) %>%
      drop_na() %>%
      ggplot(aes(x = WD,
                 y = Cap,
                 color = species)) +
      geom_point(size=4) +
      geom_line(data=fit1, 
                aes(x=WD, y=fit,
                    group=species,
                    color=species), 
                size=0.2, show.legend = FALSE) +
      theme_classic() +
      My_Theme +
      labs(title = "Water storage- Wood ES trade-off") +
      xlab('Wood density') +
      ylab(expression('Branch capacitance')) + 
      annotate("text", x= 0.4, y= 36, label= "Avoidance", size =6) +
      annotate("text", x= 0.4, y= 32, label= "light wood", size =6) +
      annotate("text", x= 0.6, y= 6, label= "Non-avoidance", size =6) +
      annotate("text", x= 0.6, y= 4, label= "dense wood", size =6) +
      annotate("text", x=0.6, y= 32, 
               label= list('paste(R^2, "= 0.12 (0.85)")'),
               parse = TRUE, size = 16 / .pt) +
      xlim(0.38,0.65) +
      ylim(0, 40)
    
    lay <- rbind(c(1),
                 c(2),
                 c(3)
    )
    
    grid.arrange(p0, p1, p2,
                 nrow =3, ncol = 1, 
                 heights = c(1.2, 1,1), 
                 layout_matrix = lay)
    
    m0 <-  lmer(Kmax ~ P50 + 
                  (-1 + P50|species) + (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    m0 <-  lmer(mean_Kmax ~ mean_P50 + 
                  (1 |species), 
                na.action = na.omit, 
                data = TreeData %>%
                  group_by(species, GCUCode) %>%
                  select(P50, Kmax) %>%
                  summarise(across(where(is.numeric),meanNA, 
                                   .names = 'mean_{col}')), REML = TRUE)
    m0 <-  lm(mean_Kmax ~ mean_P50, 
              na.action = na.omit, 
              data = TreeData %>%
                group_by(species) %>%
                select(P50, Kmax) %>%
                summarise(across(where(is.numeric),meanNA, 
                                 .names = 'mean_{col}')))
    anova(m0)
    summary(m0)
    AIC(m0)
    r.squaredGLMM(m0)
    ranova(m0, reduce.terms = TRUE)
    confint(m0)
    
    
    ##### SAFETY-EFFICIENCY trade-off ____________________________________________________####
    TreeData <- full_join(TreeData, TreeData %>%
                            group_by(species, GCUCode) %>%
                            select(species, GCUCode, TreeCode, Kmax, P50) %>%
                            summarise(GCU_Kmax = meanNA(Kmax),
                                      GCU_P50 = meanNA(P50))
    )
    
    TreeData <- TreeData %>%
      mutate(ind_Kmax = (Kmax - GCU_Kmax) / 100 ) %>%
      mutate(ind_P50 = (P50 - GCU_P50) / 100 )
    
    # using individual departures for both x and y variable
    m0 <-  lmer(ind_P50 ~ GCU_Kmax + ind_Kmax  +
                  (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    # using individual departures only for x variable
    m0 <-  lmer(P50 ~ GCU_Kmax + ind_Kmax + 
                  (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    fit <- m0@frame
    fit$fit <-predict(m0, re.form= ~ (1+ind_LMA|species:GCUCode), 
                      na.action = na.pass)
    
    
    pippo <- TreeData %>%
      group_by(species, GCUCode) %>%
      select(Kmax, P50) %>%
      summarise(across(where(is.numeric),meanNA, 
                       .names = '{col}'))
    
    # proportion of tissue remains important (% leaf in branch)
    m1 <-  lmer(P50 ~ Kmax +
                  (1 |species), 
                na.action = na.omit, data = pippo, REML = TRUE)
    
    fit1 <- m1@frame
    fit1$fit <-predict(m1, re.form= ~ (1|species), 
                       na.action = na.pass)
    
    anova(m0)
    summary(m0)
    AIC(m0)
    r.squaredGLMM(m0)
    ranova(m0, reduce.terms = TRUE)
    confint(m0)
       My_Theme = theme(
      axis.title.x = element_text(size=rel(1.2)),
      axis.text.x = element_text(size=rel(1.2)),
      axis.title.y = element_text(size=rel(1.2)),
      axis.text.y = element_text(size=rel(2)),
      title = element_text(size=rel(2.0)))
    
    # tree level
    p0<-  TreeData %>%
      ggplot(aes(x = P50,
                 y = Kmax,
                 color = species)) +
      geom_point(size=2) +
      theme_classic() +
      My_Theme +
      labs(title = "Safety-efficiency trade-off") +
      xlab('') +
      ylab('') +
      annotate("text", x= -1.6, y= 4.5, label= "vulnerable", size =6) +
      annotate("text", x= -1.65, y= 4, label= "efficient", size =6) +
      annotate("text", x= -4.2, y= 2, label= "safe", size =6) +
      annotate("text", x= -4.2, y= 1.6, label= "inefficient", size =6) +
      xlim(-1.4,-4.5) +
      ylim(0,5)
    
    # GCU level
    p1<-  TreeData %>%
      group_by(species, GCUCode) %>%
      select(P50, Kmax) %>%
      summarise(across(where(is.numeric),meanNA, 
                       .names = '{col}')) %>%
      ggplot(aes(x = P50,
                 y = Kmax,
                 color = species)) +
      geom_point(size=4) +
      theme_classic() +
      My_Theme +
      # labs(title = "Safety-efficiency trade-off") +
      xlab('') +
      ylab(expression('Xylem efficiency,' ~ K[max])) + 
      annotate("text", x= -1.6, y= 2.8, label= "vulnerable", size =6) +
      annotate("text", x= -1.65, y= 2.4, label= "efficient", size =6) +
      annotate("text", x= -4.2, y= 1, label= "safe", size =6) +
      annotate("text", x= -4.2, y= 0.6, label= "inefficient", size =6) +
      xlim(-1.4,-4.5) +
      ylim(0,3)
    
    # GCU level
    p2<-  TreeData %>%
      group_by(species) %>%
      select(P50, Kmax) %>%
      summarise(across(where(is.numeric),meanNA, 
                       .names = 'mean_{col}')) %>%
      ggplot(aes(x = mean_P50,
                 y = mean_Kmax,
                 color = species)) +
      geom_point(size=6) +
      theme_classic() +
      My_Theme +
      # labs(title = "Safety-efficiency trade-off") +
      xlab(expression('Xylem vulnerability,' ~ P[50])) +
      ylab('') +
      annotate("text", x= -1.6, y= 1.8, label= "vulnerable", size =6) +
      annotate("text", x= -1.65, y= 1.6, label= "efficient", size =6) +
      annotate("text", x= -4.2, y= 0.4, label= "safe", size =6) +
      annotate("text", x= -4.2, y= 0.2, label= "inefficient", size =6) +
      xlim(-1.4,-4.5) +
      ylim(0,2)
    
    lay <- rbind(c(1),
                 c(2),
                 c(3)
    )
    
    grid.arrange(p0, p1, p2,
                 nrow =3, ncol = 1, 
                 heights = c(1.2, 1,1), 
                 layout_matrix = lay)
    
    m0 <-  lmer(Kmax ~ P50 + 
                  (-1 + P50|species) + (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    m0 <-  lmer(mean_Kmax ~ mean_P50 + 
                  (1 |species), 
                na.action = na.omit, 
                data = TreeData %>%
                  group_by(species, GCUCode) %>%
                  select(P50, Kmax) %>%
                  summarise(across(where(is.numeric),meanNA, 
                                   .names = 'mean_{col}')), REML = TRUE)
    m0 <-  lm(mean_Kmax ~ mean_P50, 
              na.action = na.omit, 
              data = TreeData %>%
                group_by(species) %>%
                select(P50, Kmax) %>%
                summarise(across(where(is.numeric),meanNA, 
                                 .names = 'mean_{col}')))
    anova(m0)
    summary(m0)
    AIC(m0)
    r.squaredGLMM(m0)
    ranova(m0, reduce.terms = TRUE)
    confint(m0)
    
    
    ##### SAFETY-ACQUISITIVENESS trade-off _____________________________________________####
    My_Theme = theme(
      axis.title.x = element_text(size=rel(1.2)),
      axis.text.x = element_text(size=rel(1.2)),
      axis.title.y = element_text(size=rel(1.2)),
      axis.text.y = element_text(size=rel(2)),
      title = element_text(size=rel(2.0)))
    
    # tree level
    p0<-  TreeData %>%
      ggplot(aes(x = lma_hv,
                 y = P50,
                 color = species)) +
      geom_point(size=2) +
      theme_classic() +
      My_Theme +
      labs(title = "Safety-acquisitiveness coordination") +
      xlab('Leaf Mass per Area') +
      ylab('xylem vulnerability') +
      annotate("text", y= -1.6, x= 40, label= "vuln/acquisitive", size =6) +
      annotate("text", y= -4, x= 250, label= "safe/conservative", size =6) +
      ylim(-4.6,-1.6) +
      xlim(0,350)
    
    # GCU level
    p1<-  TreeData %>%
      group_by(species, GCUCode) %>%
      select(P50, lma_hv) %>%
      summarise(across(where(is.numeric),meanNA, 
                       .names = '{col}')) %>%
      ggplot(aes(x = lma_hv,
                 y = P50,
                 color = species)) +
      geom_point(size=4) +
      theme_classic() +
      My_Theme +
      xlab('Leaf Mass per Area') +
      ylab('xylem vulnerability') +
      annotate("text", x= -1.6, y= 0.003, label= "vuln/eff", size =6) +
      annotate("text", x= -1.65, y= 0.001, label= "vuln/ineff", size =6) +
      annotate("text", x= -4, y= 0.003, label= "safe/eff", size =6) +
      annotate("text", x= -4, y= 0.001, label= "safe/ineff", size =6) +
      xlim(-1.4,-4.5) +
      ylim(0,0.003)
    
    # GCU level
    p2<-  TreeData %>%
      group_by(species) %>%
      select(P50, Kmax) %>%
      summarise(across(where(is.numeric),meanNA, 
                       .names = 'mean_{col}')) %>%
      ggplot(aes(x = mean_P50,
                 y = mean_Kmax,
                 color = species)) +
      geom_point(size=6) +
      theme_classic() +
      My_Theme +
      scale_x_reverse() + 
      # labs(title = "Safety-efficiency trade-off") +
      xlab(expression('Xylem vulnerability,' ~ P[50])) +
      ylab('') +
      annotate("text", x= -1.6, y= 0.002, label= "vuln/eff", size =6) +
      annotate("text", x= -1.65, y= 0.0006, label= "vuln/ineff", size =6) +
      annotate("text", x= -4, y= 0.002, label= "safe/eff", size =6) +
      annotate("text", x= -4, y= 0.0006, label= "safe/ineff", size =6) +
      xlim(-1.4,-4.5) +
      ylim(0,0.002)
    
    lay <- rbind(c(1),
                 c(2),
                 c(3)
    )
    
    grid.arrange(p0, p1, p2,
                 nrow =3, ncol = 1, 
                 heights = c(1.2, 1,1), 
                 layout_matrix = lay)
    
    m0 <-  lmer(Kmax ~ P50 + 
                  (-1 + P50|species) + (1|species:GCUCode), 
                na.action = na.omit, 
                data = TreeData, REML = TRUE)
    
    m0 <-  lmer(mean_Kmax ~ mean_P50 + 
                  (1 |species), 
                na.action = na.omit, 
                data = TreeData %>%
                  group_by(species, GCUCode) %>%
                  select(P50, Kmax) %>%
                  summarise(across(where(is.numeric),meanNA, 
                                   .names = 'mean_{col}')), REML = TRUE)
    m0 <-  lm(mean_Kmax ~ mean_P50, 
              na.action = na.omit, 
              data = TreeData %>%
                group_by(species) %>%
                select(P50, Kmax) %>%
                summarise(across(where(is.numeric),meanNA, 
                                 .names = 'mean_{col}')))
    anova(m0)
    summary(m0)
    AIC(m0)
    r.squaredGLMM(m0)
    ranova(m0, reduce.terms = TRUE)
    confint(m0)
    
    
    ##### SAFETY-EFFICIENCY with KL trade-off __________________________________________####
  My_Theme = theme(
    axis.title.x = element_text(size=rel(1.2)),
    axis.text.x = element_text(size=rel(1.2)),
    axis.title.y = element_text(size=rel(1.2)),
    axis.text.y = element_text(size=rel(2)),
    title = element_text(size=rel(2.0)))
  
  # tree level
  p0<-  TreeData %>%
    ggplot(aes(x = P50,
               y = KL,
               color = species)) +
    geom_point(size=2) +
    theme_classic() +
    My_Theme +
    scale_x_reverse() + 
    labs(title = "Safety-efficiency trade-off") +
    xlab('') +
    ylab('') +
    annotate("text", x= -1.6, y= 0.004, label= "vuln/eff", size =6) +
    annotate("text", x= -1.65, y= 0.0016, label= "vuln/ineff", size =6) +
    annotate("text", x= -4, y= 0.004, label= "safe/eff", size =6) +
    annotate("text", x= -4, y= 0.0016, label= "safe/ineff", size =6) +
    xlim(-1.4,-4.5) +
    ylim(0,0.0000005)
  
  # GCU level
  p1<-  TreeData %>%
    group_by(species, GCUCode) %>%
    select(P50, KL) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = 'mean_{col}')) %>%
    ggplot(aes(x = mean_P50,
               y = mean_KL,
               color = species)) +
    geom_point(size=4) +
    theme_classic() +
    My_Theme +
    scale_x_reverse() + 
    # labs(title = "Safety-efficiency trade-off") +
    xlab('') +
    ylab(expression('Xylem efficiency per unit leaf area,' ~ K[L])) + 
    annotate("text", x= -1.6, y= 0.003, label= "vuln/eff", size =6) +
    annotate("text", x= -1.65, y= 0.001, label= "vuln/ineff", size =6) +
    annotate("text", x= -4, y= 0.003, label= "safe/eff", size =6) +
    annotate("text", x= -4, y= 0.001, label= "safe/ineff", size =6) +
    xlim(-1.4,-4.5) +
    ylim(0,0.0000005)
  
  # GCU level
  p2<-  TreeData %>%
    group_by(species) %>%
    select(P50, KL) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = 'mean_{col}')) %>%
    ggplot(aes(x = mean_P50,
               y = mean_KL,
               color = species)) +
    geom_point(size=6) +
    theme_classic() +
    My_Theme +
    scale_x_reverse() + 
    # labs(title = "Safety-efficiency trade-off") +
    xlab(expression('Xylem vulnerability,' ~ P[50])) +
    ylab('') +
    annotate("text", x= -1.6, y= 0.002, label= "vuln/eff", size =6) +
    annotate("text", x= -1.65, y= 0.0006, label= "vuln/ineff", size =6) +
    annotate("text", x= -4, y= 0.002, label= "safe/eff", size =6) +
    annotate("text", x= -4, y= 0.0006, label= "safe/ineff", size =6) +
    xlim(-1.4,-4.5) +
    ylim(0,0.0000005)
  
  lay <- rbind(c(1),
               c(2),
               c(3)
  )
  
  grid.arrange(p0, p1, p2,
               nrow =3, ncol = 1, 
               heights = c(1.2, 1,1), 
               layout_matrix = lay)
  
  m0 <-  lmer(Kmax ~ P50 + 
                (-1 + P50|species) + (1|species:GCUCode), 
              na.action = na.omit, 
              data = TreeData, REML = TRUE)
  
  m0 <-  lmer(mean_Kmax ~ mean_P50 + 
                (1 |species), 
              na.action = na.omit, 
              data = TreeData %>%
                group_by(species, GCUCode) %>%
                select(P50, Kmax) %>%
                summarise(across(where(is.numeric),meanNA, 
                                 .names = 'mean_{col}')), REML = TRUE)
  m0 <-  lm(mean_Kmax ~ mean_P50, 
            na.action = na.omit, 
            data = TreeData %>%
              group_by(species) %>%
              select(P50, Kmax) %>%
              summarise(across(where(is.numeric),meanNA, 
                               .names = 'mean_{col}')))
  anova(m0)
  summary(m0)
  AIC(m0)
  r.squaredGLMM(m0)
  ranova(m0, reduce.terms = TRUE)
  confint(m0)
  
  
  
  ##### SAFETY-EFFICIENCY with TLP trade-off ___________________________________________####
  My_Theme = theme(
    axis.title.x = element_text(size=rel(1.2)),
    axis.text.x = element_text(size=rel(1.2)),
    axis.title.y = element_text(size=rel(1.2)),
    axis.text.y = element_text(size=rel(2)),
    title = element_text(size=rel(2.0)))
  
  # tree level
  p0<-  TreeData %>%
    ggplot(aes(x = Pitlp,
               y = P50,
               color = species)) +
    geom_point(size=2) +
    theme_classic() +
    My_Theme +
    # scale_x_reverse() + 
    # scale_y_reverse() + 
    labs(title = "Stomatal safety-Xylem safety coordination") +
    ylab(expression('xylem vulnerability, ' ~ P[50])) +
    xlab('Turgor loss point') +
    geom_abline(intercept=0, slope =1) +
    # annotate("text", x= -1.6, y= 0.004, label= "vuln/eff", size =6) +
    # annotate("text", x= -1.65, y= 0.0016, label= "vuln/ineff", size =6) +
    # annotate("text", x= -4, y= 0.004, label= "safe/eff", size =6) +
    # annotate("text", x= -4, y= 0.0016, label= "safe/ineff", size =6) +
    xlim(-5, 0) +
    ylim(-5, 0)
  
  # GCU level
  p1<-  TreeData %>%
    group_by(species, GCUCode) %>%
    select(P50, Kmax) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = 'mean_{col}')) %>%
    ggplot(aes(x = mean_P50,
               y = mean_Kmax,
               color = species)) +
    geom_point(size=4) +
    theme_classic() +
    My_Theme +
    scale_x_reverse() + 
    # labs(title = "Safety-efficiency trade-off") +
    xlab('') +
    ylab(expression('Xylem efficiency,' ~ K[max])) + 
    annotate("text", x= -1.6, y= 0.003, label= "vuln/eff", size =6) +
    annotate("text", x= -1.65, y= 0.001, label= "vuln/ineff", size =6) +
    annotate("text", x= -4, y= 0.003, label= "safe/eff", size =6) +
    annotate("text", x= -4, y= 0.001, label= "safe/ineff", size =6) +
    xlim(-1.4,-4.5) +
    ylim(0,0.003)
  
  # GCU level
  p2<-  TreeData %>%
    group_by(species) %>%
    select(P50, Kmax) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = 'mean_{col}')) %>%
    ggplot(aes(x = mean_P50,
               y = mean_Kmax,
               color = species)) +
    geom_point(size=6) +
    theme_classic() +
    My_Theme +
    scale_x_reverse() + 
    # labs(title = "Safety-efficiency trade-off") +
    xlab(expression('Xylem vulnerability,' ~ P[50])) +
    ylab('') +
    annotate("text", x= -1.6, y= 0.002, label= "vuln/eff", size =6) +
    annotate("text", x= -1.65, y= 0.0006, label= "vuln/ineff", size =6) +
    annotate("text", x= -4, y= 0.002, label= "safe/eff", size =6) +
    annotate("text", x= -4, y= 0.0006, label= "safe/ineff", size =6) +
    xlim(-1.4,-4.5) +
    ylim(0,0.002)
  
  lay <- rbind(c(1),
               c(2),
               c(3)
  )
  
  grid.arrange(p0, p1, p2,
               nrow =3, ncol = 1, 
               heights = c(1.2, 1,1), 
               layout_matrix = lay)
  
  m0 <-  lmer(Kmax ~ P50 + 
                (-1 + P50|species) + (1|species:GCUCode), 
              na.action = na.omit, 
              data = TreeData, REML = TRUE)
  
  m0 <-  lmer(mean_Kmax ~ mean_P50 + 
                (1 |species), 
              na.action = na.omit, 
              data = TreeData %>%
                group_by(species, GCUCode) %>%
                select(P50, Kmax) %>%
                summarise(across(where(is.numeric),meanNA, 
                                 .names = 'mean_{col}')), REML = TRUE)
  m0 <-  lm(mean_Kmax ~ mean_P50, 
            na.action = na.omit, 
            data = TreeData %>%
              group_by(species) %>%
              select(P50, Kmax) %>%
              summarise(across(where(is.numeric),meanNA, 
                               .names = 'mean_{col}')))
  anova(m0)
  summary(m0)
  AIC(m0)
  r.squaredGLMM(m0)
  ranova(m0, reduce.terms = TRUE)
  confint(m0)
  
  
  
  ##### SAFETY-CAPACITANCE trade-off        ____________________________________________####
  My_Theme = theme(
    axis.title.x = element_text(size=rel(1.2)),
    axis.text.x = element_text(size=rel(1.2)),
    axis.title.y = element_text(size=rel(1.2)),
    axis.text.y = element_text(size=rel(2)),
    title = element_text(size=rel(2.0)))
  
  # tree level
  p0<-  TreeData %>%
    ggplot(aes(x = P50,
               y = Cap_RWC,
               color = species)) +
    geom_point(size=2) +
    theme_classic() +
    My_Theme +
    scale_x_reverse() + 
    labs(title = "Safety-storage trade-off") +
    xlab('') +
    ylab('') +
    annotate("text", x= -1.6, y= 0.4, label= "vuln/buffer", size =6) +
    annotate("text", x= -1.65, y= 0.06, label= "vuln/not buf", size =6) +
    annotate("text", x= -4, y= 0.4, label= "safe/buffer", size =6) +
    annotate("text", x= -4, y= 0.06, label= "safe/not bff", size =6) +
    xlim(-1.4,-4.5) +
    ylim(0,0.4)
  
  # GCU level
  p1<-  TreeData %>%
    group_by(species, GCUCode) %>%
    select(P50, Cap_RWC) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = 'mean_{col}')) %>%
    ggplot(aes(x = mean_P50,
               y = mean_Cap_RWC,
               color = species)) +
    geom_point(size=4) +
    theme_classic() +
    My_Theme +
    scale_x_reverse() + 
    # labs(title = "Safety-efficiency trade-off") +
    xlab('') +
    ylab(expression('Branch capacitance, g/MPa')) + 
    # annotate("text", x= -1.6, y= 0.003, label= "vuln/eff", size =6) +
    # annotate("text", x= -1.65, y= 0.001, label= "vuln/ineff", size =6) +
    # annotate("text", x= -4, y= 0.003, label= "safe/eff", size =6) +
    # annotate("text", x= -4, y= 0.001, label= "safe/ineff", size =6) +
    xlim(-1.4,-4.5) #+
    # ylim(0,0.0000005)
  
  # GCU level
  p2<-  TreeData %>%
    group_by(species) %>%
    select(P50, Cap_RWC) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = 'mean_{col}')) %>%
    ggplot(aes(x = mean_P50,
               y = mean_Cap_RWC,
               color = species)) +
    geom_point(size=6) +
    theme_classic() +
    My_Theme +
    scale_x_reverse() + 
    # labs(title = "Safety-efficiency trade-off") +
    xlab(expression('Xylem vulnerability,' ~ P[50])) +
    ylab('') +
    # annotate("text", x= -1.6, y= 0.002, label= "vuln/eff", size =6) +
    # annotate("text", x= -1.65, y= 0.0006, label= "vuln/ineff", size =6) +
    # annotate("text", x= -4, y= 0.002, label= "safe/eff", size =6) +
    # annotate("text", x= -4, y= 0.0006, label= "safe/ineff", size =6) +
    xlim(-1.4,-4.5) #+
    # ylim(0,0.0000005)
  
  lay <- rbind(c(1),
               c(2),
               c(3)
  )
  
  grid.arrange(p0, p1, p2,
               nrow =3, ncol = 1, 
               heights = c(1.2, 1,1), 
               layout_matrix = lay)
  
  m0 <-  lmer(Kmax ~ P50 + 
                (-1 + P50|species) + (1|species:GCUCode), 
              na.action = na.omit, 
              data = TreeData, REML = TRUE)
  
  m0 <-  lmer(mean_Kmax ~ mean_P50 + 
                (1 |species), 
              na.action = na.omit, 
              data = TreeData %>%
                group_by(species, GCUCode) %>%
                select(P50, Kmax) %>%
                summarise(across(where(is.numeric),meanNA, 
                                 .names = 'mean_{col}')), REML = TRUE)
  m0 <-  lm(mean_Kmax ~ mean_P50, 
            na.action = na.omit, 
            data = TreeData %>%
              group_by(species) %>%
              select(P50, Kmax) %>%
              summarise(across(where(is.numeric),meanNA, 
                               .names = 'mean_{col}')))
  anova(m0)
  summary(m0)
  AIC(m0)
  r.squaredGLMM(m0)
  ranova(m0, reduce.terms = TRUE)
  confint(m0)
  
  
  ##### EFFICIENCY-CAPACITANCE with KL trade-off        ________________________________####
  My_Theme = theme(
    axis.title.x = element_text(size=rel(1.2)),
    axis.text.x = element_text(size=rel(1.2)),
    axis.title.y = element_text(size=rel(1.2)),
    axis.text.y = element_text(size=rel(2)),
    title = element_text(size=rel(2.0)))
  
  # KL highly significant with Cap_LA and Cap_mass (LA and mass highly related; KL=Kmax/LA)
  # remains significant even if I plot Cap ~ Kh, for entire 40cm branch
  m0 <-  lmer(Cap_LA ~ KL + 
                (1 + KL|species:GCUCode), 
              na.action = na.omit, 
              data = TreeData, REML = TRUE)
  
  fit <- m0@frame
  fit$fit <-predict(m0, re.form= ~(1 + KL |species:GCUCode), 
                    na.action = na.pass)
  
  
  pippo <- TreeData %>%
    group_by(species, GCUCode) %>%
    select(Cap, Kh) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = 'mean_{col}'))
  
  m0 <-  lmer(mean_Cap ~ mean_Kh + 
                (1 |species), 
              na.action = na.omit, data = pippo, REML = TRUE)
  
  m0 <-  lm(mean_Cap ~ mean_Kh, 
            na.action = na.omit, 
            data = TreeData %>%
              group_by(species) %>%
              select(Cap, Kh) %>%
              summarise(across(where(is.numeric),meanNA, 
                               .names = 'mean_{col}')))
  anova(m0)
  summary(m0)
  AIC(m0)
  r.squaredGLMM(m0)
  ranova(m0, reduce.terms = TRUE)
  confint(m0)
  
  
  # tree level
  p0<-  TreeData %>%
    ggplot() +
    geom_point(aes(x = KL,
                   y = Cap_LA,
                   color = species),
               size=2) +
    theme_classic() +
    My_Theme +
    geom_line(data=fit, 
              aes(x=KL, y=fit,
                  group=GCUCode,
                  color=species), 
              size=0.2, show.legend = FALSE) +
    # ylim(-2, -1.5) + xlim(1900, 2012) +
    labs(x = expression('Efficiency/leaf area' ~ K[L]),
         y = expression("Capacitance/leaf area, " ~ g ~ m^-2 ~ MPa^-1),
         title = "Efficiency-storage trade-off") +
    annotate("text", x=1.5, y=250, label= expression(R^2 ~ '= 0.76'), size = 20 / .pt) +
    theme_classic() +
    My_Theme +
    xlab('') +
    ylab('') +
    annotate("text", x= -0.2, y= 0.4, label= "Ineff/low storg", size =6) +
    annotate("text", x= 1.6, y= 0.4, label= "Effic/low storg", size =6) +
    annotate("text", x= -0.2, y= 200, label= "Ineff/high storg", size =6) +
    annotate("text", x= 1.6, y= 200, label= "Effic/high storg", size =6) +
    xlim(-0.4,2) +
    ylim(0,270)
  
  # GCU level
  p1<-  TreeData %>%
    group_by(species, GCUCode) %>%
    select(KL, Cap_LA) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = 'mean_{col}')) %>%
    ggplot(aes(x = mean_KL,
               y = mean_Cap_LA,
               color = species)) +
    geom_point(size=4) +
    theme_classic() +
    My_Theme +
    scale_x_reverse() + 
    # labs(title = "Safety-efficiency trade-off") +
    xlab('') +
    ylab(expression('Capacitance/leaf area')) + 
    # annotate("text", x= -1.6, y= 0.003, label= "vuln/eff", size =6) +
    # annotate("text", x= -1.65, y= 0.001, label= "vuln/ineff", size =6) +
    # annotate("text", x= -4, y= 0.003, label= "safe/eff", size =6) +
    # annotate("text", x= -4, y= 0.001, label= "safe/ineff", size =6) +
    xlim(-0.4,2) +
    ylim(0,270)
  
  # GCU level
  p2<-  TreeData %>%
    group_by(species) %>%
    select(KL, Cap_LA) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = 'mean_{col}')) %>%
    ggplot(aes(x = mean_KL,
               y = mean_Cap_LA,
               color = species)) +
    geom_point(size=6) +
    theme_classic() +
    My_Theme +
    scale_x_reverse() + 
    # labs(title = "Safety-efficiency trade-off") +
    xlab(expression('Xylem efficiency,' ~ K[L])) +
    ylab('') +
    # annotate("text", x= -1.6, y= 0.002, label= "vuln/eff", size =6) +
    # annotate("text", x= -1.65, y= 0.0006, label= "vuln/ineff", size =6) +
    # annotate("text", x= -4, y= 0.002, label= "safe/eff", size =6) +
    # annotate("text", x= -4, y= 0.0006, label= "safe/ineff", size =6) +
    xlim(-0.4,2) +
    ylim(0,270)
  
  lay <- rbind(c(1),
               c(2),
               c(3)
  )
  
  grid.arrange(p0, p1, p2,
               nrow =3, ncol = 1, 
               heights = c(1.2, 1,1), 
               layout_matrix = lay)
  
  
  
  
  
  
  ##### CAPACITANCE-ACQUISITIVENESS coordination        ________________________________####
  My_Theme = theme(
    axis.title.x = element_text(size=rel(1.2)),
    axis.text.x = element_text(size=rel(1.2)),
    axis.title.y = element_text(size=rel(1.2)),
    axis.text.y = element_text(size=rel(2)),
    title = element_text(size=rel(2.0)))
  
  # KL highly significant with Cap_LA and Cap_mass (LA and mass highly related; KL=Kmax/LA)
  # remains significant even if I plot Cap ~ Kh, for entire 40cm branch
  
  TreeData <- full_join(TreeData, TreeData %>%
              group_by(species, GCUCode) %>%
              select(species, GCUCode, TreeCode, Cap_LA, lma_hv, pct_leaf_branch_saturmass) %>%
              summarise(GCU_LMA       = meanNA(lma_hv),
                        GCU_Cap_LA    = meanNA(Cap_LA),
                        GCU_lf_branch = meanNA(pct_leaf_branch_saturmass))
  )
  
  TreeData <- TreeData %>%
    mutate(ind_LMA    = (lma_hv - GCU_LMA) / 100 ) %>%
    mutate(ind_Cap_LA = (Cap_LA - GCU_Cap_LA) / 100 )
  
  # using individual departures for both x and y variable
  m0 <-  lmer(ind_Cap_LA ~ ind_LMA + GCU_lf_branch  +
                ( -1 + ind_LMA|species:GCUCode), 
              na.action = na.omit, 
              data = TreeData, REML = TRUE)
  
  # using individual departures only for x variable
  m0 <-  lmer(Cap_LA ~ GCU_LMA + ind_LMA + GCU_lf_branch +
                (1+ind_LMA|species:GCUCode), 
              na.action = na.omit, 
              data = TreeData, REML = TRUE)
  
  fit <- m0@frame
  fit$fit <-predict(m0, re.form= ~ (1+ind_LMA|species:GCUCode), 
                    na.action = na.pass)
  
  
  pippo <- TreeData %>%
    group_by(species, GCUCode) %>%
    select(Cap_LA, lma_hv, GCU_lf_branch) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = '{col}'))
  
  # proportion of tissue remains important (% leaf in branch)
  m1 <-  lmer(Cap_LA ~ lma_hv +
                (1 |species), 
              na.action = na.omit, data = pippo, REML = TRUE)
  
  fit1 <- m1@frame
  fit1$fit <-predict(m1, re.form= ~ (1|species), 
                    na.action = na.pass)
  
  anova(m0)
  summary(m0)
  AIC(m0)
  r.squaredGLMM(m0)
  ranova(m0, reduce.terms = TRUE)
  confint(m0)
  
  
  # tree level
  p0<-  TreeData %>%
    ggplot() +
    geom_point(aes(x = ind_LMA,
                   y = Cap_LA,
                   color = species),
               size=2) +
    theme_classic() +
    My_Theme +
    geom_line(data=fit, 
              aes(x=ind_LMA, y=fit,
                  group=GCUCode,
                  color=species), 
              size=0.2, show.legend = FALSE) +
    labs(x = 'Leaf mass per area',
         y = "Capacitance/leaf area",
         title = "Drought avoidance /Leaf ES coordination") +
    annotate("text", x=1.6, y=160, 
             label= list('paste(R^2, "= 0.45 (0.82)")'),
             parse = TRUE, size = 16 / .pt) +
    theme_classic() +
    My_Theme +
    annotate("text", x= -0.9, y= 40, label= "Acquisitive", size =6) +
    annotate("text", x= -0.9, y= 25, label= "No avoidance", size =6) +
    annotate("text", x= 1.2, y= 200, label= "Conservative", size =6)  +
    annotate("text", x= 1.2, y= 185, label= "Avoidance", size =6)  +
    xlim(-1.2,2)
  
  # GCU level
  p1<-  pippo %>%
    ggplot(aes(x = lma_hv,
                   y = Cap_LA,
                   color = species)) +
    geom_point(size=4) +
    geom_line(data = fit1, 
              aes(x = lma_hv, y=fit,
                  group=species,
                  color=species), 
              size=0.2, show.legend = FALSE) +
    theme_classic() +
    My_Theme +
    # labs(title = "Safety-efficiency trade-off") +
    labs(x = 'Leaf mass per area',
         y = "Capacitance/leaf area") +
    annotate("text", x=150, y=150, 
             label= list('paste(R^2, "= 0.46 (0.87)")'),
             parse = TRUE, size = 16 / .pt)
  
  

  lay <- rbind(c(1),
               c(2)
  )
  
  grid.arrange(p0, p1, 
               nrow =2, ncol = 1, 
               heights = c(1.2, 1), 
               layout_matrix = lay)
  
  
  # same as above, at GCU level but using Cap/mass
  pippo <- TreeData %>%
    group_by(species, GCUCode) %>%
    select(Cap_mass, lma_hv) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = '{col}'))
  
  m1 <-  lmer(Cap_mass ~ lma_hv + 
                (1 |species), 
              na.action = na.omit, data = pippo, REML = TRUE)
  
  fit1 <- m1@frame
  fit1$fit <-predict(m1, re.form= ~ (1|species), 
                     na.action = na.pass)
  TreeData %>%
    group_by(species, GCUCode) %>%
    select(lma_hv, Cap_mass) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = '{col}'), .groups = 'drop') %>%
    ggplot(aes(x = lma_hv,
               y = Cap_mass,
               color = species)) +
    geom_point(size=4) +
    geom_line(data=fit1, 
              aes(x=lma_hv, y=fit,
                  group=species,
                  color=species), 
              size=0.2, show.legend = FALSE) +
    theme_classic() +
    My_Theme +
    # labs(title = "Safety-efficiency trade-off") +
    labs(x = 'Leaf mass per area',
         y = "Capacitance/leaf area") +
    annotate("text", x=150, y=5, 
             label= list('paste(R^2, "= 0.88")'),
             parse = TRUE, size = 20 / .pt)
  
  
  
  # same as above, but with country code to illustrate climate
  TreeData %>%
    group_by(country, species, GCUCode) %>%
    select(country, lma_hv, Cap_LA) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = '{col}')) %>%
    drop_na(lma_hv) %>%
    mutate(COU = substr(country, start = 1, stop = 3)) %>%
    ggplot(aes(x = lma_hv,
               y = Cap_LA,
               color = species)) +
    geom_point(size=4) +
    geom_line(data=fit1, 
              aes(x=lma_hv, y=fit,
                  group=species,
                  color=species), 
              size=0.2, show.legend = FALSE) +
    geom_text_repel(aes(label = COU),
                    point.padding = 0.5,
                    colour='red',
                    segment.color = 'black') +
    theme_classic() +
    My_Theme +
    # labs(title = "Safety-efficiency trade-off") +
    labs(x = 'Leaf mass per area',
         y = "Capacitance/leaf area") +
    annotate("text", x=150, y=250, label= expression(R^2 ~ '= 0.88'), size = 20 / .pt)
  
  
  
  ##### ALLOCATION-ACQUISITIVENESS coordination        ________________________________####
  My_Theme = theme(
    axis.title.x = element_text(size=rel(1.2)),
    axis.text.x = element_text(size=rel(1.2)),
    axis.title.y = element_text(size=rel(1.2)),
    axis.text.y = element_text(size=rel(2)),
    title = element_text(size=rel(2.0)))
  
  # KL highly significant with Cap_LA and Cap_mass (LA and mass highly related; KL=Kmax/LA)
  # remains significant even if I plot Cap ~ Kh, for entire 40cm branch
  
  TreeData <- full_join(TreeData, TreeData %>%
                          group_by(species, GCUCode) %>%
                          select(species, GCUCode, TreeCode, Uncorr_HV, lma_hv) %>%
                          summarise(GCU_LMA = meanNA(lma_hv),
                                    GCU_HV = meanNA(Uncorr_HV)
                                    )
  )
  
  TreeData <- TreeData %>%
    mutate(ind_LMA = (lma_hv - GCU_LMA) / 100 ) %>%
    mutate(ind_HV = (Uncorr_HV - GCU_HV) / 100 )
  
  # using individual departures for both x and y variable
  m0 <-  lmer(Uncorr_HV ~ ind_LMA +
                ( -1 + ind_LMA|species:GCUCode), 
              na.action = na.omit, 
              data = TreeData, REML = TRUE)
  

  fit <- m0@frame
  fit$fit <-predict(m0, re.form= ~ (-1 + ind_LMA|species:GCUCode), 
                    na.action = na.pass)
  
  
  pippo <- TreeData %>%
    group_by(species, GCUCode) %>%
    select(Uncorr_HV, lma_hv) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = '{col}'))
  
  # proportion of tissue remains important (% leaf in branch)
  m1 <-  lmer(Uncorr_HV ~ lma_hv +
                (1 |species), 
              na.action = na.omit, data = pippo, REML = TRUE)
  
  fit1 <- m1@frame
  fit1$fit <-predict(m1, re.form= ~ (1|species), 
                     na.action = na.pass)
  
  anova(m0)
  summary(m0)
  AIC(m0)
  r.squaredGLMM(m0)
  ranova(m0, reduce.terms = TRUE)
  confint(m0)
  
  
  # tree level
  p0<-  TreeData %>%
    ggplot() +
    geom_point(aes(x = ind_LMA,
                   y = Uncorr_HV,
                   color = species),
               size=2) +
    theme_classic() +
    My_Theme +
    geom_line(data=fit, 
              aes(x=ind_LMA, y=fit,
                  group=GCUCode,
                  color=species), 
              size=0.2, show.legend = FALSE) +
    labs(x = 'Leaf mass per area',
         y = "Sapwood area/leaf area",
         title = "Wood allocation / Leaf ES coordination") +
    annotate("text", x=1.2, y=2.2e-3, 
             label= list('paste(R^2, "= 0.04 (0.16)")'),
             parse = TRUE, size = 16 / .pt) +
    theme_classic() +
    My_Theme +
    annotate("text", x= -0.5, y= 0.8e-4, label= "Acquisitive", size =6) +
    annotate("text", x= -0.5, y= -1.2e-4, label= "Alloc. to leaf", size =6) +
    annotate("text", x= 1.2, y= 3.0e-3, label= "Conservative", size =6)  +
    annotate("text", x= 1.2, y= 2.8e-3, label= "Alloc. to wood", size =6) 
  
  # GCU level
  p1<-  pippo %>%
    ggplot(aes(x = lma_hv,
               y = Uncorr_HV,
               color = species)) +
    geom_point(size=4) +
    geom_line(data=fit1, 
              aes(x=lma_hv, y=fit,
                  group=species,
                  color=species), 
              size=0.2, show.legend = FALSE) +
    theme_classic() +
    My_Theme +
    # labs(title = "Safety-efficiency trade-off") +
    labs(x = 'Leaf mass per area',
         y = "Sapwood area/leaf area") +
    annotate("text", x=150, y=0.001, 
             label= list('paste(R^2, "= 0.31 (0.73)")'),
             parse = TRUE, size = 16 / .pt)
  
  
  
  lay <- rbind(c(1),
               c(2)
  )
  
  grid.arrange(p0, p1, 
               nrow =2, ncol = 1, 
               heights = c(1.2, 1), 
               layout_matrix = lay)
  
  
  
  # same as above, but with country code to illustrate climate
  TreeData %>%
    group_by(country, species, GCUCode) %>%
    select(country, lma_hv, Uncorr_HV) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = '{col}')) %>%
    drop_na(lma_hv) %>%
    mutate(COU = substr(country, start = 1, stop = 3)) %>%
    ggplot(aes(x = lma_hv,
               y = Uncorr_HV,
               color = species)) +
    geom_point(size=4) +
    geom_line(data=fit1, 
              aes(x=lma_hv, y=fit,
                  group=species,
                  color=species), 
              size=0.2, show.legend = FALSE) +
    geom_text_repel(aes(label = COU),
                    point.padding = 0.5,
                    colour='red',
                    segment.color = 'black') +
    theme_classic() +
    My_Theme +
    # labs(title = "Safety-efficiency trade-off") +
    labs(x = 'Leaf mass per area',
         y = "Sapwood area/leaf area")
  
  
  ##### EFFICIENCY-ACQUISITIVENESS coordination        _________________________________####
  My_Theme = theme(
    axis.title.x = element_text(size=rel(1.2)),
    axis.text.x = element_text(size=rel(1.2)),
    axis.title.y = element_text(size=rel(1.2)),
    axis.text.y = element_text(size=rel(2)),
    title = element_text(size=rel(2.0)))
  
  TreeData <- full_join(TreeData, 
                        TreeData %>%
                          group_by(species, GCUCode) %>%
                          select(species, GCUCode, TreeCode, KL, lma_hv) %>%
                          summarise(GCU_LMA = meanNA(lma_hv),
                                    GCU_KL = meanNA(KL)
                                    ) 
                        )
  
  TreeData <- TreeData %>%
    mutate(ind_LMA = (lma_hv - GCU_LMA) / 100 ) %>%
    mutate(ind_KL = (KL - GCU_KL) / 100 )
  
  # using individual departures for both x and y variable

    m0 <- TreeData %>%
    lmer(KL ~ ind_LMA + 
                (1|species:GCUCode), 
              na.action = na.omit, 
              data = ., REML = TRUE)
  
  fit <- m0@frame
  fit$fit <-predict(m0, re.form= ~ (1|species:GCUCode), 
                    na.action = na.pass)
  
  
  m1 <- TreeData %>%
    group_by(species, GCUCode) %>%
    select(KL, lma_hv) %>%
    mutate(lma_hv = lma_hv/1000) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = '{col}')) %>%
    lmer(KL ~ lma_hv + 
                (1 |species), 
              na.action = na.omit, data = ., REML = TRUE)

  fit1 <- m1@frame
  fit1$fit <-predict(m1, re.form= ~ (1|species), 
                     na.action = na.pass)
  
  anova(m0)
  summary(m0)
  AIC(m0)
  r.squaredGLMM(m0)
  ranova(m0, reduce.terms = TRUE)
  confint(m0)
  
  
  # tree level Kmax
  TreeData %>%
    mutate(lma_hv = lma_hv/1000) %>%
    ggplot() +
    geom_point(aes(x = lma_hv,
                   y = Kmax,
                   color = species),
               size=2) +
    theme_classic() +
    My_Theme +
    labs(x = 'Leaf mass per area',
         y = "Xylem conductivity",
         title = "Acquisitiveness/Efficiency") +
    theme_classic() +
    My_Theme +
    annotate("text", x= 0.25, y= 0.5, label= "Inefficient", size =6) +
    annotate("text", x= 0.25, y= 0.2, label= "Conservative", size =6) +
    annotate("text", x= 0.05, y= 4.0, label= "Efficient", size =6) +
    annotate("text", x= 0.05, y= 3.7, label= "Acquisitive", size =6) 
  
  # tree level
  p0<-  TreeData %>%
    ggplot() +
    geom_point(aes(x = ind_LMA,
                   y = KL,
                   color = species),
               size=2) +
    theme_classic() +
    My_Theme +
    geom_line(data=fit, 
              aes(x=ind_LMA, y=fit,
                  group=GCUCode,
                  color=species), 
              size=0.2, show.legend = FALSE) +
    labs(x = 'Leaf mass per area',
         y = "Conductivity/leaf area",
         title = "Hydraulic efficiency / Leaf ES coordination") +
    annotate("text", x=1.25, y=1.50, 
             label= list('paste(R^2, "= 0.11 (0.31)")'),
             parse = TRUE, size = 16 / .pt) +
    theme_classic() +
    My_Theme +
    annotate("text", x= 1.25, y= 1.0, label= "Efficient", size =6) +
    annotate("text", x= 1.25, y= 0.9, label= "Conservative", size =6) +
    annotate("text", x= -0.5, y= -0.1, label= "Inefficient", size =6) +
    annotate("text", x= -0.5, y= -0.2, label= "Acquisitive", size =6) 
  
  # GCU level
  p1<-  TreeData %>%
    group_by(species, GCUCode) %>%
    select(lma_hv, KL) %>%
    summarise(across(where(is.numeric),meanNA, 
                     .names = '{col}')) %>%
    mutate(lma_hv = lma_hv/1000) %>%
    ggplot(aes(x = lma_hv,
               y = KL,
               color = species)) +
    geom_point(size=4) +
    geom_line(data=fit1, 
              aes(x=lma_hv, y=fit,
                  group=species,
                  color=species), 
              size=0.2, show.legend = FALSE) +
    theme_classic() +
    My_Theme +
    # labs(title = "Safety-efficiency trade-off") +
    labs(x = 'Leaf mass per area',
         y = "Conductivity/leaf area") +
    annotate("text", x=0.15, y=0.45, 
             label= list('paste(R^2, "= 0.27 (0.53)")'),
             parse = TRUE, size = 16 / .pt)
  
  
  lay <- rbind(c(1),
               c(2)
  )
  
  grid.arrange(p0, p1, 
               nrow =2, ncol = 1, 
               heights = c(1.2, 1), 
               layout_matrix = lay)
  
  }
  
  
####### physical coefficients ####

# USES LIBRARY BIGLEAF TO EXTRACT PHYSICAL COEFFICIENTS

# Mean sea-level atmospheric pressure, in kPa
P = bigleaf.constants()$pressure0 / 1000

# Dry air specific heat capacity at constant pressure Cp in J/kg/K; Temp in K
Cp = bigleaf.constants()$cp

# latent heat of vaporization of water lambda, J/mol, Temp in K
Temp = 274.15 + c(0.01, 2, 4, 10, 14, 18, 20, 25, 30, 34, 40, 44, 50)
lambda = c(45054,	44970, 44883, 44627, 44456, 44287, 44200, 43988, 43774, 43602, 43345, 43172, 42911)
# predicts lambda, in J/mol, at 25oC
newTemp = data.frame(Temp = rep(25+274.15, 13))
lambda = unique(predict(lm(lambda ~ Temp), response = 'type', newdata = newTemp))

# Psychrometric constant gamma, in kPa /K
gamma = psychrometric.constant(Tair = 25, pressure = P)


####### Figure Water fractions #####

m0 <-  lmer(log(WtrMsFrct_Lf) ~ log(WtrMsTot) +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)


dat.m <- tibble(
  reshape2::melt(TreeData, id.vars = c('GCUCode', 'TreeCode'), 
                        measure.vars = c('WtrMsFrct_Lf','WtrMsFrct_bk','WtrMsFrct_wd')) %>%
  mutate(variable = recode(variable, 
                           WtrMsFrct_Lf = 'Leaf WF',
                           WtrMsFrct_bk = 'Bark WF',
                           WtrMsFrct_wd = 'Wood WF'))
)


m0 <-  lmer(value ~ variable +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = dat.m, REML = TRUE)
m0 <-  lm(value ~ variable, 
          na.action = na.omit, 
          data = dat.m)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
confint(m0)


p0 <- dat.m %>%
  ggplot(aes(x=variable, y=value)) +
  geom_boxplot() +
  ## use either geom_point() or geom_jitter()
  geom_point(
    ## draw bigger points
    size = 2,
    ## add some transparency
    alpha = .3,
    ## add some jittering
    position = position_jitter(
      ## control randomness and range of jitter
      seed = 1, width = .2
    )
  ) +
  labs(title = "Tissue to branch water fractions") +
  My_Theme2
  


dat.m <- tibble(
  reshape2::melt(TreeData, id.vars = c('GCUCode', 'TreeCode'), 
                        measure.vars = c('pct_leaf_branch_saturmass',
                        'pct_bark_branch_saturmass',
                        'pct_wood_branch_saturmass')) %>%
  mutate(variable = recode(variable, 
                           pct_leaf_branch_saturmass = 'Leafmass WF',
                           pct_bark_branch_saturmass = 'Barkmass WF',
                           pct_wood_branch_saturmass = 'Woodmass WF'))
)


m0 <-  lmer(value ~ variable +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = dat.m, REML = TRUE)
m0 <-  lm(value ~ variable, 
            na.action = na.omit, 
            data = dat.m)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
confint(m0)


p1 <- dat.m %>%
  ggplot(aes(x=variable, y=value)) +
  geom_boxplot() +
  ## use either geom_point() or geom_jitter()
  geom_point(
    ## draw bigger points
    size = 2,
    ## add some transparency
    alpha = .3,
    ## add some jittering
    position = position_jitter(
      ## control randomness and range of jitter
      seed = 1, width = .2
    )
  ) +
  labs(title = "Tissue to branch saturated mass fractions") +
  My_Theme




dat.m <- tibble(
  reshape2::melt(TreeData, id.vars = c('GCUCode', 'TreeCode'), 
                 measure.vars = c('WtrRatio_Lf',
                                  'WtrRatio_bk',
                                  'WtrRatio_wd')) %>%
    mutate(variable = recode(variable, 
                             WtrRatio_Lf = 'Leaf WRatio',
                             WtrRatio_bk = 'Bark WRatio',
                             WtrRatio_wd = 'Wood Wratio'))
)


m0 <-  lmer(value ~ variable +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = dat.m, REML = TRUE)
m0 <-  lm(value ~ variable, 
          na.action = na.omit, 
          data = dat.m)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
confint(m0)


p1 <- dat.m %>%
  ggplot(aes(x=variable, y=value)) +
  geom_boxplot() +
  ## use either geom_point() or geom_jitter()
  geom_point(
    ## draw bigger points
    size = 2,
    ## add some transparency
    alpha = .3,
    ## add some jittering
    position = position_jitter(
      ## control randomness and range of jitter
      seed = 1, width = .2
    )
  ) +
  labs(title = "Tissue ratio of water to dry mass") +
  My_Theme

p1


TreeData %>%
  mutate(pct_wood_branch_saturmass = s_mass_wood / s_mass_branch) %>%
  ggplot(aes(x = species, y = pct_wood_branch_saturmass)) +
  geom_boxplot() +
  ## use either geom_point() or geom_jitter()
  geom_point(
    ## draw bigger points
    size = 2,
    ## add some transparency
    alpha = .3,
    ## add some jittering
    position = position_jitter(
      ## control randomness and range of jitter
      seed = 1, width = .2
    )
  ) +
  labs(title = "Tissue ratio of water to dry mass") +
  My_Theme



####### gamm4 to assess curvilinearity #####

# gamm model gives all straight lines in Pinus, more curved in Populus
fitran <- TimeExpdata %>%
  filter(complete.cases(Cum_water_loss)) %>%
  gamm4(Cum_water_loss ~ s(WP, m = 2, bs = 'tp', by = as.factor(GCUCode)),
        random = ~ (-1 + WP|GCUCode), 
        na.action = na.omit, 
        data = ., REML = TRUE)

appraise(fitran$gam)
summary(fitran$mer)
AIC(fitran$mer)
viz_CAP <- getViz(fitran$gam)
print(plot(viz_CAP, allTerms = T), pages = 1)

####### Exponential curve fit using self-starting function in nlmer #####

cap <- TimeExpdata %>%
  filter(complete.cases(Cum_water_loss, CumTime, cum.desicc.time))

# exponential rise to asymptote from the origin
startvec <- c(Asym = 80, lrc = -1)
m0 <- nlmer(Cum_water_loss ~ SSasympOrig(cum.desicc.time, Asym, lrc) ~ 
              (Asym|GCUCode:TreeCode) + 
              (lrc|GCUCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 

m0 <- nlmer(Cum_water_loss ~ SSasympOrig(cum.desicc.time, Asym, lrc) ~ 
              (Asym + lrc|GCUCode:TreeCode) + 
              (Asym|GCUCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 

startvec <- c(Asym = 80, lrc = -1, c0 = 10)
m0 <- nlmer(Cum_water_loss ~ SSasympOff(cum.desicc.time, Asym, lrc, c0) ~ 
              (Asym|GCUCode/TreeCode) + 
               + (lrc + c0|GCUCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 


# startvec <- c(Asym = 80, xmid = 1, scal = 0.5)
# m0 <- nlmer(Cum_water_loss ~ SSlogis(CumTime, Asym, xmid, scal) ~ (Asym|GCUCode/TreeCode) + (xmid|GCUCode),
#             data = cap, start = startvec, control=glmerControl(optimizer="bobyqa",
#                                                                optCtrl=list(maxfun=100000)) )

ranef(m0)
qqmath(m0)
summary(m0)
profile(m0)

with(cap, plot(Cum_water_loss, predict(m0) ))
abline(0,1)
with(cap, summary(lm(Cum_water_loss ~ predict(m0) )))

m0 <-  lmer(Cum_water_loss ~ I(CumTime^2) + CumTime *  
              # satur.mass.bark +
              # satur.mass.wood +
              # satur.mass.leaves +
              # pct_bark_stem_drymass +
              # pct_bark_stem_saturmass +
              dry.mass.bark + # P = 0.0033, but AIC actually worse off
              # dry.mass.wood +
              # dry.mass.leaves +
              # cbh + ht + hbc + 
              dieback + 
              # G_living_ha +
              # scale(Asw) +
              # scale(Crwn_Vol) +
              (1  + CumTime|GCUCode) + (1 + CumTime|GCUCode:TreeCode), 
        na.action = na.omit, 
        data = cap, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)

mySumm2 <- function(.) {
  c(beta=fixef(.),sigma=sigma(.), sig01=sqrt(unlist(VarCorr(.))))
}

# does simulations to get 95% confints of regression, not parameters
# If use.u is FALSE and type is "parametric", each simulation generates new values of both the "spherical" 
# random effects u and the i.i.d. errors ??, using rnorm() with parameters corresponding to the fitted model x.
# use.u = FALSE equates to to re.form = NA

# If use.u is TRUE and type=="parametric", only the i.i.d. errors (or, for GLMMs, response values drawn from
# the appropriate distributions) are resampled, with the values of u staying fixed at their estimated values.
# use.u = TRUE equates to to re.form = NULL

system.time( boo01 <- bootMer(m0, FUN = mySumm2, nsim = 1000, seed = NULL, re.form=NULL,
        type = "parametric",
        verbose = TRUE, .progress = "none", 
        parallel = c('multicore'),
        ncpus = getOption("boot.ncpus", 1L), cl = NULL)
)

head(boo01$t)



fit <- m0@frame
fit$fit <-predict(m0, re.form= NULL, na.action = na.pass)

# cumtime is rescaled back to original units here
ggplot(fit, aes(x = cum.desicc.time, 
                y = fit, group = TreeCode, col = GCUCode)) +
  geom_line(size=0.8, show.legend = TRUE,
            aes(linetype = GCUCode)) +
  # geom_ribbon(aes(ymin = fit - se.fit,
  #                 ymax = fit + se.fit), alpha=0.3) +
  labs(x = "Cumulative time from start of desiccation, min",
       y = "water loss, % saturated weight",
       title = "Populus nigra") +
  theme_classic() +
  My_Theme +
  facet_wrap(vars(GCUCode))



cap <- TimeExpdata %>%
  filter(complete.cases(WP, CumTime, cum.desicc.time))

# exponential rise to asymptote from the origin
startvec <- c(Asym = -4, lrc = -1)
m0 <- nlmer(WP ~ SSasympOrig(cum.desicc.time, Asym, lrc) ~ 
              (Asym|GCUCode:TreeCode) + 
              (lrc|GCUCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 

m0 <- nlmer(WP ~ SSasympOrig(cum.desicc.time, Asym, lrc) ~ 
              (Asym + lrc|GCUCode:TreeCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 

m0 <- nlmer(WP ~ SSasympOrig(cum.desicc.time, Asym, lrc) ~ 
              (lrc|GCUCode:TreeCode) +
              (Asym|GCUCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 

startvec <- c(Asym = -4, lrc = -1, c0 = 1)
m0 <- nlmer(WP ~ SSasympOff(cum.desicc.time, Asym, lrc, c0) ~ 
              (Asym|GCUCode/TreeCode) + 
              + (lrc + c0|GCUCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 

m0 <- nlmer(WP ~ SSasympOff(CumTime, Asym, lrc, c0) ~ 
              (Asym + lrc + c0|GCUCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 

# startvec <- c(Asym = 80, xmid = 1, scal = 0.5)
# m0 <- nlmer(Cum_water_loss ~ SSlogis(CumTime, Asym, xmid, scal) ~ (Asym|GCUCode/TreeCode) + (xmid|GCUCode),
#             data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
#                                                                optCtrl=list(maxfun=100000)) ) 
AIC(m0)
ranef(m0)
qqmath(m0)
summary(m0)
profile(m0)
qqmath(m0)

with(cap, plot(WP, predict(m0) ))
abline(0,1)
with(cap, summary(lm(WP ~ predict(m0) )))


fit <- m0@frame
fit$fit <-predict(m0, re.form= NULL, na.action = na.pass)

ggplot(fit, aes(x = cum.desicc.time, 
                y = fit, 
                group = GCUCode, col = GCUCode)) +
  geom_line(size=0.8, show.legend = TRUE) +
  labs(x = "Cumulative time from start of desiccation, min",
       y = "Water potential, MPa",
       title = "Populus nigra") +
  theme_classic() +
  My_Theme +
  facet_wrap(vars(GCUCode))


cap <- TimeExpdata %>%
  filter(complete.cases(WP))
m0 <-  lmer(WP~ CumTime + I(CumTime^2) * # + 
              satur.mass.wood + # P=8.5e-6
              # satur.mass.bark + # P=0.0013
              # satur.mass.leaves +
              # pct_bark_stem_drymass + # P=0.018
              # pct_bark_stem_saturmass + # P=0.011
              # dry.mass.bark + # P = 0.04, but AIC actually worse off
              # dry.mass.wood +  # P=0.001
              # dry.mass.leaves + # P=0.0005
              # pct_leaf_stem_saturmass + # P=0.0096
              # cbh +
              # ht +
              # hbc +
              # dieback +
              # G_living_ha +
              # scale(Asw) +
              # scale(Crwn_Vol) +
              (1 + CumTime|GCUCode) + (1 |GCUCode:TreeCode), 
            na.action = na.omit, 
            data = cap, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)


cap <- TimeExpdata %>%
  filter(complete.cases(water_loss))
m0 <-  lmer(Cum_water_loss~  I(WP^2) + 
              # WP *  
              # # satur.mass.bark +
              # # satur.mass.wood +
              # satur.mass.leaves +
              # # pct_bark_stem_drymass +
              # pct_bark_stem_saturmass +
              # dry.mass.bark + # P = 0.0033, but AIC actually worse off
              # dry.mass.wood +
              # dry.mass.leaves +
              # pct_leaf_stem_saturmass + 
              # cbh + ht + hbc + 
              # dieback + 
              # G_living_ha +
              # scale(Asw) +
              # scale(Crwn_Vol) +
              (1  + CumTime|GCUCode) + (1 + CumTime|GCUCode:TreeCode), 
            na.action = na.omit, 
            data = cap, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)



# # this code for ggplot plots of random effects
fit <- m0@frame
# fit$fit <-predict(m0, re.form= ~ (1 + CumTime|GCUCode) + (1 |GCUCode:TreeCode), na.action = na.pass)
fit$fit <-predict(m0, re.form= NULL, na.action = na.pass) # same result


ggplot(fit, aes(x = WP, y = fit, group = TreeCode, col = GCUCode)) +
  geom_line(size=0.8, show.legend = TRUE) +
  geom_point(aes(y = Cum_water_loss)) +
  labs(x = "Water potential, MPa",
       y = "Water release, g/branch",
       title = "Populus nigra") +
  theme_classic() +
  My_Theme +
  facet_wrap(vars(GCUCode))



ggplot(capacitance, aes(x = cum.desicc.time, y = WP, group = TreeCode, col = GCUCode)) +
  geom_point(aes()) +
  labs(x = "Cumulative dessiccation time",
       y = "Water potential, MPa",
       title = "Populus nigra") +
  theme_classic() +
  My_Theme +
  facet_wrap(vars(GCUCode))



####### Figures dryweights #####

My_Theme = theme(
  axis.title.x = element_text(size=rel(1.5)),
  axis.text.x = element_text(size=rel(2)),
  axis.title.y = element_text(size=rel(1.5)),
  axis.text.y = element_text(size=rel(2)),
  title = element_text(size=rel(1.5)))



dryweights %>%
  mutate(dry_wgt_leaf_tot = d_weight_leaf_wp + d_weight_branch_leaf) %>%
  ggplot(aes(x = dry_wgt_stem_tot,
             y = dry_wgt_leaf_tot)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~poly(x,2),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch dryweights P. nigra") +
  xlab('Stem mass') +
  ylab('Leaf mass') +
  facet_wrap(vars(GCUCode))


####### Figures  partitioning #####



m0 <-  sma(RWD_bark_low ~ RWD_bark_up, 
            na.action = na.omit, 
            data = TreeData)
summary(m0)

m0 <-  sma(RWD_wood_low ~ RWD_wood_up, 
           na.action = na.omit, 
           data = TreeData)
summary(m0)

My_Theme = theme(
  axis.title.x = element_text(size=rel(1.5)),
  axis.text.x = element_text(size=rel(2)),
  axis.title.y = element_text(size=rel(1.5)),
  axis.text.y = element_text(size=rel(2)),
  title = element_text(size=rel(1.5)))

p1 <- partitioning %>%
  group_by(GCUCode, TreeCode) %>%
  dplyr::select(GCUCode, TreeCode, RWD_bark_up, RWD_bark_low, RWD_wood_up, RWD_wood_low )  %>%
  drop_na(GCUCode)%>% 
  ungroup() %>%
  ggplot(aes(x = RWD_bark_up,
             y = RWD_bark_low,
             )) +
  geom_point(size=2)  +
  geom_smooth(aes(x = RWD_bark_up,
                  y = RWD_bark_low),
              method='lm', alpha = .15, 
              formula= y~poly(x,1),
              se = TRUE) +
  geom_abline(slope =1, intercept =0) +
  theme_classic() +
  My_Theme +
  ylim(0, 0.6) +
  xlim(0, 0.6) +
  labs(title = "Bark Relative Water Deficit P. nigra") +
  xlab('upper position') +
  ylab('lower position')

p2 <- partitioning %>%
  group_by(GCUCode, TreeCode) %>%
  dplyr::select(GCUCode, TreeCode, RWD_bark_up, RWD_bark_low, RWD_wood_up, RWD_wood_low )  %>%
  drop_na(GCUCode)%>% 
  ungroup() %>%
  ggplot(aes(x = RWD_wood_up,
             y = RWD_wood_low,
  )) +
  geom_point(size=2)  +
  geom_smooth(aes(x = RWD_wood_up,
                  y = RWD_wood_low),
              method='lm', alpha = .15, 
              formula= y~poly(x,1),
              se = TRUE) +
  geom_abline(slope =1, intercept =0) +
  theme_classic() +
  My_Theme +
  ylim(0, 0.6) +
  xlim(0, 0.6) +
  labs(title = "Wood Relative Water Deficit P. nigra") +
  xlab('upper position') +
  ylab('lower position')

lay <- cbind(
  c(1, 2)
)

grid.arrange(p1, p2, 
             nrow =2, 
             heights= c( 1, 1),
             widths = c(1), 
             layout_matrix = lay)

####### Figures  upscaling #####


My_Theme = theme(
  axis.title.x = element_text(size=rel(1)),
  axis.text.x = element_text(size=rel(1.5)),
  axis.title.y = element_text(size=rel(1)),
  axis.text.y = element_text(size=rel(1.5)),
  title = element_text(size=rel(1.5)))

# Populus nigra

p0 <-upscaling %>%
  filter(species=='Populus nigra')%>%
  ggplot(aes(x = d_mass_bark,
             y = pct_release_bark,
             group = GCUCode,
             color = GCUCode)) +
  geom_point(size=2, show.legend = FALSE)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Populus nigra") +
  xlab('Bark dry mass') +
  ylab('water release bark, %')

p1 <-upscaling %>%
  filter(species=='Populus nigra')%>%
  ggplot(aes(x = d_mass_wood,
             y = pct_release_wood,
             group = GCUCode,
             color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Populus nigra") +
  xlab('Wood dry mass') +
  ylab('water release wood, %')


p2 <-upscaling %>%
  filter(species=='Populus nigra')%>%
  ggplot(aes(x = pct_bark_stem_drymass,
             y = pct_release_bark,
             group = GCUCode,
             color = GCUCode)) +
  geom_point(size=2, show.legend = FALSE)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Populus nigra") +
  xlab('% stem dry mass in bark') +
  ylab('water release bark, %')



p3 <-upscaling %>%
  filter(species=='Populus nigra')%>%
  ggplot(aes(x = pct_bark_stem_drymass,
             y = pct_release_wood,
             group = GCUCode,
             color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Populus nigra") +
  xlab('% stem dry mass in bark') +
  ylab('water release wood, %')

grid.arrange(p0, p1, p2, p3)

# Pinus pinaster
p4 <-upscaling %>%
  filter(species=='Pinus pinaster')%>%
  ggplot(., aes(x = d_mass_bark,
                y = pct_release_bark,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2, show.legend = FALSE)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Pinus pinaster") +
  xlab('Bark dry mass') +
  ylab('water release bark, %')

p5 <-upscaling %>%
  filter(species=='Pinus pinaster')%>%
  ggplot(., aes(x = d_mass_wood,
                y = pct_release_wood,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Pinus pinaster") +
  xlab('Wood dry mass') +
  ylab('water release wood, %')


p6 <-upscaling %>%
  filter(species=='Pinus pinaster')%>%
  ggplot(., aes(x = pct_bark_stem_drymass,
                y = pct_release_bark,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2, show.legend = FALSE)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Pinus pinaster") +
  xlab('% stem dry mass in bark') +
  ylab('water release bark, %')



p7 <-upscaling %>%
  filter(species=='Pinus pinaster')%>%
  ggplot(., aes(x = pct_bark_stem_drymass,
                y = pct_release_wood,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Pinus pinaster") +
  xlab('% stem dry mass in bark') +
  ylab('water release wood, %')

grid.arrange(p4, p5, p6, p7)

# Pinus sylvestris

p8 <-upscaling %>%
  filter(species=='Pinus sylvestris')%>%
  ggplot(., aes(x = d_mass_bark,
                y = pct_release_bark,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2, show.legend = FALSE)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Pinus sylvestris") +
  xlab('Bark dry mass') +
  ylab('water release bark, %')

p9 <-upscaling %>%
  filter(species=='Pinus sylvestris')%>%
  ggplot(., aes(x = d_mass_wood,
                y = pct_release_wood,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Pinus sylvestris") +
  xlab('Wood dry mass') +
  ylab('water release wood, %')


p10 <-upscaling %>%
  filter(species=='Pinus sylvestris')%>%
  ggplot(., aes(x = pct_bark_stem_drymass,
                y = pct_release_bark,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2, show.legend = FALSE)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Pinus sylvestris") +
  xlab('% stem dry mass in bark') +
  ylab('water release bark, %')



p11 <-upscaling %>%
  filter(species=='Pinus sylvestris')%>%
  ggplot(., aes(x = pct_bark_stem_drymass,
                y = pct_release_wood,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Pinus sylvestris") +
  xlab('% stem dry mass in bark') +
  ylab('water release wood, %')

grid.arrange(p8, p9, p10, p11)

p12 <-upscaling %>%
  filter(species=='Fagus sylvatica')%>%
  ggplot(., aes(x = d_mass_bark,
                y = pct_release_bark,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2, show.legend = FALSE)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Fagus sylvatica") +
  xlab('Bark dry mass') +
  ylab('water release bark, %')

p13 <-upscaling %>%
  filter(species=='Fagus sylvatica')%>%
  ggplot(., aes(x = d_mass_wood,
                y = pct_release_wood,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Fagus sylvatica") +
  xlab('Wood dry mass') +
  ylab('water release wood, %')


p14 <-upscaling %>%
  filter(species=='Fagus sylvatica')%>%
  ggplot(., aes(x = pct_bark_stem_drymass,
                y = pct_release_bark,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2, show.legend = FALSE)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Fagus sylvatica") +
  xlab('% stem dry mass in bark') +
  ylab('water release bark, %')



p15 <-upscaling %>%
  filter(species=='Fagus sylvatica')%>%
  ggplot(., aes(x = pct_bark_stem_drymass,
                y = pct_release_wood,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Fagus sylvatica") +
  xlab('% stem dry mass in bark') +
  ylab('water release wood, %')

grid.arrange(p12, p13, p14, p15)


### FINAL PLOT __________________________________________________

p2 <- p2 + theme(legend.position="none")
p3 <- p3 + theme(legend.position="none")
p6 <- p6 + theme(legend.position="none")
p7 <- p7 + theme(legend.position="none")
p10 <- p10 + theme(legend.position="none")
p11<- p11 + theme(legend.position="none")
p14<- p14 + theme(legend.position="none")
p15<- p15 + theme(legend.position="none")


lay <- rbind(c(1, 2, 3, 4),
             c(5, 6, 7, 8)
)

grid.arrange(p2,p6, 
             p3,p7, 
             p10,p14, 
             p11, p15,
             nrow =2, ncol = 4, 
             widths = c(1, 1, 1, 1), 
             heights= c(1, 1),
             layout_matrix = lay)


###_____________________________________________________________




p15 <-upscaling %>%
  filter(species=='Fagus sylvatica')%>%
  ggplot(., aes(x = pct_leaf_stem_drymass,
                y = pct_release_leaves,
                group = GCUCode,
                color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Fagus sylvatica") +
  xlab('% stem dry mass in bark') +
  ylab('water release wood, %')



m0 <-  lmer(pct_release_bark ~ pct_leaf_stem_drymass + d_mass_wood + d_mass_bark  +
              (1 |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)

ranova(m0, reduce.terms = TRUE)
anova(m0)
summary(m0)
r.squaredGLMM(m0)


m1 <-  lmer(pct_release_wood ~ pct_bark_stem_drymass + d_mass_wood + pct_leaf_stem_drymass +
              (1 |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)

ranova(m1, reduce.terms = TRUE)
anova(m1)
summary(m1)
r.squaredGLMM(m1)


m2 <-  lmer(wat_release_bark ~ d_mass_bark + pct_leaf_stem_drymass +
              (1 |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)

ranova(m2, reduce.terms = TRUE)
anova(m2)
summary(m2)
r.squaredGLMM(m2)


m3 <-  lmer(wat_release_wood  ~ d_mass_wood + d_mass_bark + pct_leaf_stem_drymass +
              (1|GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)

ranova(m3, reduce.terms = TRUE)
anova(m3)
summary(m3)
r.squaredGLMM(m3)


#######calculation of Gmin  ####

# VPD Da in kPa, E and gs in mol/m2/s
Da <- rH.to.VPD(TimeExpdata$RH/100, TimeExpdata$Temp, Esat.formula = "Sonntag_1990")

# molar mass of H2O, g/mol
H2O.Molmass <- bigleaf.constants()$Mw * 1000

# Cum_water_loss in g, desiccation.time in min; Eimp in mol/s
Eimp = with( TimeExpdata, Cum_water_loss / (desiccation.time * 60 * H2O.Molmass) )

# SLA for the moment from publication for P.nigra, m2/g
SLA = 14000/10^6

# dry_wgt_leaf_tot in g, SLA in m2/g, Eimp.m2 in mol/s/m2
Eimp.m2 <- Eimp / (TimeExpdata$dry_wgt_leaf_tot * SLA)
# in reality I am ignoring the bark

# Inverting imposed evaporation Eimp from Penman-Montieth
# lambda * Eimp <- (Cp/gamma) * gs *Da, gs (Gmin) in mmol/s/m2
gs = 1000 * lambda * Eimp.m2 * gamma / (Cp * Da)

####### Figures WD #####

My_Theme = theme(
  axis.title.x = element_text(size=rel(1.5)),
  axis.text.x = element_text(size=rel(2)),
  axis.title.y = element_text(size=rel(1.5)),
  axis.text.y = element_text(size=rel(2)),
  title = element_text(size=rel(1.5)))


m0 <-  lmer(log(wood_density) ~ log(bark_density) +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)



dat.m <- tibble(
  reshape2::melt(TreeData, id.vars = c('GCUCode', 'TreeCode'), 
                 measure.vars = c('wood_density','bark_density')) %>%
    mutate(variable = recode(variable, 
                             wood_density = 'Wood density',
                             bark_density = 'Bark density'))
)


dat.m %>%
  ggplot(aes(x=variable, y=value)) +
  geom_boxplot() +
  ## use either geom_point() or geom_jitter()
  geom_point(
    ## draw bigger points
    size = 2,
    ## add some transparency
    alpha = .3,
    ## add some jittering
    position = position_jitter(
      ## control randomness and range of jitter
      seed = 1, width = .2
    )
  ) +
  labs(title = "Wood density") +
  My_Theme


m0 <-  lmer(log(wood_csa) ~ log(bark_csa) +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)



TreeData %>%
  ggplot(aes(x = (wood_csa),
             y = (bark_csa))) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~poly(x,2),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Wood and bark CSA P. nigra") +
  xlab('Wood CSA') +
  ylab('Bark CSA') +
  facet_wrap(vars(GCUCode))



TreeData %>%
  ggplot(aes(x = (wood_csa),
             y = (bark_csa),
             color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',
              formula=y~poly(x,1),
              se = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance P. nigra") +
  xlab('Wood cross-sectional area') +
  ylab('Bark cross-sectional area')

TreeData <- TreeData %>%
  mutate(BarkWoodCSARatio = wood_csa/bark_csa)
anova(lm(log(BarkWoodCSARatio) ~ GCUCode, TreeData))
summary(lm(log(BarkWoodCSARatio) ~ GCUCode, TreeData))


TreeData %>%
  ggplot(aes(x=GCUCode, y=BarkWoodCSARatio)) +
  geom_boxplot() +
  ## use either geom_point() or geom_jitter()
  geom_point(
    ## draw bigger points
    size = 2,
    ## add some transparency
    alpha = .3,
    ## add some jittering
    position = position_jitter(
      ## control randomness and range of jitter
      seed = 1, width = .2
    )
  ) +
  labs(title = "Wood/Bark CSA ratio") +
  My_Theme



summ_WD <- TreeData %>%
  group_by(GCUCode) %>%
  summarise(mean = mean(Wood.density, na.rm = TRUE), 
            n = n(),
            sdWD = sd(wood_density, na.rm = TRUE),
            CV = 100 * sdWD / mean)
summ_WD$x <- rep(0.5, length(summ_WD$GCUCode))
summ_WD$y <- rep(4, length(summ_WD$GCUCode))

TreeData %>%
  ggplot(aes(wood_density)) +
  geom_histogram(bins = 20) +
  geom_vline(data = summ_WD,
             mapping = aes(xintercept = mean,
                           col='purple', size=1)) +
  theme_classic() +
  My_Theme +
  labs(title = "Wood density P. nigra") +
  facet_wrap(vars(GCUCode)) +
  geom_text(data = summ_WD,
            mapping = aes(x = x,
                          y = y,
                          label = format(round(CV, 1), nsmall = 1)),
            size = 5) +
  theme(legend.position = "none")



####### Figures HV #####

My_Theme = theme(
  axis.title.x = element_text(size=rel(1.5)),
  axis.text.x = element_text(size=rel(2)),
  axis.title.y = element_text(size=rel(1.5)),
  axis.text.y = element_text(size=rel(2)),
  title = element_text(size=rel(1.5)))


m0 <-  lmer(log(Wood_HV) ~ log(SLA) +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = HV, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)



dat.m1 <- tibble(
  reshape2::melt(TreeData, id.vars = c('GCUCode', 'TreeCode'), 
                 measure.vars = c('Uncorr_ub_CSA','wood_csa')) %>%
    mutate(variable = recode(variable, 
                             Uncorr_ub_CSA = 'woodCSA.HV',
                             wood_csa = 'woodCSA.WD')) %>%
    rename(wood_csa = value) %>%
    mutate(type = variable) %>%
    mutate(type = recode(type, 
                         woodCSA.HV = 'HV',
                         woodCSA.WD = 'WD')) %>%
    dplyr::select(!variable) 
)

dat.m2 <- tibble(
  reshape2::melt(TreeData, id.vars = c('GCUCode', 'TreeCode'), 
                 measure.vars = c('wood_csa', 'bark_csa')) %>%
    mutate(variable = recode(variable, 
                             Bark_CSA = 'barkCSA.HV',
                             bark.CSA = 'barkCSA.WD')) %>%
    rename(bark_csa = value) %>%
    mutate(type = variable) %>%
    mutate(type = recode(type, 
                         barkCSA.HV = 'HV',
                         barkCSA.WD = 'WD')) %>%
    dplyr::select(!variable) 
)




dat.m <- full_join(dat.m1, dat.m2)



dat.m %>%
  ggplot(aes(x = (wood_csa),
             y = (bark_csa))) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~poly(x,1),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Wood and bark HV P. nigra") +
  xlab('Wood CSA') +
  ylab('Bark CSA') +
  facet_wrap(vars(GCUCode))


dat.m %>%
  ggplot(aes(x = (wood_csa),
             y = (bark_csa),
             color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',
              formula=y~poly(x,1),
              se = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch Huber values P. nigra") +
  xlab('Wood CSA') +
  ylab('Bark CSA')




m0 <-  lmer(log(wood_csa) ~ log(bark_csa) +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = dat.m, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)




dat.m <- tibble(
  reshape2::melt(TreeData, id.vars = c('GCUCode', 'TreeCode'), 
                 measure.vars = c('Uncorr_ub_CSA','bark_csa')) %>%
    mutate(variable = recode(variable, 
                             Uncorr_ub_CSA = 'Wood CSA',
                             bark_csa = 'Bark CSA'))
)



dat.m %>%
  ggplot(aes(x=variable, y=value)) +
  geom_boxplot() +
  ## use either geom_point() or geom_jitter()
  geom_point(
    ## draw bigger points
    size = 2,
    ## add some transparency
    alpha = .3,
    ## add some jittering
    position = position_jitter(
      ## control randomness and range of jitter
      seed = 1, width = .2
    )
  ) +
  labs(title = "Wood versus bark CSA") +
  My_Theme


m0 <-  lmer(log(Uncorr_ub_CSA) ~ log(bark_csa) +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)



TreeData %>%
  ggplot(aes(x = (Uncorr_ub_CSA),
             y = (bark_csa))) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~poly(x,1),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Wood and bark HV P. nigra") +
  xlab('Uncorrected bark CSA') +
  ylab('Bark CSA') +
  facet_wrap(vars(GCUCode))



TreeData %>%
  ggplot(aes(x = (Uncorr_ub_CSA),
             y = (bark_csa),
             color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',
              formula=y~poly(x,1),
              se = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch Huber values P. nigra") +
  xlab('Uncorrected bark CSA') +
  ylab('Bark CSA')


TreeData %>%
  ggplot(aes(x = (Uncorr_ub_CSA),
             y = (Leaf_area_CAP),
             color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',
              formula=y~poly(x,1),
              se = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Wood Huber values P. nigra") +
  xlab('Wood CSA') +
  ylab('Branch leaf area') +
  facet_wrap(vars(GCUCode))

TreeData %>%
  ggplot(aes(x = (Uncorr_ub_CSA),
             y = (Corr_ub_CSA),
             color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',
              formula=y~poly(x,1),
              se = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Wood Huber values P. nigra") +
  xlab('Uncorrected wood CSA') +
  ylab('Corrected wood CSA') +
  facet_wrap(vars(GCUCode))

p1 <- TreeData %>%
  ggplot(aes(x = (Uncorr_ub_CSA),
             y = (Leaf_area_CAP),
             color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',
              formula=y~poly(x,1),
              se = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Wood Huber values") +
  xlab('Wood CSA') +
  ylab('Branch leaf area')


m0 <-  lmer(log(Leaf_area_CAP) ~ log(Corr_ub_CSA) +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)


m0 <-  lmer(log(Leaf_area_CAP) ~ log(bark_csa) +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)


p2 <- TreeData %>%
  ggplot(aes(x = (bark_csa),
             y = (Leaf_area_CAP),
             color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',
              formula=y~poly(x,1),
              se = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Bark Huber values") +
  xlab('Bark CSA') +
  ylab('Branch leaf area')

grid.arrange(p1, p2)


####### Figures TLP #####

My_Theme = theme(
  axis.title.x = element_text(size=rel(1.5)),
  axis.text.x = element_text(size=rel(2)),
  axis.title.y = element_text(size=rel(1.5)),
  axis.text.y = element_text(size=rel(2)),
  title = element_text(size=rel(1.5)))

TreeData %>% 
  select(species, GCUCode, TreeCode, P0, Pi100) %>% 
  group_by(species, GCUCode) %>% 
  summarise(across(where(is.numeric), 
                meanNA, .names = '{col}')) %>%
  drop_na() %>%
  ggplot(aes(x=P0, y=Pi100, 
             group = species,
             color = species)) +
  geom_point() + 
  geom_abline(slope=1, intercept = 0) +
  xlim(0,-5) + 
  ylim(0,-5)


TreeData %>% 
  select(species, GCUCode, TreeCode, TLP, Pitlp) %>% 
  group_by(species, GCUCode) %>% 
  summarise(across(where(is.numeric), 
                   meanNA, .names = '{col}')) %>%
  drop_na() %>%
  ggplot(aes(x=TLP, y=Pitlp, 
             group = species,
             color = species)) +
  geom_point() + 
  geom_abline(slope=1, intercept = 0) +
  xlim(0,-5) + 
  ylim(0,-5)


summ_TLP <- TreeData %>%
  group_by(GCUCode) %>%
  summarise(mean = mean(TLP, na.rm = TRUE), 
            n = n(),
            sdTLP = sd(TLP, na.rm = TRUE),
            CV = (-1)*100 * sdTLP / mean)
summ_TLP$x <- rep(-2.2, length(summ_TLP$GCUCode))
summ_TLP$y <- rep(4, length(summ_TLP$GCUCode))

TreeData %>%
  ggplot(aes(TLP)) +
  geom_histogram(bins = 20) +
  geom_vline(data = summ_TLP,
             mapping = aes(xintercept = mean,
                           col='purple', size=1)) +
  theme_classic() +
  My_Theme +
  labs(title = "TLP P. nigra") +
  facet_wrap(vars(GCUCode)) +
  geom_text(data = summ_TLP,
            mapping = aes(x = x,
                          y = y,
                          label = format(round(CV, 1), nsmall = 1)),
            size = 5) +
  theme(legend.position = "none")


####### Figures capacitance #####

My_Theme = theme(
  axis.title.x = element_text(size=rel(1.5)),
  axis.text.x = element_text(size=rel(1.5)),
  axis.title.y = element_text(size=rel(1.5)),
  axis.text.y = element_text(size=rel(1.5)),
  title = element_text(size=rel(1.5)))

# selm does a linear model on data with a skewed error distribution (skew normal)
# library(sn)
# pip <- TimeExpdata %>%
#   selm(Cum_water_loss ~ CumTime, 
#        na.action = na.omit, family = 'SN',
#        data = ., method = 'MLE')
# 
# summary(pip)

TimeExpdata %>%
  ggplot(aes(x = WP,
             y = Cum_water_loss,
             color = species)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',formula=y~poly(x,2)) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance") +
  xlab('Water potential, MPa') +
  ylab('water loss, % of satur weight')

TimeExpdata %>%
  ggplot(aes(x = WP,
             y = Cum_water_loss.mass,
             color = species)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',formula=y~poly(x,2)) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance") +
  xlab('Water potential, MPa') +
  ylab('% water loss / leaf mass')

TreeData <- full_join(TreeData, TreeData %>%
                        group_by(species, GCUCode) %>%
                        select(species, GCUCode, TreeCode, Cap_LA, lma_hv, pct_leaf_branch_saturmass) %>%
                        summarise(GCU_LMA       = meanNA(lma_hv),
                                  GCU_Cap_LA    = meanNA(Cap_LA),
                                  GCU_lf_branch = meanNA(pct_leaf_branch_saturmass))
)

m0 <-  lmer(RWC_branch ~ WP + I(WP^2) +
              (1 + WP |species: GCUCode), 
            na.action = na.omit, data = TimeExpdata, REML = TRUE)

fit <- m0@frame
fit$fit <-predict(m0, re.form= ~ (1 + WP|species:GCUCode), 
                   na.action = na.pass)

anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)

TimeExpdata %>%
  ggplot(aes(x = WP,
             y = RWC_branch,
             color = species)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~poly(x,2),
              se = TRUE) +
  geom_line(data=fit, 
            aes(x=WP, y=fit,
                group=GCUCode),
            color='black', 
            size=1, show.legend = FALSE) +
  geom_vline(aes(xintercept = TLP),
             data = TreeData  ) +
  labs(x = 'Water potential',
       y = "Relative Water Content",
       title = expression('Capacitance calculations, ' ~ R^2 ~ '= 0.78 (0.87)')
       ) +
  theme_classic() +
  My_Theme +
  facet_wrap(vars(GCUCode))

TimeExpdata %>%
  ggplot(aes(x = WP,
             y = Cum_water_loss.LA)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~poly(x,2),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance") +
  xlab('Water potential, MPa') +
  ylab('water loss, relative to branch leaf area') +
  # ylim(0, 0.03) +
facet_wrap(vars(GCUCode))

TimeExpdata %>%
  ggplot(aes(x = cum.desicc.time,
             y = Cum_water_loss)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~log(x),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance") +
  xlab('time, min') +
  ylab('water loss, % of saturated weight') +
  facet_wrap(vars(GCUCode))


TimeExpdata %>%
  ggplot(aes(x = cum.desicc.time,
             y = WP,
             color = species)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~log(x),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance") +
  xlab('time, min') +
  ylab('water potential, MPa') +
  facet_wrap(vars(GCUCode))

#_________________________________________________________________________

# comparison of leaf-level and branch-level capacitance
# no significant relationship

m0 <-  lmer(Cap_LA ~ Cbulk +
              (-1 + Cbulk|species:GCUCode), 
            na.action = na.omit, data = TreeData %>%
              mutate(Cap_LA = Cap_LA / 18 * 1000), REML = TRUE)

pippo <- TreeData %>%
  mutate(Cap_LA = Cap_LA / 18 * 1000) %>%
  group_by(species, GCUCode) %>%
  select(Cap_LA, Cbulk) %>%
  summarise(across(where(is.numeric),meanNA, 
                   .names = '{col}'))



m0 <-  lmer(Cap_LA ~ Cbulk +
              (1|species), 
            na.action = na.omit, data = pippo , REML = TRUE)


fit0 <- m0@frame
fit0$fit <-predict(m0, re.form= ~ (1|species), 
                   na.action = na.pass)

anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)

My_Theme = theme(
  axis.title.x = element_text(size=rel(1.2)),
  axis.text.x = element_text(size=rel(1.2)),
  axis.title.y = element_text(size=rel(1.2)),
  axis.text.y = element_text(size=rel(2)),
  title = element_text(size=rel(2.0)))

# tree level
  
  
  
TreeData %>% 
  # capacitance units from g to mmol
  mutate(Cap_LA = Cap_LA / 18 * 1000) %>%
  ggplot(aes(x = Cbulk, 
             y = Cap_LA, 
             group = species, 
             color=species)) + 
  geom_point(size=2) + 
  geom_line(data=fit0, 
            aes(x=Cbulk, 
                y=fit,
                group=species,
                color=species), 
            size=0.2, show.legend = FALSE) +
  theme_classic() + 
  My_Theme +
  geom_abline(intercept = 0, slope = 1) +
  geom_abline(intercept = 0, slope = 30) +
  geom_text(mapping = aes(x = 500, y = 15000, label = 'slope= 30:1'),
            hjust   = 'right',
            vjust   = 'bottom',
            size = 20 / .pt,
            color = 'black') +
  geom_text(mapping = aes(x = 2000, y = 1000, label = 'slope= 1:1'),
            hjust   = 'right',
            vjust   = 'bottom',
            size = 20 / .pt,
            color = 'black') +
  labs(title = "Method comparison") +
  xlab('Leaf-level capacitance') +
  ylab('Branch-level capacitance')
  

m0 <-  lmer(Cap_mass ~ C_mass +
              (1 |species:GCUCode), 
            na.action = na.omit, data = TreeData %>%
              mutate(C_mass = Cbulk * LA /DW), 
            REML = TRUE)



TreeData %>% 
  # capacitance units from g to mmol
  mutate(C_mass = Cbulk * LA /DW) %>%
  ggplot(aes(x = C_mass, 
             y = Cap_mass, 
             group = species, 
             color=species)) + 
  geom_point(size=2) + 
  # geom_line(data=fit0, 
  #           aes(x=Cbulk, 
  #               y=fit,
  #               group=species,
  #               color=species), 
  #           size=0.2, show.legend = FALSE) +
  theme_classic() + 
  My_Theme +
  geom_abline(intercept = 0, slope = 1) +
  geom_abline(intercept = 0, slope = 0.01) +
  geom_text(mapping = aes(x = 500, y = 15000, label = 'slope= 30:1'),
            hjust   = 'right',
            vjust   = 'bottom',
            size = 20 / .pt,
            color = 'black') +
  geom_text(mapping = aes(x = 2000, y = 1000, label = 'slope= 1:1'),
            hjust   = 'right',
            vjust   = 'bottom',
            size = 20 / .pt,
            color = 'black') +
  labs(title = "Method comparison") +
  xlab('Leaf-level capacitance') +
  ylab('Branch-level capacitance')




####### Figures isotope #####

My_Theme = theme(
  axis.title.x = element_text(size=rel(1.5)),
  axis.text.x = element_text(size=rel(2)),
  axis.title.y = element_text(size=rel(1.5)),
  axis.text.y = element_text(size=rel(2)),
  title = element_text(size=rel(1.5)))

iso_means <- isotope %>% 
  group_by(GCUCode) %>% 
  summarise(across(
    where(is.numeric),
    list(mn = meanNA, se=sterr),
    .names = '{col}_{fn}'))


iso_means %>%
  ggplot(aes(x=GCUCode, y=N_mn)) +
  geom_point() + 
  geom_errorbar(aes(ymin = N_mn-N_se, ymax = N_mn+N_se), width = 0.2) 

iso_means %>%
  ggplot(aes(x=GCUCode, y=C_mn)) +
  geom_point() + 
  geom_errorbar(aes(ymin = C_mn-C_se, ymax = C_mn+C_se), width = 0.2) 

iso_means %>%
  ggplot(aes(x=GCUCode, y=d13C_mn)) +
  geom_point() + 
  geom_errorbar(aes(ymin = d13C_mn-d13C_se, ymax = d13C_mn+d13C_se), 
                width = 0.2)

iso_means %>%
  ggplot(aes(x=GCUCode, y=d15N_mn)) +
  geom_point() + 
  geom_errorbar(aes(ymin = d15N_mn-d15N_se, ymax = d15N_mn+d15N_se), 
                width = 0.2)

iso_means %>% 
  select(! c(GCUCode, Sample_mn, Sample_se, N_se, C_se, d13C_se, d15N_se, Tree_mn, Tree_se)) %>% 
cor(.)



####### HV Needle shrinkage calcs #####

HV_compare <- HV_compare %>%
  mutate(Area2= ((2 * thickness + diameter)/4 * pi + diameter) * length) %>%
  select(!Area2) %>%
  #rename(TreeCode = TreeCode)

HV_compare%>%
 ggplot(aes(x=Area, y=Area2, group=GCUCode))+
   geom_point(aes(color=GCUCode))
 
 HV_compare<-HV_compare %>%
   ggplot(aes(x=area, y=Area2, group=status))+
  geom_point(aes(color=status))

HV_mean <-HV_compare %>%
  group_by(GCUCode, TreeCode, status) %>%
  summarise(Area = meanNA(area),
            thickness = meanNA(thickness),
            diameter = meanNA(diameter),
            length = meanNA(length)) %>%
  ungroup()

m0 <- lmer(thickness  ~ status + (1|GCUCode/TreeCode), HV_mean)  # no difference
m0 <- lmer(diameter  ~ status + (1|GCUCode/TreeCode), HV_mean)  
m0 <- lmer(length  ~ status + (1|GCUCode/TreeCode), HV_mean)
m0 <- lmer(Area  ~ status + (1|GCUCode/TreeCode), HV_mean)  
summary(m0)
r.squaredGLMM(m0)
check_model(m0)

# all CV with one exception lower than 2%
HV_mean<-HV_mean %>%
  group_by(GCUCode) %>%
  select(!c(thickness, diameter, length)) %>%
  pivot_wider(., names_from = 'status', values_from = 'Area') %>%
  mutate(ratio = dry / fresh) %>%
  summarise(mean = meanNA(ratio),
            se   = sterr(ratio),
            CV   = 100*se/mean) %>%
  ungroup()
  
# significant differences across GCU in ratios
anova(HV_mean %>%
  select(!c(thickness, diameter, length)) %>%
  pivot_wider(., names_from = 'status', values_from = 'Area') %>%
  mutate(ratio = dry / fresh) %>%
  lmer(ratio  ~ GCUCode + (1|TreeCode), .) ) # no difference

####### EXPORT DATA by Tree  ####

# this will need changing in new version of dplyr,
# as in, "{.col}_{.fn}"

export1 <-  TreeData %>%
  group_by(species, GCUCode, TreeCode) %>%
  select(
    # d_mass_bark, d_mass_leaves, d_mass_wood, 
    #      s_mass_bark, s_mass_leaves, s_mass_wood, 
    #      Cap, Cap_LA, Cap_mass, 
         Cap_RWC,
         # Leaf_area_CAP, sla_hv
  ) %>%
  summarise(across(
    where(is.numeric),
    meanNA,
    .names = '{col}')) 


setwd("D:/Dropbox/WP2/Data/2-Curated_data/CAP")
write.csv(export1, file='Capacitance.csv')


setwd("D:/Dropbox/WP2/R routines/output")
write.csv(TimeExpdata, file='TimeExpdata.csv')


####### EXPORT DATA by GCU  ####

export2 <- TreeData %>%
  group_by(species, GCUCode) %>%
  select(d_mass_bark, d_mass_leaves, d_mass_wood, 
         s_mass_bark, s_mass_leaves, s_mass_wood, 
         Cap, Cap_LA, Cap_mass, Cap_RWC,
         Leaf_area_CAP, sla_hv
  ) %>%
  summarise(across(
    where(is.numeric),
    list(mn = meanNA, CI = sterr),
    .names = '{col}_{fn}'))


setwd("D:/Dropbox/WP2/DATA")
write.csv(export2, file='export_Nico&Herve_byGCU.csv', sep = ',')


####### EXPORT DATA by species ####

export3 <- TreeData %>%
  group_by(species) %>%
  select(d_mass_bark, d_mass_leaves, d_mass_wood, 
         s_mass_bark, s_mass_leaves, s_mass_wood, 
         Cap, Cap_LA, Cap_mass, Cap_RWC,
         Leaf_area_CAP, sla_hv
  ) %>%
  summarise(across(
    where(is.numeric),
    list(mn = meanNA, CI = sterr),
    .names = '{col}_{fn}'))


setwd("D:/Dropbox/WP2/DATA")
write.csv(export3, file='export_Nico&Herve_byspecies.csv', sep = ',')

####### EXPORT ALL ####
#library(xlsx)
library(openxlsx)
library(readxl)
write.xlsx(as.data.frame(export1), file="Synthesis_CAP.xlsx", sheetName="Individual", row.names=FALSE)
write.xlsx(as.data.frame(export2), file="Synthesis_CAP.xlsx", sheetName="GCU", append=TRUE, row.names=FALSE)
write.xlsx(as.data.frame(export3), file="Synthesis_CAP.xlsx", sheetName="Species", append=TRUE, row.names=FALSE)


