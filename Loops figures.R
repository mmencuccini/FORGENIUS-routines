
####### Declare libraries #####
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



# library conflicts  ___________________________________________________________________________####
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

####### Import data (CAP folder) #####

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/CAP")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/CAP', substring(all_dirs, first = 3), sep='/')
all_dirs_names <- all_dirs_names[-1] # excludes Capacitance folder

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
  
  all_file_names <- all_file_names[all_file_names!="Synthesis_CAP.xlsx"]
  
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

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/CV")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/CV', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 
all_file_names <- if(length(all_file_names)>1) tail(all_file_names)[-1] else all_file_names

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "individual", rows = 1:2)
CAV <- tibble(header) 
CAV <- CAV %>%
  mutate(species = as.factor(species)) %>%
  mutate(TreeCode = as.factor(individual)) %>%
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
      mutate(TreeCode = as.factor(individual))
    CAV <- dplyr::full_join(CAV, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }
  
}


####### Import data (FS trees folder) #####

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/FS_trees")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/FS_trees', all_dirs, sep='/')

# this to only use Year 1 species for the moment
all_dirs_names <- all_dirs_names[c(-1,-3)]

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
IndivTree <- tibble(header)


for(l in all_dirs_names) {
  
  setwd(l)
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  for(i in 1:length(all_file_names) ) {
    
    if( all(all_file_names[i] != 'ESP0049_FS_GS_WP2_FIELD_DATA.xlsx'&
            all_file_names[i] != 'ESP0124_FS_GS_WP2_FIELD_DATA.xlsx' &
            all_file_names[i] != 'ESP0156_FS_GS_WP2_FIELD_DATA.xlsx') ) {
      data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
      data_sh$TreeCode <-  as.numeric((data_sh$TreeCode))
      data_sh <- data_sh %>% filter(type == 'FS')
      IndivTree <- dplyr::full_join(IndivTree, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
  }
}


IndivTree <- IndivTree %>%
  mutate(TreeCode = as.factor(TreeCode)) %>%
  rename(Species = species) %>%
  filter(type == 'FS')

####### Import data (Gmin folder) #####


setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/Gmin")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/WP2/DATA/2-Curated_data/Gmin', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 


Gmin_Pn <- openxlsx::read.xlsx(all_file_names[1], sheet = "Populus_nigra")
Gmin_Pn <- Gmin_Pn  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood))
Gmin_Pp <- openxlsx::read.xlsx(all_file_names[1], sheet = "Pinus_pinaster")
Gmin_Pp <- Gmin_Pp  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood))

Gmin <- dplyr::full_join(Gmin_Pn, Gmin_Pp) %>% 
  distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
  drop_na(GCUCode)

Gmin_Fs <- openxlsx::read.xlsx(all_file_names[1], sheet = "Fagus_sylvatica")
Gmin_Fs <- Gmin_Fs %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood)) 
Gmin <- dplyr::full_join(Gmin, Gmin_Fs) %>% 
  distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
  drop_na(GCUCode)

Gmin_Ps <- openxlsx::read.xlsx(all_file_names[1], sheet = "Pinus_sylvestris")
Gmin_Ps <- Gmin_Ps  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood)) 
Gmin <- dplyr::full_join(Gmin, Gmin_Ps) %>% 
  distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
  drop_na(GCUCode)

####### Import data (HV folder) #####

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/HV")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/HV', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
HV <- tibble(header)

for(l in all_dirs_names) {
  
  setwd(l)
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
    HV <- dplyr::full_join(HV, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }
}

# HV <- HV %>%
# dplyr::select(! c( "Filename.scanner"))

####### Import data (HV DRY LEAVES folder) #####

setwd("C:/Users/s.hernando/Dropbox/WP2/S/DATA/2-Curated_data/HV_dry_samples/Pinus pinaster S2")

all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Ind_Measures", rows = 1:2)
HV_dry <- tibble(header)


for(i in 1:length(all_file_names) ) {
  
  GCU_name <- strsplit(all_file_names[i],'_')[[1]][1]
  
  data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Ind_Measures")
  data_sh <- data_sh %>%
    mutate(GCUCode = GCU_name)
  
  HV_dry <- dplyr::full_join(HV_dry, data_sh) %>% 
    distinct(.keep_all = TRUE) # this avoids replicating values from previous merges
  
}


setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/HV")

all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Ind_Measures", rows = 1:2)
HV_fresh <- tibble(header)

for(i in 1:length(all_file_names) ) {
  
  GCU_name <- strsplit(all_file_names[i],'_')[[1]][1]
  
  data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Ind_Measures")
  data_sh <- data_sh %>%
    mutate(GCUCode = GCU_name)
  
  HV_fresh <- dplyr::full_join(HV_fresh, data_sh) %>% 
    distinct(.keep_all = TRUE) # this avoids replicating values from previous merges
}

HV_compare <- full_join(HV_fresh %>%
                          mutate(status = 'fresh'), 
                        HV_dry %>%
                          mutate(status = 'dry'))

####### Import data (PV folder) #####

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/PV")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/PV', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Data_PV", rows = 1:2)
PV <- tibble(header) %>%
  mutate(remark_PV = as.character(remark_PV))

for(l in all_dirs_names) {
  
  setwd(l)
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Data_PV")
    PV <- dplyr::full_join(PV, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }
}


####### Import data (SLA folder) #####

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/SLA")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/SLA', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
SLA <- tibble(header)

for(l in all_dirs_names) {
  
  setwd(l)
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
    SLA <- dplyr::full_join(SLA, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }
}


####### Import data (TLP folder) #####

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/TLP")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/TLP', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 


header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
TLP <- tibble(header)


for(l in all_dirs_names) {
  
  setwd(l)
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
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

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/WD")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/WD', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
WD <- tibble(header) %>%
  mutate(notes_WD = as.character(notes_WD))

for(l in all_dirs_names) {
  
  setwd(l)
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
    data_sh <- data_sh %>%
      mutate(notes_WD = as.character(notes_WD))
    WD <- dplyr::full_join(WD, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }
}


WD <- WD %>%
  mutate(TreeCode  = as.factor(TreeCode))

####### ANALYSIS CAPACITANCE DATA ####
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
  rename(dry_wgt_stem_tot = d_weight_branch_stem) %>%
  dplyr::select(country, species, GCUCode, TreeCode, d_weight_leaf_wp, 
                d_weight_branch_leaf, dry_wgt_stem_tot) %>%
  drop_na(GCUCode)
####### CAPACITANCE ####
capacitance <- capacitance %>%
  group_by(GCUCode, TreeCode) %>%
  mutate(water.loss = (first(weight) - weight) / first(weight) ) %>% # subtracts saturated weight
  # mutate_at(c('water.loss'), ~.- nth(., 2))  %>% # -nth(2) subtracts the second number from water loss by group
  drop_na(GCUCode) %>% 
  replace((.)<0, NA ) %>% # eliminates first negative
  mutate(water.loss = (100) * water.loss) %>%
  mutate(WP = (-0.1) * water_pot) %>%
  mutate(desiccation.time = replace_na(des_time, 0)) %>%
  mutate(cum.desicc.time = cumsum(des_time)) %>%
  mutate(cum.desicc.time = cum.desicc.time - first(cum.desicc.time) ) %>% # subtracts 1st value
  mutate(CumTime = scale(cum.desicc.time, center = FALSE, scale = TRUE)) %>%
  ungroup()
####### upscaling ####
upscaling <- upscaling %>%
  mutate(X..satur.mass.in.leaves = s_mass_leaves /(s_mass_bark + s_mass_wood + s_mass_leaves)) %>%
  mutate(X..dry.mass.in.leaves = d_mass_leaves /(d_mass_bark + d_mass_wood + d_mass_leaves)) %>%
  mutate(pct_bark_stem_drymass    = d_mass_bark_in_stem* 100) %>%
  mutate(pct_bark_stem_freshmass  = f_mass_bark_in_stem * 100) %>%
  mutate(pct_bark_stem_saturmass  = s_mass_stem * 100) %>%
  mutate(pct_release_bark    = release_bark) %>%
  mutate(pct_release_wood    = release_wood) %>%
  mutate(pct_release_leaves  = release_leaves) %>%
  mutate(pct_leaf_stem_saturmass = X..satur.mass.in.leaves) %>%
  mutate(pct_leaf_stem_drymass = X..dry.mass.in.leaves) %>%
  mutate(dry_mass_stem = (d_mass_bark + d_mass_wood)) %>%
  mutate(dry_mass_leaves = d_mass_leaves) %>%
  mutate(dry_mass_branch = (d_mass_bark + d_mass_wood + d_mass_leaves)) %>% 
  dplyr::select(!c(wat_loss_wood_sample, wat_loss_1_leaf_sample, wat_loss_bark_sample,
                   d_mass_bark_in_stem, f_mass_bark_in_stem, s_mass_stem)) %>%
  dplyr::select(!starts_with('fresh')) %>%
  dplyr::select(!c(release_bark, release_wood, release_leaves, d_mass_leaves)) %>%
  drop_na(GCUCode)
####### HV ####

HV <- HV %>%
  rename(under_bark_diameter_HV = under_bark_diameter) %>%
  rename(over_bark_diameter_HV = over_bark_diameter) %>%
  # leaf in cm2; 0.5 transforms to half the total surface area
  mutate(Leaf.area.HV = 0.5 * leaf_area_sample * d_weight_total /(d_weight_sample)) %>%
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
  select(!c('id'))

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
  dplyr::select(!c(Dilution, Final_Osm)) %>%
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
  select(!c('_TYPE_', '_FREQ_', 'id', 'site', 'individual'))

####### PV ####

PV <- PV %>%
  mutate(species = as.factor(species)) %>%
  mutate(GCUCode  = as.factor(GCUCode)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode))) %>%
  mutate(country = as.factor(country)) %>%
  mutate(SLA_from_PV = SLA) %>% # in m2/g
  mutate(LMA_from_PV = 1 / SLA) %>% # in g/m2
  mutate(Pi100 = (-1) * Pi100) %>%
  mutate(Pitlp = (-1) * Pitlp) %>%
  select(!c(SLA, LMA)) %>%
  drop_na(GCUCode)

####### SLA ####

SLA <- SLA %>%
  # leaf in cm2; 0.5 transforms to half the total surface area
  mutate(sla_hv = 0.5 * sla_hv) %>%
  mutate(species  = as.factor(species)) %>%
  mutate(GCUCode  = as.factor(GCUCode)) %>%
  mutate(TreeCode = as.factor(TreeCode)) %>%
  mutate(country = as.factor(country)) %>%
  drop_na(GCUCode) %>%
  select(!c('id'))

####### Gmin ####

Gmin <- Gmin %>%
  mutate(SLA_from_Gmin  = SLA) %>%
  mutate(LMA_from_Gmin  = LMA) %>%
  select(!c(SLA, LMA)) %>%
  drop_na(GCUCode)  %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode))) %>%
  select(!c('id'))

####### TimeExpdata ####

TimeExpdata <- full_join(SLA, capacitance)


TimeExpdata <- full_join(TimeExpdata, dryweights) %>%
  group_by(species, GCUCode, TreeCode) %>%
  #mutate(n.lvs = length(WP)) %>%
  #mutate(onelfWP.wgt = d_weight_leaf_wp / n.lvs) %>%
  # rev add dry mass WP leaves sampled from beginning to end of experiment
  #mutate(dry_cumlfWP.wgt = rev(cumsum(onelfWP.wgt))) %>%
  # this dry varying leaf weight useful later on to scale transpiration by actual leaf areas
  mutate(dry_wgt_leaf_tot = d_weight_branch_leaf) %>% 
  #mutate(dry_wgt_leaf_tot = d_weight_branch_leaf+dry_cumlfWP.wgt)
  mutate(leaf_stem_mass_ratio = dry_wgt_leaf_tot / dry_wgt_stem_tot) %>%
  dplyr::select(!c(measure_num, eq_time, d_weight_leaf_wp,
                   d_weight_branch_leaf)) %>%
  #dplyr::select(!c(measure_num, eq_time, d_weight_leaf_wp, n.lvs,
  #                 onelfWP.wgt, d_weight_branch_leaf)) %>%
  drop_na(GCUCode)


TimeExpdata <- full_join(TimeExpdata, upscaling) 

TimeExpdata <- full_join(TimeExpdata, partitioning)

TimeExpdata <- full_join(TimeExpdata, HV)

TimeExpdata <- TimeExpdata %>%
  group_by(species, GCUCode, TreeCode) %>%
  drop_na(GCUCode) %>% 
  mutate(Leaf.area.total = sla_hv * dry_wgt_leaf_tot) %>%
  mutate(water.loss.LA = (first(weight) - weight) / Leaf.area.total ) %>% # subtracts saturated weight
  mutate(water.loss.mass = (first(weight) - weight) / dry_wgt_leaf_tot ) %>% # subtracts saturated weight
  # mutate_at(c('water.loss'), ~.- nth(., 2))  %>% # -nth(2) subtracts the second number from water loss by group
  # replace((.)<0, NA ) %>% # eliminates first negative
  # gives almost the same result
  # mutate(Cap = water.release.branch / (fresh.leaf.WP-saturated.leaf.WP)) %>%
  mutate(Cap = wat_release_branch / (first(WP) - WP_fresh)) %>%
  mutate(Cap_mass = Cap / dry_mass_branch) %>%
  mutate(Cap_LA = Cap / (dry_mass_leaves * sla_hv)) %>%
  mutate(Cum_water_loss = first(weight) - weight)  %>% # subtracts saturated weight
  mutate(M_br_fresh = s_mass_branch - Cum_water_loss) %>%
  mutate(M_br_dry = d_mass_bark + d_mass_wood + dry_mass_leaves) %>%
  mutate(WC_branch = (M_br_fresh - M_br_dry))%>%
  mutate(RWC_branch = (M_br_fresh - M_br_dry) / (s_mass_branch - M_br_dry))

TimeExpdata <- full_join(TimeExpdata, Gmin)

####### TreeData #####

TreeData <- full_join(WD, dryweights)
TreeData <- full_join(TreeData, upscaling)
TreeData <- full_join(TreeData, partitioning)
TreeData <- full_join(TreeData, TLP)
TreeData <- full_join(TreeData, CAV)
TreeData <- full_join(TreeData, PV)
TreeData <- full_join(TreeData, SLA)
TreeData <- full_join(TreeData, HV)
TreeData <- full_join(TreeData, Gmin)


#IndivTree <- IndivTree %>%
# mutate(Species = as.factor(species)) %>%
# mutate(country = as.factor(country)) %>%
# mutate(GCUCode = as.factor(GCUCode)) %>%
#mutate(TreeCode = as.factor(TreeCode)) %>%
# mutate(Asw = pi * (lg_tot^2 - (lg_tot - lg_sapwood)^2) ) %>%
# mutate(Crwn_Sz  = (e_crown + w_crown) * (s_crown + n_crown) ) %>%
#mutate(Crwn_Vol = Crwn_Sz * ht) %>%
#dplyr::select(! c(n_crown, e_crown, s_crown, w_crown,
#lg_tot, lg_sapwood) ) %>%
#mutate(GCUCode = fct_recode(GCUCode, 'AUPO51' = 'AU_PO_51')) %>%
#drop_na(GCUCode)


#TreeData <- full_join(TreeData, IndivTree)


# water mass fractions by tissues
TreeData <- TreeData %>%
  mutate(WtrMsFrct_Lf = (s_mass_leaves - dry_mass_leaves) / (s_mass_branch - dry_mass_branch)) %>%
  mutate(WtrMsFrct_bk = (s_mass_bark - d_mass_bark)     / (s_mass_branch - dry_mass_branch)) %>%
  mutate(WtrMsFrct_wd = (s_mass_wood - d_mass_wood)     / (s_mass_branch - dry_mass_branch)) %>%
  mutate(WtrRatio_Lf = (s_mass_leaves -  dry_mass_leaves) / (dry_mass_leaves)) %>%
  mutate(WtrRatio_bk = (s_mass_bark  - d_mass_bark)     / (d_mass_bark)) %>%
  mutate(WtrRatio_wd = (s_mass_wood - d_mass_wood)     / (d_mass_wood)) %>%
  mutate(WtrMsTot     = (s_mass_leaves - dry_mass_leaves) + 
           (s_mass_bark - d_mass_bark) + 
           (s_mass_wood - d_mass_wood) ) %>%
  mutate(pct_leaf_branch_saturmass = s_mass_leaves/ s_mass_branch,
         pct_bark_branch_saturmass = s_mass_bark   / s_mass_branch,
         pct_wood_branch_saturmass = s_mass_wood   / s_mass_branch)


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
  mutate(Cap_mass = (first(weight) - weight)  / dry_mass_branch) %>%
  drop_na(GCUCode, Cap_mass, WP) %>% 
  do(as.data.frame(rbind(summary(lm(Cap_mass ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('Std. Error', 't value', 'Pr(>|t|)')) %>%
  rename(Cap_mass = Estimate) 


CAP3 <- TimeExpdata %>%
  group_by(species, GCUCode, TreeCode) %>%
  mutate(Cap_LA = (first(weight) - weight)  / (dry_mass_leaves * sla_hv) ) %>%
  drop_na(GCUCode, Cap_LA, WP) %>% 
  do(as.data.frame(rbind(summary(lm(Cap_LA ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('Std. Error', 't value', 'Pr(>|t|)')) %>%
  rename(Cap_LA = Estimate) 


TreeData <- full_join(TreeData, CAP1)
TreeData <- full_join(TreeData, CAP2)
TreeData <- full_join(TreeData, CAP3)

####### loop figures ####
library(ggplot2)
library(ggpubr)

My_Theme = theme(
  axis.title.x = element_text(size=rel(1)),
  axis.text.x = element_text(size=rel(1)),
  axis.title.y = element_text(size=rel(1)),
  axis.text.y = element_text(size=rel(1)),
  title = element_text(size=rel(1)))

conflict_prefer("plot_grid", "cowplot")

### loops Water potential_water content Tree level
setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots/WP_water content')
for(j in unique(TimeExpdata$species)){
  
  p<- TimeExpdata %>%
    filter(species == j )
  
  
  
for(k in  unique(p$GCUCode)){
  
  p1<- p %>%
    filter(GCUCode == k )
  n <- 1
  plots<- list ()
  
 for(i in  unique(p1$id)) {
   
   p2 <- p1 %>%
     filter(id      == i )
   
 fig <- p2 %>%
   ggplot(., aes( x =WP,
                y = water.loss,  Width =1)) +
    geom_point(size=0.5)  +
    geom_smooth(method='lm',formula=y~poly(x,2)) +
    theme_classic() +
    My_Theme +
    labs(title= paste('PV curves',i, k, sep =', ')) +
    xlab('Water potential, MPa') +
    ylab('water loss, % of saturated weight')
 plots[[n]]= fig
 
 n <- n + 1
 
 }

  
  ggarrange(plotlist = plots, labels= paste (j, k, sep =', '), nrow = n/2, ncol = 2)
  
  ggsave (paste0(j,'_', k,'_WP_WatCont.pdf'))
  
  }
}


####### loops 1_Water potential_1-RWC Tree level
setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots/1_WP_water content') 

for(j in unique(TimeExpdata$species)){
  
  p<- TimeExpdata %>%
    filter(species == j )
  
 
  
  for(k in  unique(p$GCUCode)){
    
    p1<- p %>%
      filter(GCUCode == k )
    n <- 1
    plots<- list ()
    
    for(i in  unique(p1$id)) {
      
      p2 <- p1 %>%
        filter(id      == i )
      
      fig <- p2 %>%
        ggplot(., aes( x =1-RWC_branch,
                       y = 1/WP,  Width =1)) +
        geom_point(size=0.5)  +
        geom_smooth(method='lm',formula=y~poly(x,2)) +
        theme_classic() +
        My_Theme +
        labs(title= paste('PV curves',i, k, sep =', ')) +
        xlab('1-RWC') +
        ylab('1/Water potential')
      plots[[n]]= fig
      
      n <- n + 1
      
    }
    
    
    ggarrange(plotlist = plots, labels= paste (j,'_',k, sep =', '), nrow = n/2, ncol = 2)
    
    ggsave (paste0(j,'_', k,'_1_WP_RWC.pdf'))
    
  }
}


### loops Water potential_water content GCU level
setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots/WP_water content')
for(j in unique(TimeExpdata$species)){
  
  p<- TimeExpdata %>%
    filter(species == j )
  n <- 1
  plots<- list ()
  for(k in  unique(p$GCUCode)){
    
    p1<- p %>%
      filter(GCUCode == k )
      
      fig <- p1 %>%
        ggplot(., aes( x =WP,
                       y = water.loss,  Width =1)) +
        geom_point(size=0.5)  +
        geom_smooth(method='lm',formula=y~poly(x,2)) +
        theme_classic() +
        My_Theme +
        labs(title= paste('PV curves', k, sep =', ')) +
        xlab('Water potential, MPa') +
        ylab('water loss, % of saturated weight')
      plots[[n]]= fig
      n <- n + 1 
    }
    
    
  ggarrange (plotlist = plots, labels= paste (j, 'All GCU'), nrow = n/3, ncol = 3)
    
    ggsave (paste0(j,'_All GCU_WP_WatCont.pdf'))
    
  }



### loops 1_Water potential_1-RWC GCU level
setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots/1_WP_water content') 

for(j in unique(TimeExpdata$species)){
  
  p<- TimeExpdata %>%
    filter(species == j )
  
  n <- 1
  plots<- list ()
  
  for(k in  unique(p$GCUCode)){
    
    p1<- p %>%
      filter(GCUCode == k )
    
    
      
      fig <- p1 %>%
        ggplot(., aes( x =1-RWC_branch,
                       y = 1/WP,  Width =1)) +
        geom_point(size=0.5)  +
        geom_smooth(method='lm',formula=y~poly(x,2)) +
        theme_classic() +
        My_Theme +
        labs(title= paste('PV curves', k, sep =', ')) +
        xlab('1-RWC') +
        ylab('1/Water potential')
      plots[[n]]= fig
      
      n <- n + 1
      
    }
    
    
    ggarrange(plotlist = plots, labels= paste (j, 'All GCU'), nrow = n/3, ncol = 3)
    
    ggsave (paste0(j,'_All GCU _1_WP_RWC.pdf'))
    
  }

### loops Water potential_water content species level
setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots/WP_water content')
n <- 1
plots<- list ()
for(j in unique(TimeExpdata$species)){
  
  p<- TimeExpdata %>%
    filter(species == j )
    
    fig <- p %>%
      ggplot(., aes( x =WP,
                     y = water.loss,  Width =1)) +
      geom_point(size=0.5)  +
      geom_smooth(method='lm',formula=y~poly(x,2)) +
      theme_classic() +
      My_Theme +
      labs(title= paste('PV curves', j, sep =', ')) +
      xlab('Water potential, MPa') +
      ylab('water loss, % of saturated weight')
    plots[[n]]= fig
    n <- n + 1 
    
  }
  
ggarrange (plotlist = plots, labels= paste ( 'All species'), nrow = 2, ncol = 2)

ggsave (paste0('_All species_WP_WatCont.pdf'))

### loops 1_Water potential_1-RWC species level
setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots/1_WP_water content') 
{n <- 1
plots<- list ()
for(j in unique(TimeExpdata$species)){
  
  p<- TimeExpdata %>%
    filter(species == j )
    fig <- p %>%
      ggplot(., aes( x =1-RWC_branch,
                     y = 1/WP,  Width =1)) +
      geom_point(size=0.5)  +
      geom_smooth(method='lm',formula=y~poly(x,2)) +
      theme_classic() +
      My_Theme +
      labs(title= paste('PV curves', j, sep =', ')) +
      xlab('1-RWC') +
      ylab('1/Water potential')
    plots[[n]]= fig
    
    n <- n + 1
    ggarrange(plotlist = plots, labels= paste ('All Species'), nrow = 2, ncol = 2)
    
    ggsave (paste0('All species _1_WP_RWC.pdf'))
    
  }
  
  
 
  

