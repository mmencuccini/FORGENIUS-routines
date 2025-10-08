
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
library('openxlsx')
library(bigleaf)
library(smatr)
library(ggrepel)
library(performance)
library(RGraphics)
library(ggbreak)
library(ggpubr) # gives regression line equation, r2 and other details
library(partR2)
#library(GlobalEnv)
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


# library conflicts  _______________________________####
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

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_Data/CAP")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_Data/CAP', substring(all_dirs, first = 3), sep='/')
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



for(l in all_dirs_names) {
  
  setwd(l)
  
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  #all_file_names <- all_file_names[all_file_names!="Synthesis_CAP.xlsx"]
  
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
  
  
}



####### Import data (CAV folder) #####

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_Data/CV")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/CV', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 
all_file_names <- if(length(all_file_names)>1) tail(all_file_names)[-1] else all_file_names

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "individual", rows = 1:2)
CAV <- tibble(header) 
CAV <- CAV %>%
  mutate(id = as.factor(id)) %>%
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
      mutate(id = as.factor(id)) %>%
      mutate(species = as.factor(species)) %>%
      mutate(GCUCode  = as.factor(GCUCode)) %>%
      mutate(TreeCode = as.factor(individual))
    CAV <- dplyr::full_join(CAV, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }
  
}


####### Import data (HV folder) #####

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_Data/HV")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_Data/HV', all_dirs, sep='/')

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


####### Import data (SLA folder) #####

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_Data/SLA")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_data/SLA', substring(all_dirs, first = 3), sep='/')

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

setwd("C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_Data/WD")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('C:/Users/s.hernando/Dropbox/S/WP2/DATA/2-Curated_Data/WD', substring(all_dirs, first = 3), sep='/')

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

####### ANALYSIS CAPACITANCE DATA: a) partitioning ####

partitioning <- partitioning %>%
  mutate(d_sgmnt_bark_up  = d_weight_bark_up,
         f_sgmnt_bark_up  = f_weight_bark_up,
         s_sgmnt_bark_up  = s_weight_bark_up,
         d_sgmnt_wood_up  = d_weight_wood_up,
         f_sgmnt_wood_up  = f_weight_wood_up,
         s_sgmnt_wood_up  = s_weight_wood_up,
         d_sgmnt_leaf     = d_weight_leaf_up,
         f_sgmnt_leaf     = f_weight_leaf_up,
         s_sgmnt_leaf     = s_weight_leaf_up,
         d_sgmnt_bark_low = d_weight_bark_low,
         f_sgmnt_bark_low = f_weight_bark_low,
         s_sgmnt_bark_low = s_weight_bark_low,
         d_sgmnt_wood_low = d_weight_wood_low,
         f_sgmnt_wood_low = f_weight_wood_low,
         s_sgmnt_wood_low = s_weight_wood_low
  ) %>%
  mutate(WP_fresh = (-0.1) * f_leaf_wp) %>%
  mutate(WP_satur = (-0.1) * s_leaf_wp) %>%
  drop_na(GCUCode) %>% 
  select(!c(d_weight_bark_up, f_weight_bark_up, s_weight_bark_up, 
            d_weight_wood_up, f_weight_wood_up, s_weight_wood_up, 
            d_weight_leaf_up, f_weight_leaf_up, s_weight_leaf_up, 
            d_weight_bark_low,f_weight_bark_low,s_weight_bark_low, 
            d_weight_wood_low,f_weight_wood_low, s_weight_wood_low))

#### calculate mean between up and low

partitioning<- partitioning %>%
  group_by(country, species, GCUCode, TreeCode) %>%
  rowwise() %>%
  mutate(d_sgmnt_bark = meanNA(c(d_sgmnt_bark_up, d_sgmnt_bark_low )) ) %>%
  mutate(f_sgmnt_bark = meanNA(c(f_sgmnt_bark_up, f_sgmnt_bark_low )) ) %>%
  mutate(s_sgmnt_bark = meanNA(c(s_sgmnt_bark_up, s_sgmnt_bark_low )) ) %>%
  mutate(d_sgmnt_wood = meanNA(c(d_sgmnt_wood_up, d_sgmnt_wood_low )) ) %>%
  mutate(f_sgmnt_wood = meanNA(c(f_sgmnt_wood_up, f_sgmnt_wood_low )) ) %>%
  mutate(s_sgmnt_wood = meanNA(c(s_sgmnt_wood_up, s_sgmnt_wood_low )) ) %>%
  mutate_all(~ifelse(is.nan(.), NA, .)) 

partitioning<- partitioning %>%
  select(!c("d_sgmnt_bark_up", "f_sgmnt_bark_up", "s_sgmnt_bark_up", 
            "d_sgmnt_wood_up", "f_sgmnt_wood_up", "s_sgmnt_wood_up", 
            "d_sgmnt_bark_low","f_sgmnt_bark_low","s_sgmnt_bark_low", 
            "d_sgmnt_wood_low","f_sgmnt_wood_low", "s_sgmnt_wood_low"))

####### b) Capacitance ####
capacitance <- capacitance %>%
  group_by(species, GCUCode, TreeCode) %>%
  #________________________________________________________________________
  # ATTENTION: CHOOSE WHETHER TO FILTER FIRST POINT OR NOT
  filter(water_pot>1) %>%
  #________________________________________________________________________
  mutate(water.loss = (first(weight)- weight)) %>% # subtracts saturated weight
  # mutate_at(c('water.loss'), ~.- nth(., 2))  %>% # -nth(2) subtracts the second number from water loss by group
  drop_na(GCUCode) %>% 
  replace((.)<0, NA ) %>% # eliminates first negative
  # mutate(water.loss = (100) * water.loss) %>%
  mutate(WP = (-0.1) * water_pot) %>%
  mutate(desiccation.time = replace_na(des_time, 0)) %>%
  mutate(cum.desicc.time = cumsum(des_time)) %>%
  mutate(cum.desicc.time = cum.desicc.time - first(cum.desicc.time) ) %>% # subtracts 1st value
  mutate(CumTime = scale(cum.desicc.time, center = FALSE, scale = TRUE)) %>%
  ungroup() %>% 
  select(!id)

####### c) upscaling and merge into CAPACITANCE ####

data_CAP_analysis <- full_join(dryweights, capacitance)


data_CAP_analysis <- inner_join(data_CAP_analysis, partitioning, 
                                by=c('country', 'species', 'GCUCode', 'TreeCode')) 

data_CAP_analysis <- data_CAP_analysis %>%
  group_by(species, GCUCode, TreeCode) %>% 
  mutate(d_mass_bark_in_stem = d_sgmnt_bark / (d_sgmnt_bark + d_sgmnt_wood),
         d_mass_stem_in_branch = d_weight_branch_stem / (d_weight_branch_leaf + d_weight_branch_stem)
  ) %>% 
  # for some species d_weight_leaf_wp for WP also comprises wood
  # applies to: P.sylvestris, F.sylvatica
  # does not apply to: P.nigra, P.pinaster
  mutate(d_mass_bark = case_when(species == "Pinus pinaster" | species == "Populus nigra" ~ 
                                   d_mass_bark_in_stem * d_weight_branch_stem,
                                 species == 'Fagus sylvatica'| species == 'Pinus sylvestris' ~ 
                                   d_mass_bark_in_stem     * (d_weight_branch_stem + d_mass_stem_in_branch * d_weight_leaf_wp)
  )) %>% 
  mutate(d_mass_wood = case_when(species == "Pinus pinaster" | species == "Populus nigra" ~    
                                   (1-d_mass_bark_in_stem) * d_weight_branch_stem,
                                 species == 'Fagus sylvatica'| species == 'Pinus sylvestris' ~ 
                                   (1-d_mass_bark_in_stem) * (d_weight_branch_stem + d_mass_stem_in_branch * d_weight_leaf_wp)
  )) %>%
  mutate(d_mass_leaves = case_when(species == "Pinus pinaster" | species == "Populus nigra"    ~ 
                                     d_weight_branch_leaf + d_weight_leaf_wp,
                                   species == 'Fagus sylvatica'| species == 'Pinus sylvestris' ~ 
                                     d_weight_branch_leaf + (1 - d_mass_stem_in_branch) * d_weight_leaf_wp
  )) %>% 
  mutate(f_mass_bark_in_stem = f_sgmnt_bark / (f_sgmnt_bark + f_sgmnt_wood),
         # this is set to last weight, to compare against segments sampled at the end
         f_mass_branch = last(weight)) %>% 
  mutate(f_mass_leaves = case_when(species == "Pinus pinaster" | species == "Populus nigra"    ~ 
                                     (f_sgmnt_leaf / d_sgmnt_leaf) * (d_weight_branch_leaf + d_weight_leaf_wp),
                                   species == 'Fagus sylvatica'| species == 'Pinus sylvestris' ~ 
                                     (f_sgmnt_leaf / d_sgmnt_leaf) * (d_weight_branch_leaf +(1-d_mass_stem_in_branch) * d_weight_leaf_wp)
  )) %>% 
  mutate(f_mass_stem = f_mass_branch - f_mass_leaves) %>% 
  mutate(f_mass_bark = f_sgmnt_bark / (f_sgmnt_bark + f_sgmnt_wood) * f_mass_stem) %>%
  mutate(f_mass_wood = f_mass_stem - f_mass_bark,
         s_mass_bark_in_stem = s_sgmnt_bark / (s_sgmnt_bark + s_sgmnt_wood), 
         s_mass_branch = first(weight)) %>% 
  mutate(s_mass_leaves = case_when(species == "Pinus pinaster" | species == "Populus nigra"    ~
                                     (s_sgmnt_leaf / d_sgmnt_leaf) * (d_weight_branch_leaf + d_weight_branch_leaf),
                                   species == 'Fagus sylvatica'| species == 'Pinus sylvestris' ~ 
                                     (s_sgmnt_leaf / d_sgmnt_leaf) * (d_weight_branch_leaf +(1-d_mass_stem_in_branch) * d_weight_branch_leaf)
  )) %>% 
  mutate(s_mass_stem = s_mass_branch - s_mass_leaves) %>%
  mutate(s_mass_bark = s_sgmnt_bark / (s_sgmnt_bark + s_sgmnt_wood) * s_mass_stem) %>%
  mutate(s_mass_wood = s_mass_stem - s_mass_bark,
         wat_release_branch = s_mass_branch - f_mass_branch, 
         wat_release_bark   = s_mass_bark   - f_mass_bark, 
         wat_release_wood   = s_mass_wood   - f_mass_wood, 
         wat_release_leaves = s_mass_leaves - s_mass_leaves)

data_CAP_analysis <- data_CAP_analysis %>%
  mutate(pct_leaf_stem_saturmass = s_mass_leaves /(s_mass_bark + s_mass_wood + s_mass_leaves)) %>%
  mutate(pct_leaf_stem_drymass   = d_mass_leaves /(d_mass_bark + d_mass_wood + d_mass_leaves)) %>%
  mutate(pct_bark_stem_drymass    = d_mass_bark_in_stem * 100) %>%
  mutate(pct_bark_stem_freshmass  = f_mass_bark_in_stem * 100) %>%
  mutate(pct_bark_stem_saturmass  = s_mass_bark_in_stem * 100) %>%
  mutate(pct_release_bark    = wat_release_bark / s_mass_bark * 100) %>%
  mutate(pct_release_wood    = wat_release_wood / s_mass_wood * 100) %>%
  mutate(pct_release_leaves  = wat_release_leaves / s_mass_leaves * 100) %>%
  mutate(d_mass_stem = d_weight_branch_stem ) %>%
  mutate(d_mass_branch = (d_weight_branch_leaf + d_weight_branch_stem))  %>%
  mutate(s_water_mass_brch = s_mass_branch - d_mass_branch) %>% 
  dplyr::select(!c(d_weight_branch_stem, d_weight_branch_leaf)) %>%
  dplyr::select(!starts_with('fresh')) %>%
  drop_na(GCUCode)


####### HV ####

HV <- HV %>%
  rename(under_bark_diameter_HV = under_bark_diameter) %>%
  rename(over_bark_diameter_HV = over_bark_diameter) %>%
  # leaf in cm2; 0.5 transforms to half the total surface area only for conifers
  mutate(LA.uncorr = leaf_area_sample * d_weight_total /(d_weight_sample)) %>%
  mutate(Leaf.area.HV = case_when(
    species == "Fagus sylvatica" | species == "Populus nigra" ~ LA.uncorr,
    species == "Pinus pinaster" | species == "Pinus sylvestris" ~ 0.5 * LA.uncorr)) %>%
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
  drop_na(GCUCode) %>% 
  select(!id)

####### TLP ####
TLP <- TLP %>%
  mutate(species = as.factor(species)) %>%
  mutate(GCUCode  = as.factor(GCUCode)) %>%
  mutate(TreeCode = as.factor(TreeCode)) %>%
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
  select(!c('_TYPE_', '_FREQ_', 'id', 'site', 'individual'))

####### SLA ####

SLA <- SLA %>%
  # leaf in cm2; 0.5 transforms to half the total surface area only for conifers
  mutate(LA.uncorr = sla_hv) %>%
  mutate(sla_hv = case_when(
    species == "Fagus sylvatica" | species == "Populus nigra" ~ LA.uncorr,
    species == "Pinus pinaster" | species == "Pinus sylvestris" ~ 0.5 * LA.uncorr)) %>%
  mutate(species  = as.factor(species)) %>%
  mutate(GCUCode  = as.factor(GCUCode)) %>%
  mutate(TreeCode = as.factor(TreeCode)) %>%
  mutate(country = as.factor(country)) %>%
  drop_na(GCUCode) %>%
  select(!c('id', 'LA.uncorr'))

####### PV ####

PV <- PV %>%
  mutate(id = as.factor(id)) %>%
  mutate(species = as.factor(species)) %>%
  mutate(GCUCode  = as.factor(GCUCode)) %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode))) %>%
  mutate(country = as.factor(country)) %>%
  mutate(SLA_from_PV = SLA) %>% # in m2/g
  mutate(LMA_from_PV = 1 / SLA) %>% # in g/m2
  mutate(Pi100 = (-1) * Pi100) %>%
  mutate(Pitlp = (-1) * Pitlp) %>%
  select(!c(id, DW, LA, SLA, LMA)) %>%
  rename(TLP_pv = tlp,
         P0_pv =Pi100,
         C_lf_pv = Cbulk,
         C_lf_pv_tlp = Cbulk_tlp,
         gmin_pv = gmin) %>% 
  drop_na(GCUCode)

####### Gmin ####

Gmin <- Gmin %>%
  mutate(SLA_from_Gmin  = SLA) %>%
  mutate(LMA_from_Gmin  = LMA) %>%
  select(!c(SLA, LMA)) %>%
  drop_na(GCUCode)  %>%
  mutate(TreeCode = as.factor(as.numeric(TreeCode))) %>%
  select(!c('id'))
####### Generate data_CAP_analysis ####

#merge all dataframes

data_CAP_analysis <- left_join (data_CAP_analysis, SLA, 
                                by=c('country', 'species', 'GCUCode', 'TreeCode')) 

data_CAP_analysis <- left_join(data_CAP_analysis, WD, 
                               by=c('country', "species", "GCUCode", "TreeCode"))

data_CAP_analysis <- left_join(data_CAP_analysis, HV, 
                               by=c('country', "species", "GCUCode", "TreeCode"))

data_CAP_analysis <- left_join(data_CAP_analysis, CAV, 
                               by=c('country', "species", "GCUCode", "TreeCode"))

data_CAP_analysis <- left_join(data_CAP_analysis, TLP, 
                               by=c('country', "species", "GCUCode", "TreeCode"))

data_CAP_analysis <- left_join(data_CAP_analysis, PV, 
                               by=c('country', "species", "GCUCode", "TreeCode"))


# Delete variables not used 
data_CAP_analysis<- data_CAP_analysis %>%
  select(-one_of('dwleaf_echsla', 'la_leaf_echsla', 'lma_hv',
                 'measure_num', 'branch_num', 'water_pot'))

data_CAP_analysis<- data_CAP_analysis%>%
  select(-one_of ('temp', 'rh', 'des_time', 'eq_time'))

data_CAP_analysis<- data_CAP_analysis%>%
  select(-one_of( 'cum.desicc.time', 'CumTime' , 'wat_release_bark',  
                  'wat_release_wood', 'wat_release_leaves'))

data_CAP_analysis<- data_CAP_analysis%>%
  select(-one_of('pct_bark_stem_drymass',
                 'pct_bark_stem_freshmass' , 'pct_bark_stem_saturmass', 'pct_release_bark'))

data_CAP_analysis<- data_CAP_analysis%>%
  select(-one_of('pct_release_wood','pct_release_leaves', 'pct_leaf_stem_saturmass',
                 'length','over_bark_diameter_WD' , 'under_bark_diameter_WD'))

data_CAP_analysis<- data_CAP_analysis%>%
  select(-one_of('eff_length','wood_csa', 'bark_csa', 
                 'notes_WD', 'Diameter.over.bark_WD', 'Diameter.under.bark_WD'))

data_CAP_analysis<- data_CAP_analysis%>%
  select(-one_of('notes.x', 'notes.y'))

######### Generate leaf area corrected ##### 
data_CAP_analysis <- data_CAP_analysis%>%
group_by(species, GCUCode, TreeCode)%>%
mutate(Leaf.area.CAP = sla_hv * dry_mass_leaves)
# mutate(n.lvs = length(WP)) %>%
#mutate(onelfWP.wgt =  d_weight_leaf_wp / n.lvs) %>%
#mutate(Leaf.area_corr =  Leaf.area.CAP - seq(n.lvs) * sla_hv * onelfWP.wgt)


######### Calculate new variables and create FINAL ##### 
#calculate percentage of dry mass 

# choose whether or not to filter only WP values that are above Pentry

# derivative of Pammenter's sigmoid evaluated at P12 (from Mathematica)
# equation given by Regis Burlett in 2022 AFS is wrong; use Delzon et al 2010 PCE
# it is also formulated w/ slope>0 and inverted terms (should be (P50-P12) and slope < 0)
# same problem occurs in Pammenter.

# dSigmoid <- function(df, slope, P50, P12) {

# (4 * exp(slope/25 * (P12 - P50)) * slope)/(1 + exp(slope/25 * (P12 - P50)))^2
#}


# formula in notebook. Slope is given as positive in y_intercept, but error cancels out in Pentry.
# data_CAP_analysis <- data_CAP_analysis %>% 
#   mutate(slope_P12 = dSigmoid(., slope, P50, P12)) %>% 
#   mutate(y_intecpt = 12 - P12  * slope_P12 ) %>% 
#   mutate(Pentry = (-1) * y_intecpt / slope) 

# _____________________________________________________________________________________
# choose whether to filter WP values that are > P12 or > Pentry (closer to P0)
# a good rational as to why to choose Pentry calculated in this way (slope at P12 projected on X, is given
# in Rosner et al 2019 Figure 2, PLC is much faster than % relative water loss)
data_CAP_analysis <- data_CAP_analysis %>%
 filter( WP > P12) 
# _____________________________________________________________________________________
# _____________________________________________________________________________________
# estimates water potential at P99 for total capacitance

dSigmoid_99 <- function(df, slope, P50) {
  P50 - 25 / slope * log(99)
}

data_CAP_analysis <- data_CAP_analysis %>%
  mutate(WP_99 = dSigmoid_99(., slope, P50))
# _____________________________________________________________________________________

data_CAP_analysis<- data_CAP_analysis %>%
  group_by(species, GCUCode, TreeCode )%>%
  mutate(pct_d_mass_wood   = (d_mass_wood  /(d_mass_leaves + d_mass_wood + d_mass_bark)) * 100) %>%
  mutate(pct_d_mass_bark   = (d_mass_bark  /(d_mass_leaves + d_mass_wood + d_mass_bark)) * 100) %>%
  mutate(pct_d_mass_leaves = (d_mass_leaves/(d_mass_leaves + d_mass_wood + d_mass_bark)) * 100) 

# estimated values
{
  # Calculate EXTENSIVE capacitance:
  #Calculate estimated separate components capacitance
  data_CAP_analysis<- data_CAP_analysis %>%
    group_by(species, GCUCode, TreeCode) %>%
    mutate(Cap_wood   = (s_sgmnt_wood - f_sgmnt_wood) / (WP_satur- WP_fresh) ) %>%
    mutate(Cap_bark   = (s_sgmnt_bark - f_sgmnt_bark) / (WP_satur- WP_fresh) ) %>%
    mutate(Cap_leaves = (s_sgmnt_leaf - f_sgmnt_leaf) / (WP_satur- WP_fresh) ) %>%
    # Scale up all the per-segment capacitance estimates from segment to branch mass
    mutate(Cap_estim_wood_scld  = Cap_wood   * (d_mass_wood   / d_sgmnt_wood) ) %>%
    mutate(Cap_estim_bark_scld  = Cap_bark   * (d_mass_bark   / d_sgmnt_bark) ) %>%
    mutate(Cap_estim_leaves_scld= Cap_leaves * (d_mass_leaves / d_sgmnt_leaf) ) %>%
    #Aggregate all the per unit mass capacitance estimates. Calculate predicted whole branch capacitance
    mutate(Cap_estim_whole_branch = Cap_estim_leaves_scld + Cap_estim_bark_scld + Cap_estim_wood_scld )
  
  
  # Calculate INTENSIVE capacitance Dry mass basis:
  #Calculate observed separate components capacitance
  data_CAP_analysis<- data_CAP_analysis %>%
    group_by(species, GCUCode, TreeCode) %>%
    mutate(Cap_mass_wood = ( (s_sgmnt_wood - f_sgmnt_wood) / (WP_satur- WP_fresh) ) / d_sgmnt_wood ) %>%
    mutate(Cap_mass_bark = ( (s_sgmnt_bark - f_sgmnt_bark) / (WP_satur- WP_fresh) ) / d_sgmnt_bark ) %>%
    mutate(Cap_mass_leaves = ( (s_sgmnt_leaf - f_sgmnt_leaf) / (WP_satur- WP_fresh) ) / d_sgmnt_leaf ) %>%
    #Aggregate all the per unit mass capacitance estimates. Calculate predicted whole branch capacitance
    mutate(Cap_estim_whole_branch_dry_mass= (Cap_mass_wood  * pct_d_mass_wood +
                                               Cap_mass_bark  * pct_d_mass_bark + 
                                               Cap_mass_leaves* pct_d_mass_leaves )/100)
  
  
  #calculate INTENSIVE capacitance RWC method basis
  #Calculate estimated separate components capacitance
  data_CAP_analysis<- data_CAP_analysis %>%
    group_by(species, GCUCode, TreeCode) %>%
    mutate(Cap_estim_RWC_wood =   (s_sgmnt_wood - f_sgmnt_wood) /( (WP_satur- WP_fresh) * (s_sgmnt_wood - d_sgmnt_wood)) ) %>%
    mutate(Cap_estim_RWC_bark =   (s_sgmnt_bark - f_sgmnt_bark) /( (WP_satur- WP_fresh) * (s_sgmnt_bark - d_sgmnt_bark)) ) %>%
    mutate(Cap_estim_RWC_leaves = (s_sgmnt_leaf-f_sgmnt_leaf)   /( (WP_satur- WP_fresh) * (s_sgmnt_leaf - d_sgmnt_leaf)) ) %>%
    #Aggregate all the per unit RWC capacitance estimates. Calculate predicted whole branch capacitance
    mutate( Cap_estim_whole_branch_RWC = (Cap_estim_RWC_wood   * pct_d_mass_wood +
                                            Cap_estim_RWC_bark   * pct_d_mass_bark + 
                                            Cap_estim_RWC_leaves * pct_d_mass_leaves
    ) / 100)
  
  }


# observed values
{
  
  #Calculate observed whole branch capacitance.Determine the slope between water loss vs Water Potential 
  data_slope <- data_CAP_analysis %>%
    group_by(species, GCUCode, TreeCode) %>%
    drop_na(GCUCode, WP, water.loss) %>% 
    do(as.data.frame(rbind(summary(lm(water.loss ~ WP, data=.))$coefficients[-1,]))) %>%
    select(!c('t value', 'Pr(>|t|)', 'Std. Error'))  %>%
    rename(Cap_obs_extens = 'Estimate') %>% # Determine the Slope water loss vs WP
    mutate(Cap_obs_extens = (-1) * Cap_obs_extens)
  
  data_r_squared <- data_CAP_analysis %>%
    group_by(species, GCUCode, TreeCode) %>%
    drop_na(GCUCode, WP, water.loss) %>% 
    do(as.data.frame(rbind(summary(lm(water.loss ~ WP, data=.))$r.squared))) %>%
    rename(R2 = 'V1') # Determine the Slope water loss vs WP
  
  data_CAP_analysis <-  full_join(data_CAP_analysis, data_slope)
  
  data_CAP_analysis <-  full_join(data_CAP_analysis, data_r_squared)
 
   data_CAP_analysis <- data_CAP_analysis %>%
    filter(R2 > 0.25)#Excluding the few cases were R2 is very very low
  
  
  data_CAP_analysis<- data_CAP_analysis %>% #Calculate observed whole branch capacitance/dry mass
    group_by(species, GCUCode, TreeCode) %>%
    mutate(Cap_obs_intens_dry_mass = Cap_obs_extens / d_mass_branch)
  
  data_CAP_analysis<- data_CAP_analysis %>% #Calculate observed whole branch capacitance/RWC
    group_by(species, GCUCode, TreeCode) %>%
    mutate(Cap_obs_intens_RWC = Cap_obs_extens / (s_mass_branch - d_mass_branch) ) 

 data_CAP_analysis<- data_CAP_analysis %>% #Calculate observed whole branch capacitance/leaf area
    group_by(species, GCUCode, TreeCode) %>%
    mutate(Cap_obs_intens_leaf_area = Cap_obs_extens / Leaf.area.HV )
  }


data_CAP_analysis<- data_CAP_analysis %>%
  group_by(species, GCUCode, TreeCode )%>%
  mutate(s_mass_wood_estim =   (s_sgmnt_wood/ d_sgmnt_wood) * d_mass_wood) %>%
  mutate(s_mass_bark_estim =   (s_sgmnt_bark/ d_sgmnt_bark) * d_mass_bark) %>%
  mutate(s_mass_leaves_estim = (s_sgmnt_leaf/ d_sgmnt_leaf) * d_mass_leaves) %>%
  mutate(s_whole_branch_estim = s_mass_wood_estim + s_mass_bark_estim + s_mass_leaves_estim )


# transforms leaf capacitance from per unit area to per unit mass
data_CAP_analysis <- data_CAP_analysis %>% 
  mutate(C_lf_mass     = C_lf_pv * SLA_from_HV, 
         C_lf_mass_tlp = C_lf_pv_tlp * SLA_from_HV)

data_CAP_analysis <- data_CAP_analysis %>% 
  mutate(C_lf_mass     = C_lf_pv * SLA_from_HV, 
         C_lf_mass_tlp = C_lf_pv_tlp * SLA_from_HV)
final <- data_CAP_analysis %>%
  group_by(country, species, GCUCode, TreeCode) %>%
  select(!water.loss) %>%#delete water loss because is the mean of the measured water loss in each point of the capacitance curve
  summarise(across(where(is.numeric),
                   meanNA, .names = '{col}'))
#calculate capacity as the maximum quantity of water as first weight- last weight measured
pippo <- data_CAP_analysis %>% #
  group_by(country, species, GCUCode, TreeCode) %>%
  summarise(Capacity = maxNA(water.loss)) 
final <- full_join(final, pippo)

#Calculate total capacity at full branch dehydration as the maximum quantity of water in the branch
data_CAP_analysis<-  data_CAP_analysis %>%
  group_by(country, species, GCUCode, TreeCode) %>%
  mutate( water.loss.total= (first(weight)- d_mass_branch))#calculate water loss at full branch dehydration

pippo <- data_CAP_analysis %>% #
  group_by(country, species, GCUCode, TreeCode) %>% 
summarise(Capacity_total = maxNA(water.loss.total))#Calculate total capacity at full branch dehydration
final <- full_join(final, pippo)
final<- final %>%#to check dry masses influenced in these intensive properties
  group_by(country, species, GCUCode, TreeCode) %>%
  mutate(Capacity_total_LA=Capacity_total/Leaf.area.HV,
         Capacity_LA=Capacity/Leaf.area.HV )
# Calculate Extensive capacitance at full branch dehydration as Ctotal/P99 
final<- final %>%#to check dry masses influenced in these intensive properties
  group_by(country, species, GCUCode, TreeCode) %>%
  mutate(Cap_extens_total= - Capacity_total/WP_99)

# Calculate Intensive capacitances at full branch dehydration as Cetotal//drymass_RWC_or_LA
final<- final %>%#to check dry masses influenced in these intensive properties
  group_by(country, species, GCUCode, TreeCode) %>%
  mutate(Cap_intens_total_DM= Cap_extens_total/d_mass_branch,
         Cap_intens_total_RWC= Cap_extens_total/(s_mass_branch - d_mass_branch),
         Cap_intens_total_LA= Cap_extens_total/ Leaf.area.CAP)


# first two GCU with slightly different protocol
# final <- final %>% filter(!c(GCUCode=='ESP00072' |GCUCode=='ESP00073'))

#generate Data1 to do linear mixmodels
Data1<-final%>%
  drop_na(Cap_intens_total_LA, Cap_intens_total_RWC, Cap_intens_total_DM,Cap_extens_total,Capacity, Capacity_total, Cap_obs_extens,Cap_obs_intens_dry_mass,Cap_obs_intens_RWC,d_mass_bark,d_mass_wood,d_mass_leaves,d_mass_branch,
          pct_d_mass_wood,pct_d_mass_bark,pct_d_mass_leaves,P50,TLP,wood_density,R2, Cap_obs_intens_leaf_area, Capacity_total_LA, Capacity_LA)

##### PLOTS OF SEGMENTS VERSUS ANA'S DATA ####
final %>% #Plot to see the slope
  ggplot(aes(x=Cap_obs_extens, 
             y=Cap_estim_leaves_scld))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1)  +
  stat_regline_equation(label.y = 80, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 60, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_obs_extens, 
             y=Cap_estim_bark_scld))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 80, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 60, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_obs_extens, 
             y=Cap_estim_wood_scld))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 80, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 60, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_obs_extens, 
             y=Cap_estim_whole_branch))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 80, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 60, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_obs_intens_dry_mass, 
             y=Cap_estim_whole_branch_dry_mass))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 0.8, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 0.6, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_estim_wood_scld, 
             y=Cap_mass_wood))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 0.8, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 0.6, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_estim_bark_scld, 
             y=Cap_mass_bark))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 0.8, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 0.6, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_estim_leaves_scld, 
             y=Cap_mass_leaves))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 0.8, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 0.6, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_obs_intens_dry_mass, 
             y=Cap_estim_whole_branch_RWC))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 0.8, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 0.6, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))






#Calculate capacitance volume method basis
#mutate(Volume_bark_cap = d_mass_bark/bark_density)%>%
#mutate(Volume_wood_cap = d_mass_wood/wood_density)%>%
# mutate(Cap.method.Vol_wood = (s_mass_wood - f_mass_wood)/((WP_satur- WP_fresh) * Volume_wood_cap))%>%
#mutate(Cap.method.Vol_bark = (s_mass_bark - f_mass_bark)/((WP_satur- WP_fresh) * Volume_bark_cap))%>%
#Calculate leaf capacitance area method basis
# mutate(Cap_leaves = (s_mass_leaves - f_mass_leaves)/((WP_satur- WP_fresh) * Leaf.area_corr))


########Export data #####

setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
write.csv(final, file='final.csv')

########Boxplots capacitance components, and estimated and observed #####
#Boxplot capacitance by species level

# Separate components (wood, bark and leaves)

{p1<-ggplot(data_CAP_analysis, aes(species,Cap_mass_wood)) + geom_boxplot() +labs(title = "Wood Capacitance Dry mass basis by species") +
  xlab('Species') +
  ylab('Wood Capacitance Dry basis (1/MPA)') 
p2<-ggplot(data_CAP_analysis, aes(species, Cap_RWC_wood)) + geom_boxplot() +labs(title = "Wood Capacitance RWC method by species") +
  xlab('Species') +
  ylab('Wood Capacitance RWC/ΔΨ (1/MPA)')
p3<-ggplot(data_CAP_analysis, aes(species,Cap_mass_bark)) + geom_boxplot() +labs(title = "Bark Capacitance  Dry mass basis by species") +
  xlab('Species') +
  ylab('Bark Capacitance Dry basis (1/MPA)')
p4<-ggplot(data_CAP_analysis, aes(species,Cap_RWC_bark)) + geom_boxplot() +labs(title = "Bark Capacitance RWC method by species") +
  xlab('Species') +
  ylab('Bark Capacitance RWC/ΔΨ (1/MPA)')

p5<-ggplot(data_CAP_analysis, aes(species,Cap_mass_leaves)) + geom_boxplot() +labs(title = "leaf Capacitance Dry mass by species") +
  #xlab('Species') +
  ylab('Leaf Capacitance Dry basis (1/MPA)')
p6<-ggplot(data_CAP_analysis, aes(species,Cap_RWC_leaves)) + geom_boxplot() +labs(title = "leaf Capacitance RWC method by species") +
  #xlab('Species') +
  ylab('Leaf Capacitance RWC/ΔΨ (1/MPA)')

g<- grid.arrange(p1, p2, p3, p4, p5, p6)

setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
ggsave("Capacitance separate components by species.pdf", g)
}
#Capacitance whole branch all species estimated and observed
{p1<-ggplot(data_CAP_analysis, aes(species, Cap_estim_whole_branch_dry_mass)) + geom_boxplot() +labs(title = "Whole branch Capacitance estimated Dry mass basis by species") +
    xlab('Species') +
    ylab('Whole branch Capacitance (1/MPA)') 
  p2<-ggplot(data_CAP_analysis, aes(species, Cap_estim_whole_branch_RWC)) + geom_boxplot() +labs(title = "Whole branch Capacitance estimated RWC method by species") +
    xlab('Species') +
    ylab('Whole branch Capacitance  RWC/ΔΨ (1/MPA)') 
  p3<-ggplot(data_CAP_analysis, aes(species, Cap_observ_whole_branch)) + geom_boxplot() +labs(title = "Whole branch Capacitance observed slope(cum. loss mass vs WP)/dry mass by species") +
    xlab('Species') +
    ylab('Whole branch Capacitance(1/MPA)') 
  
  
  g<- grid.arrange(p1, p2, p3)
  
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Capacitance whole branch by species.pdf", g)
}

#Boxplot capacitance by GCUcode level

# Fagus sylvatica
# Separate components (wood, bark and leaves) 
{
  p1<-data_CAP_analysis%>% 
    
    filter(species=='Fagus sylvatica')%>%
    ggplot(., aes(GCUCode, Cap_mass_wood)) + geom_boxplot() +labs(title = "Wood Capacitance F. sylvatica Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  
  p2<-data_CAP_analysis%>%
    filter(species=='Fagus sylvatica')%>%
    ggplot(., aes(GCUCode, Cap_RWC_wood)) + geom_boxplot() +labs(title = "Wood Capacitance F. sylvatica RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  p3<-data_CAP_analysis%>% 
    
    filter(species=='Fagus sylvatica')%>%
    ggplot(., aes(GCUCode, Cap_mass_bark)) + geom_boxplot() +labs(title = "Bark Capacitance F. sylvatica Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  
  p4<-data_CAP_analysis%>%
    filter(species=='Fagus sylvatica')%>%
    ggplot(., aes(GCUCode, Cap_RWC_bark)) + geom_boxplot() +labs(title = "Bark Capacitance F. sylvatica RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  p5<-data_CAP_analysis%>%
    filter(species=='Fagus sylvatica')%>%
    ggplot(., aes(GCUCode, Cap_mass_leaves)) + geom_boxplot() +labs(title = "Leaf Capacitance  F. sylvatica Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  p6<-data_CAP_analysis%>%
    filter(species=='Fagus sylvatica')%>%
    ggplot(., aes(GCUCode, Cap_RWC_leaves)) + geom_boxplot() +labs(title = "Leaf Capacitance  F. sylvatica RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  g<- grid.arrange(p1, p2, p3, p4, p5, p6)
  ggsave("Capacitance separate components F. sylvatica.pdf", g)
}

#Fagus sylvatica Capacitance whole branch estimated and observed
{ p1<-data_CAP_analysis%>% 
    filter(species=='Fagus sylvatica')%>%
    ggplot(., aes(GCUCode, Cap_estim_whole_branch_dry_mass)) + geom_boxplot() +labs(title = " Whole branch Capacitance estimated F. sylvatica Dry mass basis ") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance (1/MPA)')
  
  p2<-data_CAP_analysis%>% 
    filter(species=='Fagus sylvatica')%>%
    ggplot(., aes(GCUCode, Cap_estim_whole_branch_RWC)) + geom_boxplot() +labs(title = "Whole branch Capacitance estimated F. sylvatica RWC method") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance RWC/ΔΨ (1/MPA)')  
  p3<-data_CAP_analysis%>% 
    filter(species=='Fagus sylvatica')%>%
    ggplot(., aes(GCUCode, Cap_observ_whole_branch)) + geom_boxplot() +labs(title = " Whole branch Capacitance observed slope(cum. loss mass vs WP)/dry mass  F. sylvatica ") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance (1/MPA)')
  
  
  g<- grid.arrange(p1, p2, p3)
  
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Capacitance whole branch F. sylvatica.pdf", g)
}

#Boxplot capacitance by GCUcode level
# Pinus sylvestris
# Separate components (wood, bark and leaves) 
{p1<-data_CAP_analysis%>% 
    
    filter(species=='Pinus sylvestris')%>%
    ggplot(., aes(GCUCode, Cap_mass_wood)) + geom_boxplot() +labs(title = "Wood Capacitance P. sylvestris Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  
  p2<-data_CAP_analysis%>%
    filter(species=='Pinus sylvestris')%>%
    ggplot(., aes(GCUCode, Cap_RWC_wood)) + geom_boxplot() +labs(title = "Wood Capacitance P. sylvestris RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  p3<-data_CAP_analysis%>% 
    
    filter(species=='Pinus sylvestris')%>%
    ggplot(., aes(GCUCode, Cap_mass_bark)) + geom_boxplot() +labs(title = "Bark Capacitance P. sylvestris Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  
  p4<-data_CAP_analysis%>%
    filter(species=='Pinus sylvestris')%>%
    ggplot(., aes(GCUCode, Cap_RWC_bark)) + geom_boxplot() +labs(title = "Bark Capacitance P. sylvestris RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  p5<-data_CAP_analysis%>%
    filter(species=='Pinus sylvestris')%>%
    ggplot(., aes(GCUCode, Cap_mass_leaves)) + geom_boxplot() +labs(title = "Leaf Capacitance  P. sylvestris Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  p6<-data_CAP_analysis%>%
    filter(species=='Pinus sylvestris')%>%
    ggplot(., aes(GCUCode, Cap_RWC_leaves)) + geom_boxplot() +labs(title = "Leaf Capacitance  P. sylvestris RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  g<- grid.arrange(p1, p2, p3, p4, p5, p6)
  ggsave("Capacitance separate components P. sylvestris .pdf", g)
  
}
#Pinus sylvestris Capacitance whole branch
{p1<-data_CAP_analysis%>% 
    filter(species=='Pinus sylvestris')%>%
    ggplot(., aes(GCUCode, Cap_estim_whole_branch_dry_mass)) + geom_boxplot() +labs(title = " Whole branch Capacitance estimated P. sylvestris Dry mass basis ") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance (1/MPA)')
  
  p2<-data_CAP_analysis%>% 
    filter(species=='Pinus sylvestris')%>%
    ggplot(., aes(GCUCode, Cap_estim_whole_branch_RWC)) + geom_boxplot() +labs(title = "Whole branch Capacitance estimated P. sylvestris RWC method") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance RWC/ΔΨ (1/MPA)')  
  p3<-data_CAP_analysis%>% 
    filter(species=='Pinus sylvestris')%>%
    ggplot(., aes(GCUCode, Cap_observ_whole_branch)) + geom_boxplot() +labs(title = "Whole branch Capacitance observed slope(cum. loss mass vs WP)/dry mass P. sylvestris") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance (1/MPA)')
  
  g<- grid.arrange(p1, p2, p3)
  
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Capacitance whole branch P.sylvestris .pdf", g)
}


# Pinus pinaster
#  boxplots capacitance Separate components (wood, bark and leaves) 
{
  p1<-data_CAP_analysis%>% 
    
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(GCUCode, Cap_mass_wood)) + geom_boxplot() +labs(title = "Wood Capacitance P. pinaster Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  
  p2<-data_CAP_analysis%>%
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(GCUCode, Cap_RWC_wood)) + geom_boxplot() +labs(title = "Wood Capacitance P. pinaster RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  p3<-data_CAP_analysis%>% 
    
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(GCUCode, Cap_mass_bark)) + geom_boxplot() +labs(title = "Bark Capacitance P. pinaster Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  
  p4<-data_CAP_analysis%>%
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(GCUCode, Cap_RWC_bark)) + geom_boxplot() +labs(title = "Bark Capacitance P. pinaster RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  p5<-data_CAP_analysis%>%
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(GCUCode, Cap_mass_leaves)) + geom_boxplot() +labs(title = "Leaf Capacitance  P. pinaster Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  p6<-data_CAP_analysis%>%
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(GCUCode, Cap_RWC_leaves)) + geom_boxplot() +labs(title = "Leaf Capacitance  P. pinaster RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  g<- grid.arrange(p1, p2, p3, p4, p5, p6)
  ggsave("Capacitance P. pinaster separate components.pdf", g)
  
  
  
}
#Pinus pinaster Capacitance whole branch estimated and observed
{
  p1<-data_CAP_analysis%>% 
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(GCUCode, Cap_estim_whole_branch_dry_mass)) + geom_boxplot() +labs(title = " Whole branch Capacitance estimated P. pinaster Dry mass basis ") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance Dry basis (1/MPA)')
  
  p2<-data_CAP_analysis%>% 
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(GCUCode, Cap_estim_whole_branch_RWC)) + geom_boxplot() +labs(title = "Whole branch Capacitance estimated P. pinaster RWC method") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance RWC method RWC/ΔΨ (1/MPA)') 
  p3<-data_CAP_analysis%>% 
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(GCUCode, Cap_observ_whole_branch)) + geom_boxplot() +labs(title = " Whole branch Capacitance observed slope(cum. loss mass vs WP)/dry mass P. pinaster") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance (1/MPA)')
  
  g<- grid.arrange(p1, p2, p3)
  
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Capacitance whole branch P. pinaster.pdf", g)
}
# Populus nigra
{
  p1<-data_CAP_analysis%>% 
    
    filter(species=='Populus nigra')%>%
    ggplot(., aes(GCUCode, Cap_mass_wood)) + geom_boxplot() +labs(title = "Wood Capacitance P. nigra Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  
  p2<-data_CAP_analysis%>%
    filter(species=='Populus nigra')%>%
    ggplot(., aes(GCUCode, Cap_RWC_wood)) + geom_boxplot() +labs(title = "Wood Capacitance  P. nigra RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  p3<-data_CAP_analysis%>% 
    
    filter(species=='Populus nigra')%>%
    ggplot(., aes(GCUCode, Cap_mass_bark)) + geom_boxplot() +labs(title = "Bark Capacitance P. nigra Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  
  p4<-data_CAP_analysis%>%
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(GCUCode, Cap_RWC_bark)) + geom_boxplot() +labs(title = "Bark Capacitance P. nigra RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  p5<-data_CAP_analysis%>%
    filter(species=='Populus nigra')%>%
    ggplot(., aes(GCUCode, Cap_mass_leaves)) + geom_boxplot() +labs(title = "Leaf Capacitance  P. nigra Drymass basis method") +
    xlab('GCUCode') +
    ylab('Capacitance (1/MPA)')
  p6<-data_CAP_analysis%>%
    filter(species=='Populus nigra')%>%
    ggplot(., aes(GCUCode, Cap_RWC_leaves)) + geom_boxplot() +labs(title = "Leaf Capacitance  P. nigra RWC method") +
    xlab('GCUCode') +
    ylab('Capacitance RWC/ΔΨ (1/MPA)')
  g<- grid.arrange(p1, p2, p3, p4, p5, p6)
  ggsave("Capacitance P. nigra separate components.pdf", g)
  
  
  
  
}
#Capacitance whole branch estimated and observed
{
  p1<-data_CAP_analysis%>% 
    filter(species=='Populus nigra')%>%
    ggplot(., aes(GCUCode, Cap_estim_whole_branch_dry_mass)) + geom_boxplot() +labs(title = " Whole branch Capacitance estimated P. nigra Dry mass basis ") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance (1/MPA)')
  
  p2<-data_CAP_analysis%>% 
    filter(species=='Populus nigra')%>%
    ggplot(., aes(GCUCode, Cap_estim_whole_branch_RWC)) + geom_boxplot() +labs(title = "Whole branch Capacitance estimated P. nigra RWC method") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance RWC/ΔΨ (1/MPA)') 
  p3<-data_CAP_analysis%>% 
    filter(species=='Populus nigra')%>%
    ggplot(., aes(GCUCode, Cap_observ_whole_branch)) + geom_boxplot() +labs(title = "Whole branch Capacitance observed slope(cum. loss mass vs WP)/dry mass P. nigra ") +
    xlab('GCUCode') +
    ylab('Whole branch Capacitance (1/MPA)')
  
  g<- grid.arrange(p1, p2, p3)
  
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Capacitance whole branch P. nigra.pdf", g)
}
# generate Data1 to use in Lmer to test hypothesis of capacitance. Delete NA in some variables.
Data1<- final%>%
  drop_na(water.loss, Cap_obs_extens, Cap_obs_intens_dry_mass, Cap_obs_intens_RWC, d_mass_branch, P50,TLP, d_mass_wood, wood_density, d_mass_leaves,d_mass_bark,pct_d_mass_bark,pct_d_mass_wood,pct_d_mass_leaves)

########Linear model regressions to test differences between capacitance observed vs predicted#####
#All species. Linear regression 
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch, final)
summary(p)

#Fagus sylvatica. Linear regression 
p<- lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch, data= final,
       subset= species == 'Fagus sylvatica')
summary(p)

#Pinus sylvestris. Linear regression 
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch, final,
     subset= species == 'Pinus sylvestris')
summary(p)


#Pinus pinaster. Linear regression  
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch, final,
      subset= species == 'Pinus pinaster')
summary(p)


#Populus nigra. Linear regression 
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch, final,
      subset= species == 'Populus nigra')
summary(p)


######## Geom point. Capacitance whole branch observed vs estimated #####
library(ggpubr)
#Capacitance Not normalized. Whole branch observed vs Whole branch estimated. 
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch, 
                              y=Cap_estim_whole_branch,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Capacitance observed vs estimated. All species ") +
    xlab('Capacitance observed (g/MPA)') +
    ylab(' Capacitance estimated (g/MPA)') +
    stat_regline_equation(label.y = 80, aes(x=Cap_observ_whole_branch, 
                                             y=Cap_estim_whole_branch,
                                             label = ..rr.label..)) +
    stat_regline_equation(label.y = 100, aes(x=Cap_observ_whole_branch, 
                                             y=Cap_estim_whole_branch,
                                             label = ..eq.label..)) 

#Fagus sylvatica
p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch)) + 
  geom_point() + labs(title = "Capacitance observed vs estimated  F. sylvatica") +
  geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance observed (g/MPA)') +
    ylab(' Capacitance estimated (g/MPA)') +
  stat_regline_equation(label.y = 15, aes(x=Cap_observ_whole_branch, 
                                          y=Cap_estim_whole_branch,
                                          label = ..rr.label..)) +
  stat_regline_equation(label.y = 20, aes(x=Cap_observ_whole_branch, 
                                           y=Cap_estim_whole_branch,
                                           label = ..eq.label..))
 
  
#Pinus sylvestris
 p3<-final%>%
      filter(species=='Pinus sylvestris')%>% 
      ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch)) + geom_point()+
  geom_abline(slope=1, intercept= 0) +
  labs(title = "Capacitance observed vs estimated P. sylvestris") +
      xlab('Capacitance observed (g/MPA)') +
      ylab(' Capacitance estimated (g/MPA)') +
   stat_regline_equation(label.y = 80, aes(x=Cap_observ_whole_branch, 
                                           y=Cap_estim_whole_branch,
                                           label = ..rr.label..)) +
   stat_regline_equation(label.y = 100, aes(x=Cap_observ_whole_branch, 
                                            y=Cap_estim_whole_branch,
                                            label = ..eq.label..))
    
   
# Pinus pinaster
 p4<-final%>%
  filter(species=='Pinus pinaster')%>% 
  ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch)) + geom_point()+  
  geom_abline(slope=1, intercept= 0) +
 labs(title = "Capacitance observed vs estimated P. pinaster") +
  xlab('Capacitance observed (g/MPA)') +
  ylab(' Capacitance estimated (g/MPA)') +
   stat_regline_equation(label.y = 30, aes(x=Cap_observ_whole_branch, 
                                           y=Cap_estim_whole_branch,
                                           label = ..rr.label..)) +
   stat_regline_equation(label.y = 40, aes(x=Cap_observ_whole_branch, 
                                            y=Cap_estim_whole_branch,
                                            label = ..eq.label..))

#  Populus nigra
p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch)) + geom_point() + 
  geom_abline(slope=1, intercept= 0) +
  labs(title = "Capacitance observed vs estimated P.  nigra") +
    xlab('Capacitance observed (g/MPA)') +
    ylab(' Capacitance estimated (g/MPA)') +
  stat_regline_equation(label.y = 7.5, aes(x=Cap_observ_whole_branch, 
                                          y=Cap_estim_whole_branch,
                                          label = ..rr.label..)) +
  stat_regline_equation(label.y = 9, aes(x=Cap_observ_whole_branch, 
                                           y=Cap_estim_whole_branch,
                                           label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs estim_Not normalized .pdf", g)
}


#Capacitance Not normalized. Whole branch observed vs CAP leaves/ d_weight_leaf_up * dry_mass_leaves estimated
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch, 
                              y=CAP_Components_leaves,
                              color=species,
                              shape = species),
                          size=4)  + 
    geom_abline(slope=1, intercept= 0) + 
    labs(title = "Capacitance whole branch observed vs leaves estimated. All species ") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance leaves estimated (g/MPA)') +
    stat_regline_equation(label.y = 15, aes(x=Cap_observ_whole_branch, 
                                              y=CAP_Components_leaves,
                                              label = ..rr.label..)) +
    stat_regline_equation(label.y = 20, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_leaves,
                                             label = ..eq.label..)) 

  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_leaves)) +  geom_point()  + 
  labs(title = "Capacitance whole branch observed vs leaves estimated  F. sylvatica") +
    #geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance leaves estimated (g/MPA)') +
    stat_regline_equation(label.y = 9, aes(x=Cap_observ_whole_branch, 
                                              y=CAP_Components_leaves,
                                              label = ..rr.label..)) +
    stat_regline_equation(label.y = 12, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_leaves,
                                             label = ..eq.label..))
  

  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_leaves)) + geom_point()+
    #geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance whole branch observed vs leaves estimated P. sylvestris") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance leaves estimated (g/MPA)') +
    stat_regline_equation(label.y = 15, aes(x=Cap_observ_whole_branch, 
                                              y=CAP_Components_leaves,
                                              label = ..rr.label..)) +
    stat_regline_equation(label.y = 20, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_leaves,
                                             label = ..eq.label..))
  
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_leaves)) + geom_point()+  
    #geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance whole branch observed vs leaves estimated P. pinaster") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance leaves estimated (g/MPA)') +
    stat_regline_equation(label.y = 15, aes(x=Cap_observ_whole_branch, 
                                              y=CAP_Components_leaves,
                                              label = ..rr.label..)) +
    stat_regline_equation(label.y = 20, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_leaves,
                                             label = ..eq.label..))
  
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_leaves)) +  geom_point() + 
    geom_abline(slope=1, intercept=0) +
    labs(title = "Capacitance whole branch observed vs leaves estimated P.  nigra") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance leaves estimated (g/MPA)') +
    stat_regline_equation(label.y = 2.5, aes(x=Cap_observ_whole_branch, 
                                              y=CAP_Components_leaves,
                                              label = ..rr.label..)) +
    stat_regline_equation(label.y = 3.5, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_leaves,
                                             label = ..eq.label..))

  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs leaves CAP_dweight_dmass_Not normalized .pdf", g)
}


#Capacitance Not normalized. Whole branch observed vs CAP bark / d_weight_bark * dry_mass_bark estimated
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch, 
                              y=CAP_Components_bark,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Capacitance whole branch observed vs bark estimated. All species ") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance bark estimated (g/MPA)') +
    stat_regline_equation(label.y = 35, aes(x=Cap_observ_whole_branch, 
                                              y=CAP_Components_bark,
                                              label = ..rr.label..)) +
    stat_regline_equation(label.y = 50, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_bark,
                                             label = ..eq.label..))
 
  
  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_bark)) + 
    geom_point() + labs(title = "Capacitance whole branch observed vs bark estimated  F. sylvatica") +
    geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance bark estimated (g/MPA)') +
    stat_regline_equation(label.y = 6.5, aes(x=Cap_observ_whole_branch, 
                                              y=CAP_Components_bark,
                                              label = ..rr.label..)) +
    stat_regline_equation(label.y = 7.5, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_bark,
                                             label = ..eq.label..))

  
  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_bark)) + geom_point()+
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitancewhole branch observed vs bark estimated P. sylvestris") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance bark estimated (g/MPA)') +
    stat_regline_equation(label.y = 50, aes(x=Cap_observ_whole_branch, 
                                              y=CAP_Components_bark,
                                              label = ..rr.label..)) +
    stat_regline_equation(label.y = 60, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_bark,
                                             label = ..eq.label..))
  
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_bark)) + geom_point()+  
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance whole branch observed vs bark estimated P. pinaster") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance bark estimated (g/MPA)') +
    stat_regline_equation(label.y = 10, aes(x=Cap_observ_whole_branch, 
                                              y=CAP_Components_bark,
                                              label = ..rr.label..)) +
    stat_regline_equation(label.y = 12, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_bark,
                                             label = ..eq.label..))
  plot(p4)
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_bark)) + geom_point() + 
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance whole branch observed vs bark estimated P.  nigra") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance bark estimated (g/MPA)') +
    stat_regline_equation(label.y = 3, aes(x=Cap_observ_whole_branch, 
                                              y=CAP_Components_bark,
                                              label = ..rr.label..)) +
    stat_regline_equation(label.y = 4, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_bark,
                                             label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs bark CAP_dweight_dmass_Not normalized .pdf", g)
}

#Capacitance Not normalized. Whole branch observed vs CAP wood / d_weight_wood * dry_mass_wood estimated

{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch, 
                              y=CAP_Components_wood,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Capacitance whole branch observed vs wood estimated. All species ") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance wood estimated (g/MPA)') +
    stat_regline_equation(label.y = 25, aes(x=Cap_observ_whole_branch, 
                                            y=CAP_Components_wood,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 30, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_wood,
                                             label = ..eq.label..)) 
  
  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_wood)) + 
    geom_point() + labs(title = "Capacitance whole branch observed vs wood estimated  F. sylvatica") +
    geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance wood estimated (g/MPA)') +
    stat_regline_equation(label.y = 7.5, aes(x=Cap_observ_whole_branch, 
                                            y=CAP_Components_wood,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 10, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_wood,
                                             label = ..eq.label..))
  
  
  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_wood)) + geom_point()+
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitancewhole branch observed vs wood estimated P. sylvestris") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance wood estimated (g/MPA)') +
    stat_regline_equation(label.y = 20, aes(x=Cap_observ_whole_branch, 
                                            y=CAP_Components_wood,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 25, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_wood,
                                             label = ..eq.label..))
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_wood)) + geom_point()+  
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance whole branch observed vs wood estimated P. pinaster") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance wood estimated (g/MPA)') +
    stat_regline_equation(label.y = 6, aes(x=Cap_observ_whole_branch, 
                                            y=CAP_Components_wood,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 7.5, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_wood,
                                             label = ..eq.label..))
  
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch, CAP_Components_wood)) + geom_point() + 
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance whole branch observed vs wood estimated P.  nigra") +
    xlab('Capacitance whole branch observed (g/MPA)') +
    ylab(' Capacitance wood estimated (g/MPA)') +
    stat_regline_equation(label.y = 2.3, aes(x=Cap_observ_whole_branch, 
                                            y=CAP_Components_wood,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 2.5, aes(x=Cap_observ_whole_branch, 
                                             y=CAP_Components_wood,
                                             label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs wood CAP_dweight_dmass_Not normalized .pdf", g)
}

#Capacitance Dry basis method. Whole branch observed vs Whole branch estimated. 
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch_dry_mass, 
                              y=Cap_estim_whole_branch_dry_mass,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Capacitance observ vs estim. Dry mass method. All species ") +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.57, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_estim_whole_branch_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.7, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_estim_whole_branch_dry_mass,
                                             label = ..eq.label..)) 
  
  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_estim_whole_branch_dry_mass)) + 
    geom_point() + labs(title = "Capacitance observ vs estim  F. sylvatica. Dry mass method") +
    geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.25, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_estim_whole_branch_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.3, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_estim_whole_branch_dry_mass,
                                             label = ..eq.label..))
  
  
  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_estim_whole_branch_dry_mass)) + geom_point()+
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance observ vs estim P. sylvestris. Dry mass method") +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.57, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_estim_whole_branch_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.7, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_estim_whole_branch_dry_mass,
                                             label = ..eq.label..))
  
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_estim_whole_branch_dry_mass)) + geom_point()+  
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance observ vs estim P. pinaster.Dry mass method") +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.25, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_estim_whole_branch_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.3, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_estim_whole_branch_dry_mass,
                                             label = ..eq.label..))
  
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_estim_whole_branch_dry_mass)) + geom_point() + 
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance observ vs estim.P.  nigra. Dry mass method") +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.35, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_estim_whole_branch_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.45, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_estim_whole_branch_dry_mass,
                                             label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs estim_Dry mass method .pdf", g)
}

#Capacitance Dry basis method. Whole branch observed vs Leaves estimated
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch_dry_mass, 
                              y=Cap_leaves_dry_mass,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Cap whole branch observ vs leaves estim.Dry basis method. All species ") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance leaves estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.57, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_leaves_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.7, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_leaves_dry_mass,
                                             label = ..eq.label..)) 
  
  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_leaves_dry_mass)) + 
    geom_point() + labs(title = "Cap whole branch observ vs leaves estimat  F. sylvatica. Dry basis method") +
    geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance leaves estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.35, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_leaves_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.41, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_leaves_dry_mass,
                                             label = ..eq.label..))
  

  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_leaves_dry_mass)) + geom_point()+
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs leaves estim P. sylvestris. Dry basis method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance leaves estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.4, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_leaves_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.5, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_leaves_dry_mass,
                                             label = ..eq.label..))
  
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_leaves_dry_mass)) + geom_point()+  
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs leaves estim P. pinaster. Dry basis method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance leaves estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.18, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_leaves_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.25, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_leaves_dry_mass,
                                             label = ..eq.label..))
  
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_leaves_dry_mass)) + geom_point() + 
   geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs leaves estim P.  nigra. Dry basis method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance leaves estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.3, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_leaves_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.4, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_leaves_dry_mass,
                                             label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs leaves estim_Dry basis method .pdf", g)
}

#Capacitance Dry basis method. Whole branch observed vs Bark estimated
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch_dry_mass, 
                              y=Cap_bark_dry_mass,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Capwhole branch observ vs bark estim.Dry basis method All species ") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance bark estimated (1/MPA)') +
    stat_regline_equation(label.y = 1.5, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_bark_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 2, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_bark_dry_mass,
                                             label = ..eq.label..)) 
  
  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_bark_dry_mass)) + 
    geom_point() + labs(title = "Cap whole branch observ vs bark estim  F. sylvatica. Dry basis method") +
    geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance bark estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.3, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_bark_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.4, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_bark_dry_mass,
                                             label = ..eq.label..))
  
  
  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_bark_dry_mass)) + geom_point()+
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observvs bark estim P. sylvestris. Dry basis method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance bark estimated (1/MPA)') +
    stat_regline_equation(label.y = 1.5, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_bark_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 2, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_bark_dry_mass,
                                             label = ..eq.label..))
  
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_bark_dry_mass)) + geom_point()+  
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs bark estim P. pinaster. Dry basis method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance bark estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.45, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_bark_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.5, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_bark_dry_mass,
                                             label = ..eq.label..))
  
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_bark_dry_mass)) + geom_point() + 
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs bark estim P.  nigra. Dry basis method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance bark estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.47, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_bark_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.6, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_bark_dry_mass,
                                             label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs bark estim_Dry basis method .pdf", g)
}
#Capacitance Dry basis method. Whole branch observed vs wood estimated
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch_dry_mass, 
                              y=Cap_wood_dry_mass,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Cap whole branch observ vs wood estim. Dry basis method. All species ") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance wood estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.57, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_wood_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.7, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_wood_dry_mass,
                                             label = ..eq.label..)) 
  
  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_wood_dry_mass)) + 
    geom_point() + labs(title = "Cap whole branch observ vs wood estim  F. sylvatica. Dry basis method") +
    geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance wood estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.25, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_wood_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.3, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_wood_dry_mass,
                                             label = ..eq.label..))
  
  
  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_wood_dry_mass)) + geom_point()+
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs wood estim P. sylvestris. Dry basis method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance wood estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.57, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_wood_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.7, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_wood_dry_mass,
                                             label = ..eq.label..))
  
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_wood_dry_mass)) + geom_point()+  
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs wood estim P. pinaster. Dry basis method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance wood estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.25, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_wood_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.3, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_wood_dry_mass,
                                             label = ..eq.label..))
  
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_wood_dry_mass)) + geom_point() + 
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs wood estim P.  nigra. Dry basis method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance wood estimated (1/MPA)') +
    stat_regline_equation(label.y = 0.4, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_wood_dry_mass,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.5, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_wood_dry_mass,
                                             label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs wood estim_Dry basis method .pdf", g)
}

#Capacitance RWC method. Whole branch observed vs Whole branch estimated. 
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch_dry_mass, 
                              y=Cap_estim_whole_branch_RWC,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Capacitance observ vs estim. RWC method. All species ") +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.57, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_estim_whole_branch_RWC,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.7, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_estim_whole_branch_RWC,
                                             label = ..eq.label..)) 
  
  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_estim_whole_branch_RWC)) + 
    geom_point() + labs(title = "Capacitance observ vs estim  F. sylvatica. RWC method") +
    geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.2, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_estim_whole_branch_RWC,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.3, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_estim_whole_branch_RWC,
                                             label = ..eq.label..))
  
  
  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_estim_whole_branch_RWC)) + geom_point()+
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance observ vs estim P. sylvestris. RWC method") +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.57, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_estim_whole_branch_RWC,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.7, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_estim_whole_branch_RWC,
                                             label = ..eq.label..))
  
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_estim_whole_branch_RWC)) + geom_point()+  
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance observ vs estim P. pinaster.RWC method") +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.15, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_estim_whole_branch_RWC,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.175, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_estim_whole_branch_RWC,
                                             label = ..eq.label..))
  
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_estim_whole_branch_RWC)) + geom_point() + 
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Capacitance observ vs estim.P.  nigra. RWC method") +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.15, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_estim_whole_branch_RWC,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.2, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_estim_whole_branch_RWC,
                                             label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs estim_RWC method .pdf", g)
}

#Capacitance RWC method. Whole branch observed vs Leaves estimated
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch_dry_mass, 
                              y=Cap_RWC_leaves,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Cap whole branch observ vs leaves estim.RWC method. All species ") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance leaves estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.47, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_leaves,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.6, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_leaves,
                                             label = ..eq.label..)) 
  
  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_leaves)) + 
    geom_point() + labs(title = "Cap whole branch observ vs leaves estim  F. sylvatica. RWC method") +
    geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance leaves estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.27, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_leaves,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.4, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_leaves,
                                             label = ..eq.label..))
  
  
  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_leaves)) + geom_point()+
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs leaves estim P. sylvestris. RWC method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance leaves estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.37, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_leaves,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.5, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_leaves,
                                             label = ..eq.label..))
  
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_leaves)) + geom_point()+  
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs leaves estim P. pinaster. RWC method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance leaves estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.15, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_leaves,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.2, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_leaves,
                                             label = ..eq.label..))
  
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_leaves)) + geom_point() + 
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs leaves estim P.  nigra. RWC method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance leaves estimated  RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.15, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_leaves,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.2, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_leaves,
                                             label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs leaves estim_RWC method .pdf", g)
}

#Capacitance RWC method. Whole branch observed vs Bark estimated
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch_dry_mass, 
                              y=Cap_RWC_bark,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Capwhole branch observ vs bark estim. RWC method All species ") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance bark estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.57, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_bark,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.7, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_bark,
                                             label = ..eq.label..)) 
  
  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_bark)) + 
    geom_point() + labs(title = "Cap whole branch observ vs bark estim  F. sylvatica. RWC method") +
    geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance bark estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.5, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_bark,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.6, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_bark,
                                             label = ..eq.label..))
  
  
  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_bark)) + geom_point()+
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs bark estim P. sylvestris. RWC method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance bark estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.57, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_bark,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.7, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_bark,
                                             label = ..eq.label..))
  
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_bark)) + geom_point()+  
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs bark estim P. pinaster. RWC method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance bark estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.22, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_bark,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.3, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_bark,
                                             label = ..eq.label..))
  
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_bark)) + geom_point() + 
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs bark estim P.  nigra. RWC method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance bark estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.2, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_bark,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.25, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_bark,
                                             label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs bark estim_RWC method .pdf", g)
}
#Capacitance RWC method. Whole branch observed vs wood estimated
{  #All Species
  p1<-final%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch_dry_mass, 
                              y=Cap_RWC_wood,
                              color=species,
                              shape = species),
                          size=4)  + geom_abline(slope=1, intercept= 0) + 
    labs(title = "Cap whole branch observ vs wood estim. RWC method. All species ") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance wood estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.47, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_wood,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.6, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_wood,
                                             label = ..eq.label..)) 
  
  #Fagus sylvatica
  p2<-final%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_wood)) + 
    geom_point() + labs(title = "Cap whole branch observ vs wood estim  F. sylvatica. RWC method") +
    geom_abline(slope=1, intercept= 0) +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance wood estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.26, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_wood,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.35, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_wood,
                                             label = ..eq.label..))
  
  
  #Pinus sylvestris
  p3<-final%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_wood)) + geom_point()+
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs wood estim P. sylvestris. RWC method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance wood estimated  RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.4, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_wood,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.5, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_wood,
                                             label = ..eq.label..))
  
  
  # Pinus pinaster
  p4<-final%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_wood)) + geom_point()+  
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs wood estim P. pinaster.RWC method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance wood estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.15, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_wood,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.2, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_wood,
                                             label = ..eq.label..))
  
  #  Populus nigra
  p5<-final%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch_dry_mass, Cap_RWC_wood)) + geom_point() + 
    geom_abline(slope=1, intercept= 0) +
    labs(title = "Cap whole branch observ vs wood estim P.  nigra. RWC method") +
    xlab('Capacitance whole branch observed (1/MPA)') +
    ylab(' Capacitance wood estimated RWC/ΔΨ (1/MPA)') +
    stat_regline_equation(label.y = 0.25, aes(x=Cap_observ_whole_branch_dry_mass, 
                                            y=Cap_RWC_wood,
                                            label = ..rr.label..)) +
    stat_regline_equation(label.y = 0.32, aes(x=Cap_observ_whole_branch_dry_mass, 
                                             y=Cap_RWC_wood,
                                             label = ..eq.label..))
  
  
  g<- grid.arrange(p1, p2,p3, p4,p5)
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Cap whole branch observ vs wood estim_RWC method .pdf", g)
}
######## Generate  variance partitioning: lmer for calculate the variance of the variables #####

library(performance)
#1_var_log_Capacity
m0 <- lmer(log(Capacity) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(log(Data1$Capacity),na.rm=TRUE)
var_log_Capacity<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_Capacity<- var_log_Capacity%>%
  mutate(coef_var_log_Capacity= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_Capacity= sqrt ((coef_var_log_Capacity^2)/(1+ coef_var_log_Capacity^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_Capacity))#generate a vector with rownames for join in the dataframe as a column
var_log_Capacity<-cbind(effect, var_log_Capacity)
rownames(var_log_Capacity)<- NULL



#2-var_log_Cap_obs_extens
m0 <- lmer(log(Cap_obs_extens) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)

#check_model(m0)
mean<-mean(log(Data1$Cap_obs_extens),na.rm=TRUE)
var_log_Cap_obs_extens<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_Cap_obs_extens<- var_log_Cap_obs_extens%>%
  mutate(coef_var_log_Cap_obs_extens= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_Cap_obs_extens= sqrt ((coef_var_log_Cap_obs_extens^2)/(1+ coef_var_log_Cap_obs_extens^2)))%>%         
  select(-one_of('V1'))
  
effect<-c(rownames(var_log_Cap_obs_extens))#generate a vector with rownames for join in the dataframe as a column
var_log_Cap_obs_extens<-cbind(effect, var_log_Cap_obs_extens)
rownames(var_log_Cap_obs_extens)<- NULL

#3_var_log_Cap_obs_intens_dry_mass
m0 <- lmer(log(Cap_obs_intens_dry_mass) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)

mean<-mean(log(Data1$Cap_obs_intens_dry_mass),na.rm=TRUE)
var_log_Cap_obs_intens_dry_mass<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_Cap_obs_intens_dry_mass<- var_log_Cap_obs_intens_dry_mass%>%
  mutate(coef_var_log_Cap_obs_intens_dry_mass= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_Cap_obs_intens_dry_mass= sqrt ((coef_var_log_Cap_obs_intens_dry_mass^2)/(1+ coef_var_log_Cap_obs_intens_dry_mass^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_Cap_obs_intens_dry_mass))#generate a vector with rownames for join in the dataframe as a column
var_log_Cap_obs_intens_dry_mass<-cbind(effect, var_log_Cap_obs_intens_dry_mass)
rownames(var_log_Cap_obs_intens_dry_mass)<- NULL



#4_var_log_Cap_obs_intens_RWC
m0 <- lmer(log(Cap_obs_intens_RWC) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)

mean<-mean(log(Data1$Cap_obs_intens_RWC),na.rm=TRUE)
var_log_Cap_obs_intens_RWC<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_Cap_obs_intens_RWC<- var_log_Cap_obs_intens_RWC%>%
  mutate(coef_var_log_Cap_obs_intens_RWC= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_Cap_obs_intens_RWC= sqrt ((coef_var_log_Cap_obs_intens_RWC^2)/(1+ coef_var_log_Cap_obs_intens_RWC^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_Cap_obs_intens_RWC))#generate a vector with rownames for join in the dataframe as a column
var_log_Cap_obs_intens_RWC<-cbind(effect, var_log_Cap_obs_intens_RWC)
rownames(var_log_Cap_obs_intens_RWC)<- NULL
#4_var_log_Cap_obs_intens_leaf_area
m0 <- lmer(log(Cap_obs_intens_leaf_area) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)

mean<-mean(log(Data1$Cap_obs_intens_leaf_area),na.rm=TRUE)
var_log_Cap_obs_intens_leaf_area<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_Cap_obs_intens_leaf_area<- var_log_Cap_obs_intens_leaf_area%>%
  mutate(coef_var_log_Cap_obs_intens_leaf_area= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_Cap_obs_intens_leaf_area= sqrt ((coef_var_log_Cap_obs_intens_leaf_area^2)/(1+ coef_var_log_Cap_obs_intens_leaf_area^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_Cap_obs_intens_leaf_area))#generate a vector with rownames for join in the dataframe as a column
var_log_Cap_obs_intens_leaf_area<-cbind(effect, var_log_Cap_obs_intens_leaf_area)
rownames(var_log_Cap_obs_intens_leaf_area)<- NULL
#····var_log_Capacity_total
m0 <- lmer(log(Capacity_total) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(log(Data1$Capacity_total),na.rm=TRUE)
var_log_Capacity_total<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_Capacity_total<- var_log_Capacity_total%>%
  mutate(coef_var_log_Capacity_total= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_Capacity_total= sqrt ((coef_var_log_Capacity_total^2)/(1+ coef_var_log_Capacity_total^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_Capacity_total))#generate a vector with rownames for join in the dataframe as a column
var_log_Capacity_total<-cbind(effect, var_log_Capacity_total)
rownames(var_log_Capacity_total)<- NULL



#2-var_log_Cap_extens_total
m0 <- lmer(log(Cap_extens_total) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)

#check_model(m0)
mean<-mean(log(Data1$Cap_extens_total),na.rm=TRUE)
var_log_Cap_extens_total<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_Cap_extens_total<- var_log_Cap_extens_total%>%
  mutate(coef_var_log_Cap_extens_total= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_Cap_extens_total= sqrt ((coef_var_log_Cap_extens_total^2)/(1+ coef_var_log_Cap_extens_total^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_Cap_extens_total))#generate a vector with rownames for join in the dataframe as a column
var_log_Cap_extens_total<-cbind(effect, var_log_Cap_extens_total)
rownames(var_log_Cap_extens_total)<- NULL

#3_var_log_Cap_intens_total_DM
m0 <- lmer(log(Cap_intens_total_DM) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)

mean<-mean(log(Data1$Cap_intens_total_DM),na.rm=TRUE)
var_log_Cap_intens_total_DM<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_Cap_intens_total_DM<- var_log_Cap_intens_total_DM%>%
  mutate(coef_var_log_Cap_intens_total_DM= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_Cap_intens_total_DM= sqrt ((coef_var_log_Cap_intens_total_DM^2)/(1+ coef_var_log_Cap_intens_total_DM^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_Cap_intens_total_DM))#generate a vector with rownames for join in the dataframe as a column
var_log_Cap_intens_total_DM<-cbind(effect, var_log_Cap_intens_total_DM)
rownames(var_log_Cap_intens_total_DM)<- NULL



#4_var_log_Cap_intens_total_RWC
m0 <- lmer(log(Cap_intens_total_RWC) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)

mean<-mean(log(Data1$Cap_intens_total_RWC),na.rm=TRUE)
var_log_Cap_intens_total_RWC<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_Cap_intens_total_RWC<- var_log_Cap_intens_total_RWC%>%
  mutate(coef_var_log_Cap_intens_total_RWC= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_Cap_intens_total_RWC= sqrt ((coef_var_log_Cap_intens_total_RWC^2)/(1+ coef_var_log_Cap_intens_total_RWC^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_Cap_intens_total_RWC))#generate a vector with rownames for join in the dataframe as a column
var_log_Cap_intens_total_RWC<-cbind(effect, var_log_Cap_intens_total_RWC)
rownames(var_log_Cap_intens_total_RWC)<- NULL
#4_var_log_Cap_intens_total_LA
m0 <- lmer(log(Cap_intens_total_LA) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)

mean<-mean(log(Data1$Cap_intens_total_LA),na.rm=TRUE)
var_log_Cap_intens_total_LA<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_Cap_intens_total_LA<- var_log_Cap_intens_total_LA%>%
  mutate(coef_var_log_Cap_intens_total_LA= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_Cap_intens_total_LA= sqrt ((coef_var_log_Cap_intens_total_LA^2)/(1+ coef_var_log_Cap_intens_total_LA^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_Cap_intens_total_LA))#generate a vector with rownames for join in the dataframe as a column
var_log_Cap_intens_total_LA<-cbind(effect, var_log_Cap_intens_total_LA)
rownames(var_log_Cap_intens_total_LA)<- NULL
##### Calculate variance dry masses and traits
#5_var_log_d_mass_branch
m0 <- lmer(log(d_mass_branch) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(log(Data1$d_mass_branch),na.rm=TRUE)
var_log_d_mass_branch<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_d_mass_branch<- var_log_d_mass_branch%>%
  mutate(coef_var_log_d_mass_branch= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_d_mass_branch= sqrt ((coef_var_log_d_mass_branch^2)/(1+ coef_var_log_d_mass_branch^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_d_mass_branch))#generate a vector with rownames for join in the dataframe as a column
var_log_d_mass_branch<-cbind(effect, var_log_d_mass_branch)
rownames(var_log_d_mass_branch)<- NULL


#6_var_log_d_mass_wood
m0 <- lmer(log(d_mass_wood) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(log(Data1$d_mass_wood),na.rm=TRUE)
var_log_d_mass_wood<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_d_mass_wood<- var_log_d_mass_wood%>%
  mutate(coef_var_log_d_mass_wood= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_d_mass_wood= sqrt ((coef_var_log_d_mass_wood^2)/(1+ coef_var_log_d_mass_wood^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_d_mass_wood))#generate a vector with rownames for join in the dataframe as a column
var_log_d_mass_wood<-cbind(effect, var_log_d_mass_wood)
rownames(var_log_d_mass_wood)<- NULL

#7_var_log_d_mass_leaves
m0 <- lmer(log(d_mass_leaves) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(log(Data1$d_mass_leaves),na.rm=TRUE)
var_log_d_mass_leaves<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_d_mass_leaves<- var_log_d_mass_leaves%>%
  mutate(coef_var_log_d_mass_leaves= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_d_mass_leaves= sqrt ((coef_var_log_d_mass_leaves^2)/(1+ coef_var_log_d_mass_leaves^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_d_mass_leaves))#generate a vector with rownames for join in the dataframe as a column
var_log_d_mass_leaves<-cbind(effect, var_log_d_mass_leaves)
rownames(var_log_d_mass_leaves)<- NULL

#8_var_log_d_mass_bark
m0 <- lmer(log(d_mass_bark) ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(log(Data1$d_mass_bark),na.rm=TRUE)
var_log_d_mass_bark<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_log_d_mass_bark<- var_log_d_mass_bark%>%
  mutate(coef_var_log_d_mass_bark= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_log_d_mass_bark= sqrt ((coef_var_log_d_mass_bark^2)/(1+ coef_var_log_d_mass_bark^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_log_d_mass_bark))#generate a vector with rownames for join in the dataframe as a column
var_log_d_mass_bark<-cbind(effect, var_log_d_mass_bark)
rownames(var_log_d_mass_bark)<- NULL

#9_var_pct_d_mass_wood
m0 <- lmer(pct_d_mass_wood ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(Data1$pct_d_mass_wood,na.rm=TRUE)
var_pct_d_mass_wood<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_pct_d_mass_wood<- var_pct_d_mass_wood%>%
  mutate(coef_var_pct_d_mass_wood= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_pct_d_mass_wood= sqrt ((coef_var_pct_d_mass_wood^2)/(1+ coef_var_pct_d_mass_wood^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_pct_d_mass_wood))#generate a vector with rownames for join in the dataframe as a column
var_pct_d_mass_wood<-cbind(effect, var_pct_d_mass_wood)
rownames(var_pct_d_mass_wood)<- NULL

#10_var_pct_d_mass_leaves
m0 <- lmer(pct_d_mass_leaves ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(Data1$pct_d_mass_leaves,na.rm=TRUE)
var_pct_d_mass_leaves<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_pct_d_mass_leaves<- var_pct_d_mass_leaves%>%
  mutate(coef_var_pct_d_mass_leaves= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_pct_d_mass_leaves= sqrt ((coef_var_pct_d_mass_leaves^2)/(1+ coef_var_pct_d_mass_leaves^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_pct_d_mass_leaves))#generate a vector with rownames for join in the dataframe as a column
var_pct_d_mass_leaves<-cbind(effect, var_pct_d_mass_leaves)
rownames(var_pct_d_mass_leaves)<- NULL


#11_var_pct_d_mass_bark
m0 <- lmer(pct_d_mass_bark ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(Data1$pct_d_mass_bark,na.rm=TRUE)
var_pct_d_mass_bark<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_pct_d_mass_bark<- var_pct_d_mass_bark%>%
  mutate(coef_var_pct_d_mass_bark= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_pct_d_mass_bark= sqrt ((coef_var_pct_d_mass_bark^2)/(1+ coef_var_pct_d_mass_bark^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_pct_d_mass_bark))#generate a vector with rownames for join in the dataframe as a column
var_pct_d_mass_bark<-cbind(effect, var_pct_d_mass_bark)
rownames(var_pct_d_mass_bark)<- NULL


#12_var_wood_density
m0 <- lmer(wood_density ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(Data1$wood_density,na.rm=TRUE)
var_wood_density<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_wood_density<- var_wood_density%>%
  mutate(coef_var_wood_density= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_wood_density= sqrt ((coef_var_wood_density^2)/(1+ coef_var_wood_density^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_wood_density))#generate a vector with rownames for join in the dataframe as a column
var_wood_density<-cbind(effect, var_wood_density)
rownames(var_wood_density)<- NULL

#13_var_P50
m0 <- lmer(P50 ~ 1 + (1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(Data1$P50,na.rm=TRUE)
var_P50<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_P50<- var_P50%>%
  mutate(coef_var_P50= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_P50= sqrt ((coef_var_P50^2)/(1+ coef_var_P50^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_P50))#generate a vector with rownames for join in the dataframe as a column
var_P50<-cbind(effect, var_P50)
rownames(var_P50)<- NULL

#14_var_TLP
m0 <- lmer(TLP ~ 1 +(1|species/GCUCode), data = Data1)
summary(m0)
#check_model(m0)
mean<-mean(Data1$TLP,na.rm=TRUE)
var_TLP<-as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
var_TLP<- var_TLP%>%
  mutate(coef_var_TLP= 100*sqrt(V1)/abs(mean))%>%
  #mutate(coef_var_k_TLP= sqrt ((coef_var_TLP^2)/(1+ coef_var_TLP^2)))%>%         
  select(-one_of('V1'))

effect<-c(rownames(var_TLP))#generate a vector with rownames for join in the dataframe as a column
var_TLP<-cbind(effect, var_TLP)
rownames(var_TLP)<- NULL


#merge all data frames by capacitances not full dehydration
variance_partitioning<-full_join(var_log_Capacity,var_log_Cap_obs_extens) 
variance_partitioning<-full_join(variance_partitioning,var_log_Cap_obs_intens_dry_mass) 
variance_partitioning<-full_join(variance_partitioning,var_log_Cap_obs_intens_RWC)
variance_partitioning<-full_join(variance_partitioning,var_log_Cap_obs_intens_leaf_area)
#merge all data frames by capacitances ToTal. Full dehydration
variance_partitioning_total<-full_join(var_log_Capacity_total,var_log_Cap_extens_total) 
variance_partitioning_total<-full_join(variance_partitioning_total,var_log_Cap_intens_total_DM) 
variance_partitioning_total<-full_join(variance_partitioning_total,var_log_Cap_intens_total_RWC)
variance_partitioning_total<-full_join(variance_partitioning_total,var_log_Cap_intens_total_LA)
#merge all data frames by dry masses and traits
variance_partitioning_traits<-full_join(var_log_d_mass_branch,var_log_d_mass_wood)
variance_partitioning_traits<-full_join(variance_partitioning_traits,var_log_d_mass_leaves)
variance_partitioning_traits<-full_join(variance_partitioning_traits,var_log_d_mass_bark) 
variance_partitioning_traits<-full_join(variance_partitioning_traits,var_pct_d_mass_wood) 
variance_partitioning_traits<-full_join(variance_partitioning_traits,var_pct_d_mass_leaves) 
variance_partitioning_traits<-full_join(variance_partitioning_traits,var_pct_d_mass_bark) 
variance_partitioning_traits<-full_join(variance_partitioning_traits,var_wood_density) 
variance_partitioning_traits<-full_join(variance_partitioning_traits,var_P50) 
variance_partitioning_traits<-full_join(variance_partitioning_traits,var_TLP) 

rownames(variance_partitioning) <- c('residual','GCU_species', 'species')
variance_partitioning<-variance_partitioning%>%#delete effect. Now is the rownames
  select(-effect)
rownames(variance_partitioning_total) <- c('residual','GCU_species', 'species')
variance_partitioning_total<-variance_partitioning_total%>%#delete effect. Now is the rownames
  select(-effect)
rownames(variance_partitioning_traits) <- c('residual','GCU_species', 'species')#generate a matrix with the percentages of the variance
variance_partitioning_traits<-variance_partitioning_traits%>%#delete effect. Now is the rownames
  select(-effect)

########Barplots. Variance of capacitance variables #####
####generate a matrix with the percentages of the variance for capacitances. Not full dehydration
Pct_variance_partitioning<-t(variance_partitioning)#changes columns as files for do the mutate

Pct_variance_partitioning<- as.data.frame (Pct_variance_partitioning)#converse the matrix as data frame

Pct_variance_partitioning <-Pct_variance_partitioning%>% #calculate the variance as a percentage
  mutate(residual_100 = (residual/(residual + GCU_species+ species))*100,
         GCUCode_species_100= (GCU_species/(residual + GCU_species + species))*100,
         species_100 = (species/(residual + GCU_species+ species))*100)%>%
  select(-residual,-GCU_species,-species)%>% #delete the columns without percentages
  rename(residual = residual_100, #rename  the new columns with percentages with their original name 
         GCU_species =  GCUCode_species_100,
         species = species_100)

Pct_variance_partitioning<-t(Pct_variance_partitioning)#changes the columns as files for do the barplot
####generate a matrix with the percentages of the variance for capacitances TOTAL. Full dehydration
Pct_variance_partitioning_total<-t(variance_partitioning_total)#changes columns as files for do the mutate

Pct_variance_partitioning_total<- as.data.frame (Pct_variance_partitioning_total)#converse the matrix as data frame

Pct_variance_partitioning_total <-Pct_variance_partitioning_total%>% #calculate the variance as a percentage
  mutate(residual_100 = (residual/(residual + GCU_species+ species))*100,
         GCUCode_species_100= (GCU_species/(residual + GCU_species + species))*100,
         species_100 = (species/(residual + GCU_species+ species))*100)%>%
  select(-residual,-GCU_species,-species)%>% #delete the columns without percentages
  rename(residual = residual_100, #rename  the new columns with percentages with their original name 
         GCU_species =  GCUCode_species_100,
         species = species_100)

Pct_variance_partitioning_total<-t(Pct_variance_partitioning_total)#changes the columns as files for do the barplot

####generate a matrix with the percentages of the variance for traits
Pct_variance_partitioning_traits<-t(variance_partitioning_traits)#changes columns as files for do the mutate
Pct_variance_partitioning_traits<- as.data.frame (Pct_variance_partitioning_traits)#converse the matrix as data frame

Pct_variance_partitioning_traits <-Pct_variance_partitioning_traits%>% #calculate the variance as a percentage
  mutate(residual_100 = (residual/(residual + GCU_species+ species))*100,
         GCUCode_species_100= (GCU_species/(residual + GCU_species + species))*100,
         species_100 = (species/(residual + GCU_species+ species))*100)%>%
  select(-residual,-GCU_species,-species)%>% #delete the columns without percentages
  rename(residual = residual_100, #rename  the new columns with percentages with their original name 
         GCU_species =  GCUCode_species_100,
         species = species_100)
Pct_variance_partitioning_traits<-t(Pct_variance_partitioning_traits)#changes the columns as files for do the barplot

####Barplot Capacitances. Not full dehydration
layout_matrix_2 <- matrix(c(1, 2), ncol = 2)# Define position matrix
dev.off()#
layout(layout_matrix_2)## Specify layout defined before
p1<-barplot(as.matrix(variance_partitioning),
            col = c("blue", "green", "red"), las=2,
            ylab="Coefficient of variance",
            names=c("C","Ce" , "c_DM",            
                    "c_RWC","c_LA"),
            legend.text =  c("residual", "Population:species","species"),
            args.legend =list(x = "topright", bty = "n"))



p2<-barplot(Pct_variance_partitioning,
            col = c("blue", "green", "red"), las=2,
            ylab="Percentage Coefficient of variance(%)", 
            names=c("C","Ce" , "c_DM",            
                    "c_RWC","c_LA"),
            legend.text = c("residual", "Population:species","species"),
            args.legend =list(x = "topright", bty = "n"))
####Barplot Capacitances Total. Full dehydration
layout_matrix_2 <- matrix(c(1, 2), ncol = 2)# Define position matrix
dev.off()#
layout(layout_matrix_2)## Specify layout defined before
p1<-barplot(as.matrix(variance_partitioning_total),
            col = c("blue", "green", "red"), las=2,
            ylab="Coefficient of variance",
            names=c("C_tot","Ce_tot" , "c_DM_tot",            
                    "cRWC_tot","c_LA_tot"),
            legend.text =  c("residual", "Population:species","species"),
            args.legend =list(x = "topright", bty = "n"))



p2<-barplot(Pct_variance_partitioning_total,
            col = c("blue", "green", "red"), las=2,
            ylab="Percentage Coefficient of variance(%)", 
            names=c("C_tot","Ce_tot" , "c_DM_tot",            
                    "cRWC_tot","c_LA_tot"),
            legend.text = c("residual", "Population:species","species"),
            args.legend =list(x = "topright", bty = "n"))

####Barplot dry masses and traits
dev.off()#
layout(layout_matrix_2)## Specify layout defined before
p1<-barplot(as.matrix(variance_partitioning_traits),
            col = c("blue", "green", "red"), las=2,
            ylab="Coefficient of variance",
            names=c("M_branch","M_wood" , "M_leaf","M_bark",            
                    "%_wood", "%_leaf","%_bark" , 
                    "WD","P50", "TLP"),
            legend.text =  c("residual", "Population:species","species"),
            args.legend =list(x = "topright", bty = "n") )



p2<-barplot(Pct_variance_partitioning_traits,
            col = c("blue", "green", "red"), las=2,
            ylab="Percentage Coefficient of variance(%)", 
            names=c("M_branch","M_wood" , "M_leaf","M_bark",            
                    "%_wood", "%_leaf","%_bark" , 
                    "WD","P50", "TLP"),
            legend.text =  c("residual", "Population:species","species"),
            args.legend =list(x = "topright", bty = "n"))

####Graphics: All Caps vs dry mass branch species#####
#extensive properties
{p1<-Data1%>%
  ggplot(aes(x =log(d_mass_branch) ,
          y = log(Capacity),
          color= species, group=species)) +
  geom_point(size=1)+
   theme_classic()+ 
  theme(axis.text=element_text(size= 10),
        axis.title.y = element_text(size= 15),
        axis.title.x = element_text(size= 15), 
        title = element_text(size= 15),
        legend.text = element_text(size=15))+
  geom_smooth(method = lm, se = FALSE) +
  labs(title = "a)") +
  xlab('log dry mass branch (g)') +
  ylab('log Capacity (g H2O)')
   
p2<-Data1%>%
  ggplot(aes(x = log(d_mass_branch),
             y = log(Cap_obs_extens),
             color = species)) +
  geom_point(size=1)  +
  geom_smooth(method = lm, se = FALSE) +
  theme_classic() +
  theme(axis.text=element_text(size= 10),
        axis.title.y = element_text(size= 15),
        axis.title.x = element_text(size= 15),
        title = element_text(size= 15),
        legend.text = element_text(size=15))+
  labs(title = "b)") +
  xlab('log dry mass branch (g)') +
  ylab('log extensive capacitance(gH2O/MPa)')
ggarrange(p1, p2, nrow=1,ncol=2,common.legend = TRUE, legend="bottom")
setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
ggsave("Capacity and extensive CAP vs dry branch_filter.pdf")}

#intensive properties
{p3<-Data1%>%
  ggplot(aes(x = log(d_mass_branch),
             y = log(Cap_obs_intens_dry_mass),
             color = species)) +
  geom_point(size=1)  +
  geom_smooth(method = lm, se = FALSE) +
  theme_classic() + 
  theme(axis.text=element_text(size= 7),
        axis.title.y = element_text(size= 13),
        axis.title.x = element_text(size= 15),
        title = element_text(size= 15),
        legend.text = element_text(size=15))+
  labs(title = "a)") +
  xlab('log dry mass branch (g)') +
  ylab('log intensive capacitance by drymass(gH2O/g.MPa)')

p4<-Data1%>%
  ggplot(aes(x = log(d_mass_branch),
             y = log(Cap_obs_intens_RWC),
             color = species)) +
  geom_point(size=1)  +
  geom_smooth(method = lm, se = FALSE) +
  theme_classic() +
  theme(axis.text=element_text(size= 7),
        axis.title.y = element_text(size= 13),
        axis.title.x = element_text(size= 15),
        title = element_text(size= 15),
        legend.text = element_text(size=15))+
  labs(title = "b)") +
  xlab('log dry mass branch (g)') +
  ylab('log intensive capacitance by RWC(RWC/MPa)')
p5<-Data1%>%
  ggplot(aes(x = log(d_mass_branch),
             y = log(Cap_obs_intens_leaf_area),
             color = species)) +
  geom_point(size=1)  +
  geom_smooth(method = lm, se = FALSE) +
  theme_classic() +
  theme(axis.text=element_text(size= 7),
        axis.title.y = element_text(size= 13),
        axis.title.x = element_text(size= 15),
        title = element_text(size= 15),
        legend.text = element_text(size=15))+
  labs(title = "c)") +
  xlab('log dry mass branch (g)') +
  ylab('log intensive capacitance by LA(gH2O/(cm^2.MPa))')

ggarrange(p3,p4,p5, nrow=2,ncol=2,common.legend = TRUE, legend="bottom")
setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
ggsave(" all intensive CAP vs dry branch_filter.pdf")}
#extensive properties. Total dehydration
{p1<-Data1%>%
    ggplot(aes(x =log(d_mass_branch) ,
               y = log(Capacity_total),
               color= species, group=species)) +
    geom_point(size=1)+
    theme_classic()+ 
    theme(axis.text=element_text(size= 10),
          axis.title.y = element_text(size= 15),
          axis.title.x = element_text(size= 15), 
          title = element_text(size= 15),
          legend.text = element_text(size=15))+
    geom_smooth(method = lm, se = FALSE) +
    labs(title = "a)") +
    xlab('log dry mass branch (g)') +
    ylab('log Capacity (g H2O)')
  
  p2<-Data1%>%
    ggplot(aes(x = log(d_mass_branch),
               y = log(Cap_extens_total),
               color = species)) +
    geom_point(size=1)  +
    geom_smooth(method = lm, se = FALSE) +
    theme_classic() +
    theme(axis.text=element_text(size= 10),
          axis.title.y = element_text(size= 15),
          axis.title.x = element_text(size= 15),
          title = element_text(size= 15),
          legend.text = element_text(size=15))+
    labs(title = "b)") +
    xlab('log dry mass branch (g)') +
    ylab('log extensive capacitance(gH2O/MPa)')
  ggarrange(p1, p2, nrow=1,ncol=2,common.legend = TRUE, legend="bottom")
  setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
  ggsave("Capacity and extensive CAP.TOTAL vs dry branch_filter.pdf")}

#intensive properties. Total dehydration
{p3<-Data1%>%
    ggplot(aes(x = log(d_mass_branch),
               y = log(Cap_intens_total_DM),
               color = species)) +
    geom_point(size=1)  +
    geom_smooth(method = lm, se = FALSE) +
    theme_classic() + 
    theme(axis.text=element_text(size= 7),
          axis.title.y = element_text(size= 13),
          axis.title.x = element_text(size= 15),
          title = element_text(size= 15),
          legend.text = element_text(size=15))+
    labs(title = "a)") +
    xlab('log dry mass branch (g)') +
    ylab('log intensive capacitance by drymass(gH2O/MPa)')
  
  p4<-Data1%>%
    ggplot(aes(x = log(d_mass_branch),
               y = log(Cap_intens_total_RWC),
               color = species)) +
    geom_point(size=1)  +
    geom_smooth(method = lm, se = FALSE) +
    theme_classic() +
    theme(axis.text=element_text(size= 7),
          axis.title.y = element_text(size= 13),
          axis.title.x = element_text(size= 15),
          title = element_text(size= 15),
          legend.text = element_text(size=15))+
    labs(title = "b)") +
    xlab('log dry mass branch (g)') +
    ylab('log intensive capacitance by RWC(RWC/MPa)')
  p5<-Data1%>%
    ggplot(aes(x = log(d_mass_branch),
               y = log(Cap_intens_total_LA),
               color = species)) +
    geom_point(size=1)  +
    geom_smooth(method = lm, se = FALSE) +
    theme_classic() +
    theme(axis.text=element_text(size= 7),
          axis.title.y = element_text(size= 13),
          axis.title.x = element_text(size= 15),
          title = element_text(size= 15),
          legend.text = element_text(size=15))+
    labs(title = "c)") +
    xlab('log dry mass branch (g)') +
    ylab('log intensive capacitance by LA(gH2O/(cm^2.MPa))')
  
  ggarrange(p3,p4,p5, nrow=2,ncol=2,common.legend = TRUE, legend="bottom")
  setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
  ggsave(" all intensive CAP TOTAL vs dry branch_filter.pdf")}

#####Histograms extensive capacitance#######
#Histogram not using filters
{ggplot(Data1, aes(x = Cap_obs_extens)) + 
  geom_histogram(color = 1, fill = "white",bins = 80)+
  theme_classic() +
  labs(title = "Histogram extensive capacitance not using filters") +
  xlab('Extensive capacitance. Not using filters') 
setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
ggsave("Histogram extensive capacitance_not filter.pdf")}
#Histogram filtering just P12 
{ggplot(Data1, aes(x = Cap_obs_extens)) + 
    geom_histogram(color = 1, fill = "white",bins = 80)+
    theme_classic() +
    labs(title = "Histogram extensive capacitance filtering just P12") +
    xlab('Extensive capacitance. Filtering just P12') 
  setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
  ggsave("Histogram extensive capacitance_ filtering just P12.pdf")}

#Histogram filtering just WP>0.1
{ggplot(Data1, aes(x = Cap_obs_extens)) + 
    geom_histogram(color = 1, fill = "white",bins = 80)+
    theme_classic() +
    labs(title = "Histogram extensive capacitance filtering just WP>0.1") +
    xlab('Extensive capacitance. Filtering just WP>0.1') 
  setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
  ggsave("Histogram extensive capacitance_ filtering just saturated point.pdf")}

#Histogram filtering P12 and WP>0.1
{ggplot(Data1, aes(x = Cap_obs_extens)) + 
    geom_histogram(color = 1, fill = "white",bins = 80)+
    theme_classic() +
    labs(title = "Histogram extensive capacitance filtering P12 and WP>0.1") +
    xlab('Extensive capacitance. Filtering P12 and WP>0.1') 
  setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
  ggsave("Histogram extensive capacitance_ filtering P12 and saturated point.pdf")}
#####Histograms R- squared. lm filter and not filter models#######
#Histogram not using filters
{ggplot(Data1, aes(x = R2)) + 
    geom_histogram(color = 1, fill = "white")+
    theme_classic() +
    labs(title = "Histogram R-squared not using filters") +
    xlab('R-squared. Not using filters') 
  setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
  ggsave("Histogram r_squared_not filter.pdf")}
#Histogram filtering just P12 
{ggplot(Data1, aes(x = R2)) + 
    geom_histogram(color = 1, fill = "white")+
    theme_classic() +
    labs(title = "Histogram R-squared filtering just P12") +
    xlab('R-squared. Filtering just P12') 
  setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
  ggsave("Histogram r_squared_ filtering just P12.pdf")}

#Histogram filtering just WP>0.1
{ggplot(Data1, aes(x = R2)) + 
    geom_histogram(color = 1, fill = "white")+
    theme_classic() +
    labs(title = "Histogram R-squared filtering just WP>0.1") +
    xlab('R-squared. Filtering just WP>0.1') 
  setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
  ggsave("Histogram r_squared_ filtering just saturated point.pdf")}

#Histogram filtering P12 and WP>0.1
{ggplot(Data1, aes(x = R2)) + 
    geom_histogram(color = 1, fill = "white")+
    theme_classic() +
    labs(title = "Histogram R-squared filtering P12 and WP>0.1") +
    xlab('R-squared. Filtering P12 and WP>0.1') 
  setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
  ggsave("Histogram r_squared_ filtering P12 and saturated point.pdf")}

######---------Models tested for Capacity. Using filters p12 and sat point####
#Complex model: lmer(log(Capacity) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
m1<-lmer(log(Capacity) ~ log(d_mass_wood) + log(d_mass_leaves) + wood_density   + (1|species/GCUCode), data = Data1)#model with all variables significance
summary(m1)
check_collinearity(m1)
Anova(m1, type=2)
#check_model(m1)
AIC(m1)
r.squaredGLMM(m1)
R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects.
summary(R2_2)

p_C<-forestplot( R2_2,# to create a figure with the forest plot of the best model of each Cap 
  type = c( "BW", "Ests"),
  line_size = 0.5,
  text_size = 12,
  point_size = 3)

AIC_Rsq1<-AIC(m1)
AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
AIC_Rsq1<- AIC_Rsq1%>%
  rename(AIC= x)%>%
  mutate(model= "d_mass_wood + d_mass_leaves + wood density + P50")

p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
  select(!c('t value', 'Std. Error','df')) %>%
  mutate(model= "d_mass_wood + d_mass_leaves + wood density  + P50")
p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1], "d_mass_leaves:", p_value1[3,1],"wood_density:", p_value1[4,1], "P50:",p_value1[5,1])
p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2], "d_mass_leaves:", p_value1[3,2],"wood_density:", p_value1[4,2], "P50:", p_value1[5,2])
p_value1<- print(p_value1[-c(2,3,4,5), ])
rownames(p_value1)<- NULL
p_value1<-p_value1%>%
  select(!c('Pr(>|t|)', 'Estimate'))
AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')

#Complex model: lmer(log(Capacity) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
m2<-lmer(log(Capacity) ~ log(d_mass_leaves)  + pct_d_mass_wood + wood_density +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
summary(m2)
check_collinearity(m2)
Anova(m2, type=2)
#check_model(m2)
AIC(m2)
r.squaredGLMM(m2)
R2_2 <- partR2(m2, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
summary(R2_2)

AIC_Rsq2<-AIC(m2)
AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
AIC_Rsq2<- AIC_Rsq2%>%
  rename(AIC= x)%>%
  mutate(model= "d_mass_leaves + pct_d_mass_wood + wood_density + P50")

p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
  select(!c('t value', 'Std. Error','df')) %>%
  mutate(model= "d_mass_leaves + pct_d_mass_wood + wood_density + P50")
p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_wood:", p_value2[3,1],"wood_density:", p_value2[4,1],"P50:", p_value2[5,1])
p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_wood:", p_value2[3,2],"wood_density:", p_value2[4,2],"P50:",p_value2[5,2])
p_value2<- print( p_value2[-c(2,3,4,5), ])
rownames(p_value2)<- NULL
p_value2<-p_value2%>%
  select(!c('Pr(>|t|)', 'Estimate'))
AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')

#Complex model: lmer(log(Capacity) ~ log(d_mass_wood)  + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
m3<-lmer(log(Capacity) ~ log(d_mass_wood)  + pct_d_mass_leaves + wood_density +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
summary(m3)
check_collinearity(m3)
Anova(m3, type=2)
check_collinearity(m3)
#check_model(m3)
AIC(m3)
r.squaredGLMM(m3)
R2_2 <- partR2(m3, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
summary(R2_2)
AIC_Rsq3<-AIC(m3)
AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
AIC_Rsq3<- AIC_Rsq3%>%
  rename(AIC= x)%>%
  mutate(model= "d_mass_wood  + pct_d_mass_leaves + wood_density + P50")

p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
  select(!c('t value', 'Std. Error','df')) %>%
  mutate(model= "d_mass_wood  + pct_d_mass_leaves + wood_density + P50")
p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1],  "pct_d_mass_leaves:",p_value3[3,1], "wood_density",p_value3[4,1] , "P50:",p_value3[5,1])
p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2], "pct_d_mass_leaves:" ,p_value3[3,2], "wood_density",p_value3[4,2] , "P50:",p_value3[5,2])

p_value3<- print( p_value3[-c(2,3,4,5), ])
rownames(p_value3)<- NULL
p_value3<-p_value3%>%
  select(!c('Pr(>|t|)', 'Estimate'))
AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 

#Complex model: lmer(log(Capacity) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)

m4<-lmer(log(Capacity) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
summary(m4)
check_collinearity(m4)
Anova(m4, type=2) 
check_collinearity(m4)
# check_model(m4)
AIC(m4)
r.squaredGLMM(m4)
R2_2 <- partR2(m4, R2_type = "marginal", nboot = 500, CI = 0.95))#to obtain standardized model estimates and inclusive R2 for fixed effects 
summary(R2_2)
AIC_Rsq4<-AIC(m4)
AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
AIC_Rsq4<- AIC_Rsq4%>%
  rename(AIC= x)%>%
  mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50")

p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
  select(!c('t value', 'Std. Error','df')) %>%
  mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50")
p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1],  "pct_d_mass_leaves:",p_value4[3,1],  "pct_d_mass_wood:",p_value4[4,1],"wood_density:",p_value4[5,1], "P50:", p_value4[6,1])
p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "pct_d_mass_leaves:",p_value4[3,2],  "pct_d_mass_wood:",p_value4[4,2],"wood_density:",p_value4[5,2], "P50:", p_value4[6,2]) 

p_value4<- print( p_value4[-c(2,3,4,5,6), ])
rownames(p_value4)<- NULL
p_value4<-p_value4%>%
  select(!c('Pr(>|t|)', 'Estimate'))
AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 

#Complex model: lmer(log(Capacity) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
#Complex model: lmer(log(Capacity) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
m5<-lmer(log(Capacity) ~  log(d_mass_branch) + pct_d_mass_bark  + wood_density + P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
summary(m5)
check_collinearity(m5)
Anova(m5, type=2)
# check_model(m5)
AIC(m5)
r.squaredGLMM(m5)
R2_2 <- partR2(m5, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
summary(R2_2)

AIC_Rsq5<-AIC(m5)
AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
AIC_Rsq5<- AIC_Rsq5%>%
  rename(AIC= x)%>%
  mutate(model= "d_mass_branch + pct_d_mass_bark  + wood_density + P50")

p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
  select(!c('t value', 'Std. Error','df')) %>%
  mutate(model= "d_mass_branch + pct_d_mass_bark  + wood_density + P50")
p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],"pct_d_mass_bark:",p_value5[3,1],  "wood_density:",p_value5[4,1], "P50:",p_value5[5,1] )
p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],"pct_d_mass_bark:",p_value5[3,2],  "wood_density:",p_value5[4,2], "P50:",p_value5[5,2])
p_value5<- print( p_value5[-c(2,3,4,5), ])
rownames(p_value5)<- NULL
p_value5<-p_value5%>%
  select(!c('Pr(>|t|)', 'Estimate'))
AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model') 

#Complex model: lmer(log(Capacity) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
m6<-lmer(log(Capacity) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + (1|species/GCUCode), data = Data1) #model with all variables significance
summary(m6)
check_collinearity(m6)
Anova(m6, type=2)
AIC(m6)
r.squaredGLMM(m6)
R2_2 <- partR2(m6, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
summary(R2_2)
AIC_Rsq6<-AIC(m6)
AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
AIC_Rsq6<- AIC_Rsq6%>%
  rename(AIC= x)%>%
  mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50") 
p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
  select(!c('t value', 'Std. Error','df')) %>%
  mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50")
p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] ,"d_mass_branch:",p_value6[2,1], "pct_d_mass_leaves:",p_value6[3,1],"pct_d_mass_wood:",p_value6[4,1],"wood_density:",p_value6[5,1],"P50:",p_value6[6,1])
p_value6$p_values<- paste("Intercept:",p_value6[1,2],"d_mass_branch:",p_value6[2,2],  "pct_d_mass_leaves:",p_value6[3,2],"pct_d_mass_wood:", p_value6[4,2],"wood_density:" ,p_value6[5,2], "P50:",p_value6[6,2])
p_value6<- print( p_value6[-c(2,3,4,5,6), ])
rownames(p_value6)<- NULL
p_value6<-p_value6%>%
  select(!c('Pr(>|t|)', 'Estimate'))

AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model') 

#generate delta AIC with AIC datas 
library(AICcmodavg)
models <- list(m1, m2, m3, m4, m5, m6)
mod.names <- c('d_mass_wood + d_mass_leaves + wood density + P50','d_mass_leaves + pct_d_mass_wood + wood_density + P50', 
               'd_mass_wood  + pct_d_mass_leaves + wood_density + P50', 
               'd_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50',
               'd_mass_branch + pct_d_mass_bark  + wood_density + P50',
               'd_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50')
AIC<-aictab(cand.set = models, modnames = mod.names)
AIC<-AIC%>%
  rename(model=Modnames)

#merge all models to create a table
AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)


AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
#export data
setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for Capacity using FILTER.csv')
########----------Models tested for Cap_obs_extens USING filters p12 and sat point###########    
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Cap_obs_extens) ~ log(d_mass_wood) + log(d_mass_leaves)  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   check_collinearity(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
  p_Ce<- forestplot( R2_2,# to create a figure with the forest plot of the best model of each Cap
               type = c( "BW", "Ests"),
               line_size = 0.5,
               text_size = 12,
               point_size = 3)
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + d_mass_leaves")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + d_mass_leaves")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1], "d_mass_leaves:", p_value1[3,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2], "d_mass_leaves:", p_value1[3,2])
   p_value1<- print(p_value1[-c(2,3), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   
  
   
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_obs_extens) ~ log(d_mass_leaves)  + pct_d_mass_wood  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   check_collinearity(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   R2_2 <- partR2(m2, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves  + pct_d_mass_wood")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves  + pct_d_mass_wood")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_wood:", p_value2[3,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_wood:", p_value2[3,2])
   p_value2<- print( p_value2[-c(2,3), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Cap_obs_extens) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3, type=2)
   check_collinearity(m3)
   Anova(m3, type=2)
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   R2_2 <- partR2(m3, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + pct_d_mass_bark + pct_d_mass_leaves")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + pct_d_mass_bark + pct_d_mass_leaves")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1],  "pct_d_mass_bark:",p_value3[3,1] , "pct_d_mass_leaves:",p_value3[4,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2],  "pct_d_mass_bark:",p_value3[3,2] , "pct_d_mass_leaves:",p_value3[4,2])
   
   p_value3<- print( p_value3[-c(2,3,4), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model')   
   
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m4<-lmer(log(Cap_obs_extens) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m4, type=2)
   check_collinearity(m4)
   Anova(m4, type=2)
   # check_model(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   R2_2 <- partR2(m4, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1],  "pct_d_mass_leaves:",p_value4[3,1],  "pct_d_mass_wood:",p_value4[4,1])
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "pct_d_mass_leaves:",p_value4[3,2],  "pct_d_mass_wood:",p_value4[4,2]) 
   
   p_value4<- print( p_value4[-c(2,3,4), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_ branch) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_ branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<-lmer(log(Cap_obs_extens) ~ log(d_mass_branch)  + pct_d_mass_bark + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m5, type=2)
   check_collinearity(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   R2_2 <- partR2(m5, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_bark")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_bark")
  
    p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],  "pct_d_mass_bark:",p_value5[3,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],  "pct_d_mass_bark:",p_value5[3,2])
   p_value5<- print( p_value5[-c(2,3), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model')
   
   
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_ branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<-lmer(log(Cap_obs_extens) ~  log(d_mass_branch)  +pct_d_mass_leaves  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m6, type=2) 
   check_collinearity(m6)
   Anova(m6, type=2)
   # check_model(m6)
   AIC(m6)
   r.squaredGLMM(m6)
   R2_2 <- partR2(m6, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood")
  
   
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] ,"d_mass_branch:",p_value6[2,1], "pct_d_mass_leaves:",p_value6[3,1], "pct_d_mass_wood:",p_value6[4,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2],"d_mass_branch:",p_value6[2,2],   "pct_d_mass_leaves:",p_value6[3,2], "pct_d_mass_wood:",p_value6[4,2])
   p_value6<- print( p_value6[-c(2,3,4), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model')  
  
    #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m4, m5, m6)
   mod.names <- c('d_mass_wood + d_mass_leaves', 'd_mass_leaves  + pct_d_mass_wood', 'd_mass_wood + pct_d_mass_bark + pct_d_mass_leaves',
                  'd_mass_bark + pct_d_mass_leaves + pct_d_mass_wood',
                  'd_mass_branch + pct_d_mass_bark', 'd_mass_branch + pct_d_mass_leaves + pct_d_mass_wood')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   
   
  AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for cap_observ extensiv FILTER.csv')
   
#######----------Models tested for Cap_obs_intens_dry_mass USING filters p12 and sat point######### 
     #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
     m1<-lmer(log(Cap_obs_intens_dry_mass) ~  log(d_mass_leaves) + log(d_mass_bark)   + (1|species/GCUCode), data = Data1)  
   summary(m1)
   check_collinearity(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + d_mass_bark")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + d_mass_bark")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1], "d_mass_leaves:", p_value1[3,1],"d_mass_bark:",p_value1[4,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2], "d_mass_leaves:", p_value1[3,2],"d_mass_bark:", p_value1[4,2])
   p_value1<- print(p_value1[-c(2,3), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model', nboot = 500, CI = 0.95)
   
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood  + (1|species/GCUCode), data = Data1)
   summary(m2)
   check_collinearity(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   R2_2 <- partR2(m2, R2_type = "marginal")#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_bark:", p_value2[3,1],"pct_d_mass_wood:", p_value2[4,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_bark:", p_value2[3,2],"pct_d_mass_wood:", p_value2[4,2])
   p_value2<- print( p_value2[-c(2,3,4), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves  + (1|species/GCUCode), data = Data1)
   summary(m3)
   check_collinearity(m3)
   Anova(m3, type=2)  
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   R2_2 <- partR2(m3, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + pct_d_mass_bark + pct_d_mass_leaves")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + pct_d_mass_bark + pct_d_mass_leaves")
    p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1],  "pct_d_mass_bark:",p_value3[3,1] , "pct_d_mass_leaves:",p_value3[4,1])
    p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2],  "pct_d_mass_bark:",p_value3[3,2] , "pct_d_mass_leaves:",p_value3[4,2])
   
   p_value3<- print( p_value3[-c(2,3,4), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m4<-lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_bark)   + (1|species/GCUCode), data = Data1)
   summary(m4)
   check_collinearity(m4)
   Anova(m4, type=2) 
   # check_model(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   R2_2 <- partR2(m4, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1],  "pct_d_mass_leaves:",p_value4[3,1],  "pct_d_mass_wood:",p_value4[4,1])
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "pct_d_mass_leaves:",p_value4[3,2],  "pct_d_mass_wood:",p_value4[4,2]) 
   
   p_value4<- print( p_value4[-c(2,3,4), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 
   
   
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<-lmer(log(Cap_obs_intens_dry_mass) ~  log(d_mass_branch) +  pct_d_mass_bark  + (1|species/GCUCode), data = Data1) 
   summary(m5)
   check_collinearity(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   R2_2 <- partR2(m5, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
  p_c_DM<- forestplot( R2_2,# to create a figure with the forest plot of the best model of each Cap
               type = c( "BW", "Ests"),
               line_size = 0.5,
               text_size = 12,
               point_size = 3)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_bark")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_bark")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],  "pct_d_mass_bark:",p_value5[3,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],  "pct_d_mass_bark:",p_value5[3,2])
                             
   p_value5<- print( p_value5[-c(2,3), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<-lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_branch) + pct_d_mass_leaves + (1|species/GCUCode), data = Data1)
   summary(m6)
   check_collinearity(m6)
   Anova(m6, type=2)
   # check_model(m6)
   AIC(m6)
   r.squaredGLMM(m6)
   R2_2 <- partR2(m6, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves")
   
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] ,"d_mass_branch:",p_value6[2,1],"pct_d_mass_leaves:",p_value6[3,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2],"d_mass_branch:",p_value6[2,2],  "pct_d_mass_leaves:",p_value6[3,2])
   p_value6<- print( p_value6[-c(2,3), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model') 
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m4, m5, m6)
   mod.names <- c('d_mass_leaves + d_mass_bark', 'd_mass_leaves + pct_d_mass_bark + pct_d_mass_wood', 
                  'd_mass_wood + pct_d_mass_bark + pct_d_mass_leaves','d_mass_bark',
                  'd_mass_branch + pct_d_mass_bark','d_mass_branch + pct_d_mass_leaves')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for cap_observ_intensiv_dry mass Using FILTER.csv') 
#######---------Models tested for Cap_obs_intens_RWC using FILTERS p12 and sat point ############ 
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Cap_obs_intens_RWC) ~  log(d_mass_leaves) + log(d_mass_bark)  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   check_collinearity(m1)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + d_mass_bark")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + d_mass_bark")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_leaves:",p_value1[2,1], "d_mass_bark:", p_value1[3,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_leaves:",p_value1[2,2], "d_mass_bark:", p_value1[3,2])
   p_value1<- print(p_value1[-c(2,3), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   check_collinearity(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   R2_2 <- partR2(m2, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_bark:", p_value2[3,1],"pct_d_mass_wood:", p_value2[4,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_bark:", p_value2[3,2],"pct_d_mass_wood:", p_value2[4,2])
   p_value2<- print( p_value2[-c(2,3,4), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_wood)  + pct_d_mass_leaves   + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3)
   check_collinearity(m3)
   Anova(m3, type=2)  
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   R2_2 <- partR2(m3, R2_type = "marginal", nboot = 500, CI = 0.95))#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + pct_d_mass_leaves")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + pct_d_mass_leaves")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1],  "pct_d_mass_leaves:",p_value3[3,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2], "pct_d_mass_leaves:" ,p_value3[3,2])
   
   p_value3<- print( p_value3[-c(2,3), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m4<-lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_bark) + pct_d_mass_leaves + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m4)
   check_collinearity(m4)
   Anova(m4, type=2) 
   # check_model(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   R2_2 <- partR2(m4, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1],  "pct_d_mass_leaves:",p_value4[3,1])
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "pct_d_mass_leaves:",p_value4[3,2]) 
   
   p_value4<- print( p_value4[-c(2,3), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<-lmer(log(Cap_obs_intens_RWC) ~  log(d_mass_branch)  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   R2_2 <- partR2(m5, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)

   p_c_RWC<-forestplot( R2_2, # to create a figure with the forest plot of the best model of each Cap
               type = c( "BW", "Ests"),
               line_size = 0.5,
               text_size = 12,
               point_size = 3)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch")
   p_value5<- print( p_value5[-c(2), ])
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2])
   p_value5<- print( p_value5[-c(2), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model')
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m4, m5)
   mod.names <- c('d_mass_leaves + d_mass_bark', 
                  'd_mass_leaves + pct_d_mass_bark + pct_d_mass_wood', 
                  'd_mass_wood + pct_d_mass_leaves',
                  'd_mass_bark + pct_d_mass_leaves',
                  'd_mass_branch')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for cap_observ_intensiv_RWC using FILTER.csv') 

#######---------Models tested for Cap_obs_intens_leaf_area using FILTERS p12 and sat point#####
   
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m1<- lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_wood) + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI=0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   p_c_LA<- forestplot( R2_2,# to create a figure with the forest plot of the best model of each Cap
               type = c( "BW", "Ests"),
               line_size = 0.5,
               text_size = 12,
               point_size = 3)
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2])
   p_value1<- print(p_value1[-c(2), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_leaves) + pct_d_mass_wood  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   Anova(m2, type=2)
   check_collinearity(m2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   R2_2 <- partR2(m2, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + pct_d_mass_wood")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + pct_d_mass_wood")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_wood:", p_value2[3,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_wood:", p_value2[3,2])
   p_value2<- print( p_value2[-c(2,3), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3)
   check_collinearity(m3)
   Anova(m3, type=2)  
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   R2_2 <- partR2(m3, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_bark:", p_value3[2,1],  "pct_d_mass_leaves:",p_value3[3,1] , "pct_d_mass_wood:",p_value3[4,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_bark:", p_value3[2,2],  "pct_d_mass_leaves:",p_value3[3,2] , "pct_d_mass_wood:",p_value3[4,2])
   
   p_value3<- print( p_value3[-c(2,3,4,5,6), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m4<-lmer(log(Cap_obs_intens_leaf_area) ~  log(d_mass_branch) + pct_d_mass_wood  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m4)
   check_collinearity(m4)
   Anova(m4, type=2) 
   # check_model(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   R2_2 <- partR2(m4, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_wood")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_wood")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_branch:",p_value4[2,1],  "pct_d_mass_wood:",p_value4[3,1])
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_branch:",p_value4[2,2],  "pct_d_mass_wood:",p_value4[3,2]) 
   
   p_value4<- print( p_value4[-c(2,3), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<-lmer(log(Cap_obs_intens_leaf_area) ~  log(d_mass_branch) + pct_d_mass_leaves  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m5)
   check_collinearity(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   R2_2 <- partR2(m5, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],  "pct_d_mass_leaves:", p_value5[3,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],  "pct_d_mass_leaves:",p_value5[3,2])
   p_value5<- print( p_value5[-c(2,3), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model')
   

   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m4, m5)
   mod.names <- c('d_mass_wood', 
                  'd_mass_leaves + pct_d_mass_wood', 
                  'd_mass_bark + pct_d_mass_leaves + pct_d_mass_wood',
                  'd_mass_branch + pct_d_mass_wood',
                  'd_mass_branch + pct_d_mass_leaves')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames) 
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   
   #export data
   setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for cap_observ_intensiv_LA using FILTER.csv')
   ######---------Models tested for Capacity_total. Using filters p12 and sat point####
   #Complex model: lmer(log(Capacity_total) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Capacity_total) ~log(d_mass_wood) + log(d_mass_leaves)  + wood_density + (1|species/GCUCode), data = Data1) #model with all variables significance
   summary(m1)
   check_collinearity(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   #R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + d_mass_leaves + wood density")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + d_mass_leaves + wood density")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1], "d_mass_leaves:", p_value1[3,1],"wood_density:", p_value1[4,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2], "d_mass_leaves:", p_value1[3,2], "wood_density:", p_value1[4,2])
   p_value1<- print(p_value1[-c(2,3,4), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Capacity_total) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Capacity_total) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   check_collinearity(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   #R2_2 <- partR2(m2, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   #p_C_total<-forestplot( R2_2,# to create a figure with the forest plot of the best model of each Cap 
   #                      type = c( "BW", "Ests"),
   #                     line_size = 0.5,
   #                     text_size = 12,
   #                    point_size = 3)
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_bark:", p_value2[3,1],"pct_d_mass_wood:", p_value2[4,1],"wood_density:", p_value2[5,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_bark:", p_value2[3,2],"pct_d_mass_wood:", p_value2[4,2],"wood_density:", p_value2[5,2])
   p_value2<- print( p_value2[-c(2,3,4,5), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Capacity_total) ~ log(d_mass_wood) + pct_d_mass_bark  + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Capacity_total) ~ log(d_mass_wood) + pct_d_mass_bark  + pct_d_mass_leaves + wood_density  + TLP+ (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3)
   check_collinearity(m3)
   Anova(m3, type=2)
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   #R2_2 <- partR2(m3, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood  + pct_d_mass_bark + pct_d_mass_leaves + wood_density + TLP")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood  + pct_d_mass_bark + pct_d_mass_leaves + wood_density + TLP")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1], "pct_d_mass_bark:",p_value3[3,1], "pct_d_mass_leaves:",p_value3[4,1], "wood_density",p_value3[5,1] , "TLP:",p_value3[6,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2], "pct_d_mass_bark:" ,p_value3[3,2], "pct_d_mass_leaves:" ,p_value3[4,2], "wood_density",p_value3[5,2] ,"TLP:" ,p_value3[6,2])
   
   p_value3<- print( p_value3[-c(2,3,4,5,6), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Capacity_total) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   
   m4<-lmer(log(Capacity_total) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m4)
   Anova(m4, type=2) 
   # check_model(m4)
   check_collinearity(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   #R2_2 <- partR2(m4, R2_type = "marginal", nboot = 500, CI = 0.95))#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1],  "pct_d_mass_leaves:",p_value4[3,1],  "pct_d_mass_wood:",p_value4[4,1],"wood_density:",p_value4[5,1])
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "pct_d_mass_leaves:",p_value4[3,2],  "pct_d_mass_wood:",p_value4[4,2],"wood_density:",p_value4[5,2]) 
   
   p_value4<- print( p_value4[-c(2,3,4,5), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Capacity_total) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Capacity_total) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<-lmer(log(Capacity_total) ~  log(d_mass_branch) +  pct_d_mass_bark + wood_density + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m5)
   check_collinearity(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   #R2_2 <- partR2(m5, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_bark  + wood_density")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_bark  + wood_density")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],"pct_d_mass_bark:",p_value5[3,1],  "wood_density:",p_value5[4,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],"pct_d_mass_bark:",p_value5[3,2],  "wood_density:",p_value5[4,2])
   p_value5<- print( p_value5[-c(2,3,4), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Capacity_total) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<-lmer(log(Capacity_total) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m6)
   check_collinearity(m6)
   Anova(m6, type=2)
   AIC(m6)
   r.squaredGLMM(m6)
   #R2_2 <- partR2(m6, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density") 
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] ,"d_mass_branch:",p_value6[2,1], "pct_d_mass_leaves:",p_value6[3,1],"pct_d_mass_wood:",p_value6[4,1],"wood_density:",p_value6[5,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2],"d_mass_branch:",p_value6[2,2],  "pct_d_mass_leaves:",p_value6[3,2],"pct_d_mass_wood:", p_value6[4,2],"wood_density:" ,p_value6[5,2])
   p_value6<- print( p_value6[-c(2,3,4,5), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model') 
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m4, m5, m6)
   mod.names <- c('d_mass_wood + d_mass_leaves + wood density',
                  'd_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density', 
                  'd_mass_wood  + pct_d_mass_bark + pct_d_mass_leaves + wood_density + TLP', 
                  'd_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density',
                  'd_mass_branch + pct_d_mass_bark  + wood_density',
                  'd_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando//Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for Capacity_total using FILTER.csv')
   
   
   ######---------Models tested for Cap_extens_total. Using filters p12 and sat point####
   #Complex model: lmer(log(Cap_extens_total) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Cap_extens_total) ~ log(d_mass_wood) + log(d_mass_leaves)  + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   check_collinearity(m1)##Dry mass wood with moderate correlation(VIF= 5.07)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   #R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + d_mass_leaves + wood density + P50 + TLP")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + d_mass_leaves + wood density + P50 + TLP")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1], "d_mass_leaves:", p_value1[3,1],"wood_density:", p_value1[4,1],"P50:", p_value1[5,1], "TLP:",p_value1[6,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2], "d_mass_leaves:", p_value1[3,2],"wood_density:" , p_value1[4,2], "P50:", p_value1[5,2],"TLP:" , p_value1[6,2])
   p_value1<- print(p_value1[-c(2,3,4,5,6), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Cap_extens_total) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_extens_total) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density  +P50 + TLP+ (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   check_collinearity(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   #R2_2 <- partR2(m2, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density + P50 + TLP")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density + P50 + TLP")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_bark:", p_value2[3,1],"pct_d_mass_wood:", p_value2[4,1],"wood_density:", p_value2[5,1],"P50:", p_value2[6,1],"TLP:", p_value2[7,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_bark:", p_value2[3,2],"pct_d_mass_wood:", p_value2[4,2],"wood_density:", p_value2[5,2],"P50:",p_value2[6,2], "TLP:",p_value2[7,2])
   p_value2<- print( p_value2[-c(2,3,4,5,6,7), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_extens_total) ~ log(d_mass_wood) + pct_d_mass_bark  + pct_d_mass_leaves +  wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Cap_extens_total) ~ log(d_mass_wood)  + pct_d_mass_bark + pct_d_mass_leaves +  wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3)
   check_collinearity(m3)
   Anova(m3, type=2)
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   #R2_2 <- partR2(m3, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood  + pct_d_mass_bark + pct_d_mass_leaves  + wood_density + P50 + TLP")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood  + pct_d_mass_bark + pct_d_mass_leaves  + wood_density + P50 + TLP")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1], "pct_d_mass_bark:",p_value3[3,1], "pct_d_mass_leaves:",p_value3[4,1], "wood_density",p_value3[5,1] , "P50:",p_value3[6,1],"TLP:",p_value3[7,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2], "pct_d_mass_bark:" ,p_value3[3,2],"pct_d_mass_leaves:" ,p_value3[4,2], "wood_density",p_value3[5,2] , "P50:",p_value3[6,2],"TLP:",p_value3[7,2])
   
   p_value3<- print( p_value3[-c(2,3,4,5,6,7), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_extens_total) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   
   m4<-lmer(log(Cap_extens_total) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m4)
   Anova(m4, type=2) 
   # check_model(m4)
   check_collinearity(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   #R2_2 <- partR2(m4, R2_type = "marginal", nboot = 500, CI = 0.95))#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50 + TLP")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50 + TLP")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1],  "pct_d_mass_leaves:",p_value4[3,1],  "pct_d_mass_wood:",p_value4[4,1],"wood_density:",p_value4[5,1], "P50:", p_value4[6,1],"TLP:",p_value4[7,1])
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "pct_d_mass_leaves:",p_value4[3,2],  "pct_d_mass_wood:",p_value4[4,2],"wood_density:",p_value4[5,2], "P50:", p_value4[6,2], "TLP:",p_value4[7,2]) 
   
   p_value4<- print( p_value4[-c(2,3,4,5,6,7), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_extens_total) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<- lmer(log(Cap_extens_total) ~  log(d_mass_branch) +  pct_d_mass_bark  + wood_density +P50 + (1|species/GCUCode), data = Data1)
   summary(m5)
   check_collinearity(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   #R2_2 <- partR2(m5, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   #p_Ce_total<-forestplot( R2_2,# to create a figure with the forest plot of the best model of each Cap 
   #                       type = c( "BW", "Ests"),
   #                      line_size = 0.5,
   #                     text_size = 12,
   #                    point_size = 3)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_bark + wood_density + P50")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_bark + wood_density + P50")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],"pct_d_mass_bark:",p_value5[3,1], "wood_density:", p_value5[4,1],"P50:",p_value5[5,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],"pct_d_mass_bark:",p_value5[3,2],  "wood_density:",p_value5[4,2],"P50:",p_value5[5,2])
   p_value5<- print( p_value5[-c(2,3,4,5), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_extens_total) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_extens_total) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<-lmer(log(Cap_extens_total) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m6)
   check_collinearity(m6)
   Anova(m6, type=2)
   # check_model(m6)
   AIC(m6)
   r.squaredGLMM(m6)
   #R2_2 <- partR2(m6, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood+ wood_density + P50")
   
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood+ wood_density + P50")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] , "d_mass_branch:",p_value6[2,1],"pct_d_mass_leaves:",p_value6[3,1], "pct_d_mass_wood:",p_value6[4,1],  "wood_density:",p_value6[5,1],"P50:",p_value6[6,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2] ,"d_mass_branch:",p_value6[2,2],"pct_d_mass_leaves:",p_value6[3,2],  "pct_d_mass_wood:",p_value6[4,2], "wood_density:",p_value6[5,2], "P50:",p_value6[6,2])
   p_value6<- print( p_value6[-c(2,3,4,5,6), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model') 
   
   
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m4, m5, m6)
   mod.names <- c('d_mass_wood + d_mass_leaves + wood density + P50 + TLP',
                  'd_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density + P50 + TLP', 
                  'd_mass_wood  + pct_d_mass_bark + pct_d_mass_leaves  + wood_density + P50 + TLP', 
                  'd_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50 + TLP',
                  'd_mass_branch + pct_d_mass_bark + wood_density + P50',
                  'd_mass_branch + pct_d_mass_leaves + pct_d_mass_wood+ wood_density + P50')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando//Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for Cap_extens_total using FILTER.csv')
   #######----------Models tested for Cap_intens_total_DM USING filters p12 and sat point######### 
   #Complex model: lmer(log(Cap_intens_total_DM) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_intens_total_DM) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Cap_intens_total_DM) ~   log(d_mass_bark) + wood_density + P50  + (1|species/GCUCode), data = Data1) #model with all variables significance
   summary(m1)
   check_collinearity(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   #R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + wood_density + P50")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + wood_density + P50")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_bark:",p_value1[2,1], "wood_density:", p_value1[3,1],"P50:", p_value1[4,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2] ,"d_mass_bark:",p_value1[2,2], "wood_density:", p_value1[3,2],"P50:", p_value1[4,2])
   p_value1<- print(p_value1[-c(2,3,4), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model', nboot = 500, CI = 0.95)
   
   #Complex model: lmer(log(Cap_intens_total_DM) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_intens_total_DM) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   check_collinearity(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   #R2_2 <- partR2(m2, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density + P50")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density + P50")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_bark:", p_value2[3,1],"pct_d_mass_wood:", p_value2[4,1], "wood_density:", p_value2[5,1],"P50:", p_value2[6,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] , "d_mass_leaves:", p_value2[2,2],"pct_d_mass_bark:", p_value2[3,2],"pct_d_mass_wood:", p_value2[4,2], "wood_density:", p_value2[5,2],"P50:", p_value2[6,2])
   p_value2<- print( p_value2[-c(2,3,4,5,6), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_intens_total_DM) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Cap_intens_total_DM) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3)
   check_collinearity(m3)
   Anova(m3, type=2)  
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   #R2_2 <- partR2(m3, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + pct_d_mass_bark + pct_d_mass_leaves+ wood_density + P50")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + pct_d_mass_bark + pct_d_mass_leaves+ wood_density + P50")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1], "pct_d_mass_bark:",p_value3[3,1], "pct_d_mass_leaves:",p_value3[4,1], "wood_density",p_value3[5,1] , "P50:",p_value3[6,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2], "pct_d_mass_bark:" ,p_value3[3,2],"pct_d_mass_leaves:" ,p_value3[4,2], "wood_density",p_value3[5,2] , "P50:",p_value3[6,2])
   
   p_value3<- print( p_value3[-c(2,3,4,5,6), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
   
   
   
   
   
   #Complex model: lmer(log(Cap_intens_total_DM) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_intens_total_DM) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<-lmer(log(Cap_intens_total_DM) ~  log(d_mass_branch) +  pct_d_mass_bark  + wood_density +P50 + (1|species/GCUCode), data = Data1) #model with all variables significance
   summary(m5)
   check_collinearity(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   #R2_2 <- partR2(m5, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   #p_C_DM_total<-forestplot( R2_2,# to create a figure with the forest plot of the best model of each Cap 
   #                         type = c( "BW", "Ests"),
   #                        line_size = 0.5,
   #                       text_size = 12,
   #                      point_size = 3)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_bark + wood_density + P50")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_bark + wood_density + P50")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],  "pct_d_mass_bark:",p_value5[3,1],"wood_density:",p_value5[4,1], "P50:", p_value5[5,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],  "pct_d_mass_bark:",p_value5[3,2],"wood_density:",p_value5[4,2], "P50:", p_value5[5,2])
   
   p_value5<- print( p_value5[-c(2,3,4,5), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model')
   #Complex model: lmer(log(Cap_intens_total_DM) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<-lmer(log(Cap_intens_total_DM) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m6)
   check_collinearity(m6)
   Anova(m6, type=2)
   # check_model(m6)
   AIC(m6)
   r.squaredGLMM(m6)
   #R2_2 <- partR2(m6, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50")
   
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] ,"d_mass_branch:",p_value6[2,1],"pct_d_mass_bark:",p_value6[3,1],"pct_d_mass_leaves:",p_value6[4,1], "wood_density:",p_value6[5,1],"P50:",p_value6[6,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2],"d_mass_branch:",p_value6[2,2],  "pct_d_mass_bark:",p_value6[3,2],"pct_d_mass_leaves:",p_value6[4,1],"wood_density:",p_value6[5,2], "P50:",p_value6[6,2])
   p_value6<- print( p_value6[-c(2,3,4,5,6), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model') 
   
   
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m5, m6)
   mod.names <- c('d_mass_bark + wood_density + P50', 
                  'd_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density + P50', 
                  'd_mass_wood + pct_d_mass_bark + pct_d_mass_leaves+ wood_density + P50',
                  'd_mass_branch + pct_d_mass_bark + wood_density + P50',
                  'd_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando//Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for Cap_intens_total_DM. Using FILTER.csv') 
   
   #######---------Models tested for Cap_obs_intens_RWC using FILTERS p12 and sat point ############ 
   #Complex model: lmer(log(Cap_intens_total_RWC) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Cap_intens_total_RWC) ~ log(d_mass_wood)  + log(d_mass_bark)   + P50  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   check_collinearity(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   
   
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + d_mass_bark  + P50")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + d_mass_bark  + P50")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1], "d_mass_bark:", p_value1[3,1],"P50:", p_value1[4,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2], "d_mass_bark:", p_value1[3,2], "P50:", p_value1[4,2])
   p_value1<- print(p_value1[-c(2,3,4), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Cap_intens_total_RWC) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_intens_total_RWC) ~ log(d_mass_wood) + pct_d_mass_bark  + pct_d_mass_leaves +  wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_intens_total_RWC) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_intens_total_RWC) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_intens_total_RWC) ~  pct_d_mass_bark    +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   check_collinearity(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   #R2_2 <- partR2(m2, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   #p_C_RWC_total<-forestplot( R2_2,# to create a figure with the forest plot of the best model of each Cap 
   #                          type = c( "BW", "Ests"),
   #                         line_size = 0.5,
   #                        text_size = 12,
   #                       point_size = 3)
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "pct_d_mass_bark + P50")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "pct_d_mass_bark + P50")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "pct_d_mass_bark:", p_value2[2,1],"P50:", p_value2[3,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"pct_d_mass_bark:", p_value2[2,2],"P50:", p_value2[3,2])
   p_value2<- print( p_value2[-c(2,3), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_intens_total_RWC) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_intens_total_RWC) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Cap_intens_total_RWC) ~  pct_d_mass_leaves + pct_d_mass_wood  +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3)
   check_collinearity(m3)
   Anova(m3, type=2)
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   #R2_2 <- partR2(m3, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "pct_d_mass_leaves + pct_d_mass_wood  +P50")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "pct_d_mass_leaves + pct_d_mass_wood  +P50")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"pct_d_mass_leaves:", p_value3[2,1], "pct_d_mass_wood:",p_value3[3,1], "P50:",p_value3[4,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"pct_d_mass_leaves:", p_value3[2,2], "pct_d_mass_wood:" ,p_value3[3,2], "P50:",p_value3[4,2])
   
   p_value3<- print( p_value3[-c(2,3,4), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3)
   mod.names <- c('d_mass_wood + d_mass_bark  + P50',
                  'pct_d_mass_bark + P50', 
                  'pct_d_mass_leaves + pct_d_mass_wood  +P50')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando//Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for Cap_intens_total_RWC using FILTER.csv')
   
   #export data
   setwd("C:/Users/s.hernando//Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for cap__intens_total_RWC using FILTER.csv') 
   
   #######---------Models tested for Cap_obs_intens_leaf_area using FILTERS p12 and sat point#####
   
   #Complex model: lmer(log(Cap_intens_total_LA) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Cap_intens_total_LA) ~ log(d_mass_wood) + log(d_mass_leaves) + P50  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   check_collinearity(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   #R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   
   
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + d_mass_leaves + P50")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + d_mass_leaves + P50")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1], "d_mass_leaves:", p_value1[3,1], "P50:", p_value1[4,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2], "d_mass_leaves:", p_value1[3,2], "P50:", p_value1[4,2])
   p_value1<- print(p_value1[-c(2,3,4), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Cap_intens_total_LA) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_intens_total_LA) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood   + P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   check_collinearity(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   #R2_2 <- partR2(m2, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + P50")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + P50")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_bark:", p_value2[3,1],"pct_d_mass_wood:", p_value2[4,1],"P50:", p_value2[5,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_bark:", p_value2[3,2],"pct_d_mass_wood:", p_value2[4,2],"P50:", p_value2[5,2])
   p_value2<- print( p_value2[-c(2,3,4,5), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_intens_total_LA) ~ log(d_mass_wood) + pct_d_mass_bark  + pct_d_mass_leaves +  wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Cap_intens_total_LA) ~ log(d_mass_wood)  + pct_d_mass_leaves  +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3)
   check_collinearity(m3)
   Anova(m3, type=2)
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   #R2_2 <- partR2(m3, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood  + pct_d_mass_leaves + P50")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood  + pct_d_mass_leaves + P50")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1], "pct_d_mass_leaves:",p_value3[3,1], "P50:",p_value3[4,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2],  "pct_d_mass_leaves:",p_value3[3,2], "P50:",p_value3[4,2])
   
   p_value3<- print( p_value3[-c(2,3,4), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_intens_total_LA) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   
   m4<-lmer(log(Cap_intens_total_LA) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood  +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m4)
   Anova(m4, type=2) 
   # check_model(m4)
   check_collinearity(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   #R2_2 <- partR2(m4, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + P50")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + P50")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1],  "pct_d_mass_leaves:",p_value4[3,1],  "pct_d_mass_wood:",p_value4[4,1],"P50:",p_value4[5,1])
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "pct_d_mass_leaves:",p_value4[3,2],  "pct_d_mass_wood:",p_value4[4,2],"P50:",p_value4[5,2]) 
   
   p_value4<- print( p_value4[-c(2,3,4,5), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_intens_total_LA) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_intens_total_LA) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<- lmer(log(Cap_intens_total_LA) ~  log(d_mass_branch)  + pct_d_mass_wood  +P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m5)
   check_collinearity(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   #R2_2 <- partR2(m5, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   #p_C_LA_total<-forestplot( R2_2,# to create a figure with the forest plot of the best model of each Cap 
   #                         type = c( "BW", "Ests"),
   #                        line_size = 0.5,
   #                       text_size = 12,
   #                      point_size = 3)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch  + pct_d_mass_wood + P50")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch  + pct_d_mass_wood + P50")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],"pct_d_mass_wood:",p_value5[3,1], "P50:", p_value5[4,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],"pct_d_mass_wood:",p_value5[3,2],  "P50:",p_value5[4,2])
   p_value5<- print( p_value5[-c(2,3,4), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_intens_total_LA) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<-lmer(log(Cap_intens_total_LA) ~  log(d_mass_branch) + pct_d_mass_leaves  + P50 + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m6)
   check_collinearity(m6)
   Anova(m6, type=2)
   # check_model(m6)
   AIC(m6)
   r.squaredGLMM(m6)
   #R2_2 <- partR2(m6, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   #summary(R2_2)
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + P50")
   
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + P50")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] , "d_mass_branch:",p_value6[2,1],"pct_d_mass_leaves:",p_value6[3,1], "P50:",p_value6[4,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2] ,"d_mass_branch:",p_value6[2,2],"pct_d_mass_leaves:",p_value6[3,2],  "P50:",p_value6[4,2])
   p_value6<- print( p_value6[-c(2,3,4), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model') 
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m4, m5, m6)
   mod.names <- c('d_mass_wood + d_mass_leaves + P50',
                  'd_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + P50', 
                  'd_mass_wood  + pct_d_mass_leaves + P50', 
                  'd_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + P50',
                  'd_mass_branch  + pct_d_mass_wood + P50',
                  'd_mass_branch + pct_d_mass_leaves + P50')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   
   #export data
   setwd("C:/Users/s.hernando//Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for Cap_intens_total_LA. Using FILTER.csv')   
#######Figures to draw the best models forestplot together####
   library(patchwork)
   #measured capacitances
   p_C+ p_Ce + p_c_DM + p_c_RWC + p_c_LA + plot_layout(ncol = 2, nrow =3) 
   setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
   ggsave("forestplot of the best models_filter.pdf")  
   #estimated full dehydration capacitances Total.
   p_C_total+ p_Ce_total + p_C_DM_total + p_C_RWC_total + p_C_LA_total + plot_layout(ncol = 2, nrow =3) 
   setwd('C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots')
   ggsave("forestplot of the best models Total_filter.pdf") 
   
#####Models tested for Capacity. Not filter#####
   #Complex model: lmer(log(Capacity) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Capacity) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + d_mass_leaves + d_mass_bark + wood density")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + d_mass_leaves + d_mass_bark + wood density")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1], "d_mass_leaves:", p_value1[3,1],"pct_d_mass_bark:", p_value1[4,1],"wood_density:" , p_value1[5,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2], "d_mass_leaves:", p_value1[3,2],"pct_d_mass_bark:", p_value1[4,2], "wood_density:", p_value1[5,2])
   p_value1<- print(p_value1[-c(2,3,4,5), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Capacity) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Capacity) ~ log(d_mass_leaves)  + pct_d_mass_wood + wood_density  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   R2_2 <- partR2(m2, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   
  P_C<- forestplot( R2_2, 
               type = c( "BW", "Ests"),
               line_size = 0.5,
               text_size = 12,
               point_size = 3)
   
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + pct_d_mass_wood + wood_density")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + pct_d_mass_wood + wood_density")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_wood:", p_value2[3,1],"wood_density:", p_value2[4,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_wood:", p_value2[3,2],"wood_density:", p_value2[4,2])
   p_value2<- print( p_value2[-c(2,3,4), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Capacity) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Capacity) ~ log(d_mass_wood)  + pct_d_mass_leaves + wood_density+ (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3)
   Anova(m3, type=2)
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + pct_d_mass_leaves + wood_density")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + pct_d_mass_leaves + wood_density")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1],  "pct_d_mass_leaves:",p_value3[3,1] ,"wood_density" ,p_value3[4,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2], "pct_d_mass_leaves:" ,p_value3[3,2] , "wood_density",p_value3[4,2])
   
   p_value3<- print( p_value3[-c(2,3,4), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Capacity) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   
   m4<-lmer(log(Capacity) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m4)
   Anova(m4, type=2) 
   # check_model(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1],  "pct_d_mass_leaves:",p_value4[3,1],  "pct_d_mass_wood:",p_value4[4,1],"wood_density:",p_value4[5,1])
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "pct_d_mass_leaves:",p_value4[3,2],  "pct_d_mass_wood:",p_value4[4,2],"wood_density:",p_value4[5,2]) 
   
   p_value4<- print( p_value4[-c(2,3,4,5), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Capacity) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Capacity) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<-lmer(log(Capacity) ~  log(d_mass_branch) + pct_d_mass_bark  + wood_density  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_bark + wood_density")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_bark + wood_density")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],"pct_d_mass_bark:",p_value5[3,1],  "wood_density:",p_value5[4,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],"pct_d_mass_bark:",p_value5[3,2],  "wood_density:",p_value5[4,2])
   p_value5<- print( p_value5[-c(2,3,4), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Capacity) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<-lmer(log(Capacity) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m6)
   Anova(m6, type=2)
   AIC(m6)
   r.squaredGLMM(m6)
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density") 
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] ,"d_mass_branch:",p_value6[2,1], "pct_d_mass_leaves:",p_value6[3,1]," pct_d_mass_wood:",p_value6[4,1]," wood_density:",p_value6[5,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2],"d_mass_branch:",p_value6[2,2],  "pct_d_mass_leaves:",p_value6[3,2]," pct_d_mass_wood:" ,p_value6[4,2], "wood_density:",p_value6[5,2])
   p_value6<- print( p_value6[-c(2,3,4,5), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model') 
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m4, m5, m6)
   mod.names <- c('d_mass_wood + d_mass_leaves + d_mass_bark + wood density','d_mass_leaves + pct_d_mass_wood + wood_density', 
                  'd_mass_wood + pct_d_mass_leaves + wood_density', 
                  'd_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density',
                  'd_mass_branch + pct_d_mass_bark + wood_density',
                  'd_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for Capacity NOT FILTER.csv')
   
   #####------------------------------------Models tested for Cap_obs_extens NOT using filters#######
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Cap_obs_extens) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density +  (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   Anova(m1)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   
   forestplot( R2_2, 
               type = c( "BW", "Ests"),
               line_size = 0.5,
               text_size = 12,
               point_size = 3)
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + d_mass_leaves + d_mass_bark + wood_density")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + d_mass_leaves + d_mass_bark + wood_density")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1], "d_mass_leaves:", p_value1[3,1],"d_mass_bark:",p_value1[4,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2], "d_mass_leaves:", p_value1[3,2],"d_mass_bark:", p_value1[4,2], "wood_density:", p_value1[5,2])
   p_value1<- print(p_value1[-c(2,3,4,5), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   
   
   
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_obs_extens) ~ log(d_mass_leaves)  + pct_d_mass_wood + wood_density + (1|species/GCUCode), data = Data1)
   summary(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves  + pct_d_mass_wood + wood_density")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves  + pct_d_mass_wood + wood_density")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_wood:", p_value2[3,1],"wood_density:", p_value2[4,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_wood:", p_value2[3,2],"wood_density:", p_value2[4,2])
   p_value2<- print( p_value2[-c(2,3,4), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)','Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)     
   m3<-lmer(log(Cap_obs_extens) ~ log(d_mass_wood)  + pct_d_mass_leaves + wood_density  + (1|species/GCUCode), data = Data1)
   summary(m3)
   Anova(m3, type=2)
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood  + pct_d_mass_leaves + wood_density")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood  + pct_d_mass_leaves + wood_density")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1],  "pct_d_mass_leaves:", p_value3[3,1] ,  "wood_density:",p_value3[4,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2],  "pct_d_mass_leaves:",p_value3[3,2] , "wood_density:",p_value3[4,2])
   
   p_value3<- print( p_value3[-c(2,3,4), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)','Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model')                      
   
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density+P50 + TLP+ (1|species/GCUCode), data = Data1)
   m4<-lmer(log(Cap_obs_extens) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density  + (1|species/GCUCode), data = Data1)
   summary(m4)
   Anova(m4, type=2)
   # check_model(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1],  "pct_d_mass_leaves:",p_value4[3,1],  "pct_d_mass_wood:",p_value4[4,1],  "wood_density:",p_value4[5,1])
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "pct_d_mass_leaves:",p_value4[3,2],  "pct_d_mass_wood:",p_value4[4,2],  "wood_density:",p_value4[5,2]) 
   
   p_value4<- print( p_value4[-c(2,3,4,5), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)','Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model')
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_ branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1) 
   m5<-lmer(log(Cap_obs_extens) ~ log(d_mass_branch) + pct_d_mass_bark  + wood_density +  (1|species/GCUCode), data = Data1)#model with all variables significance     
   summary(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_bark  + wood_density")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_bark  + wood_density")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],  "pct_d_mass_bark:",p_value5[3,1],  "wood_density:",p_value5[4,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] , "d_mass_branch:",p_value5[2,2],  "pct_d_mass_bark:",p_value5[3,2],  "wood_density:",p_value5[4,2])
   p_value5<- print( p_value5[-c(2,3,4), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)','Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_extens) ~ log(d_mass_ branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<- lmer(log(Cap_obs_extens) ~  log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density  + (1|species/GCUCode), data = Data1)
   summary(m6)#model with all variables significance     
   Anova(m6, type=2)
   # check_model(m6)
   AIC(m6)
   r.squaredGLMM(m6)
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density")
   
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] ,"d_mass_branch:",p_value6[2,1],   "pct_d_mass_leaves:",p_value6[3,1], "pct_d_mass_wood:",p_value6[4,1], "wood_density:", p_value6[5,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2],"d_mass_branch:",p_value6[2,2],   "pct_d_mass_leaves:",p_value6[3,2], "pct_d_mass_wood:",p_value6[4,2], "wood_density:", p_value6[5,2])
   p_value6<- print( p_value6[-c(2,3,4,5), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model')
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3,m4,m5,m6)
   mod.names <- c('d_mass_wood + d_mass_leaves + d_mass_bark + wood_density', 'd_mass_leaves  + pct_d_mass_wood + wood_density', 'd_mass_wood  + pct_d_mass_leaves + wood_density',
                  'd_mass_bark + pct_d_mass_leaves + pct_d_mass_wood + wood_density',
                  'd_mass_branch + pct_d_mass_bark  + wood_density', 'd_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood_density')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for cap_observ extensiv NOT FILTER.csv')
   #######------------Models tested for Cap_obs_intens_dry_mass NOT using filters############ 
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Cap_obs_intens_dry_mass) ~  log(d_mass_leaves) + log(d_mass_bark) + wood_density  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + d_mass_bark + wood_density")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + d_mass_bark + wood_density")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_leaves:",p_value1[2,1], "d_mass_bark:", p_value1[3,1],"wood_density:", p_value1[4,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_leaves:",p_value1[2,2], "d_mass_bark:", p_value1[3,2],"wood_density:", p_value1[4,2])
   p_value1<- print(p_value1[-c(2,3,4), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_bark:", p_value2[3,1],"pct_d_mass_wood:", p_value2[4,1], "wood_density:", p_value2[5,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_bark:", p_value2[3,2],"pct_d_mass_wood:", p_value2[4,2], "wood_density:", p_value2[5,2])
   p_value2<- print( p_value2[-c(2,3,4,5), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3)
   Anova(m3, type=2)  
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + pct_d_mass_bark + pct_d_mass_leaves + wood density")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + pct_d_mass_bark + pct_d_mass_leaves + wood density")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1],  "pct_d_mass_bark:",p_value3[3,1] , "pct_d_mass_leaves:",p_value3[4,1],  "wood_density:",p_value3[5,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2],  "pct_d_mass_bark:",p_value3[3,2] , "pct_d_mass_leaves:",p_value3[4,2],  "wood_density:",p_value3[5,2])
   
   p_value3<- print( p_value3[-c(2,3,4,5), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m4<-lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_bark)  + wood_density + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m4)
   Anova(m4, type=2) 
   # check_model(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + wood density")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + wood density")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1], "wood_density:" ,p_value4[3,1] )
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "wood_density:",p_value4[3,2]) 
   
   p_value4<- print( p_value4[-c(2,3), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 
   
   
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<-lmer(log(Cap_obs_intens_dry_mass) ~  log(d_mass_branch) + pct_d_mass_bark  + wood_density  + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   R2_2 <- partR2(m5, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   
   forestplot( R2_2, 
               type = c( "BW", "Ests"),
               line_size = 0.5,
               text_size = 12,
               point_size = 3)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_bark + wood density")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_bark + wood density")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],  "pct_d_mass_bark:", p_value5[3,1],"wood_density:", p_value5[4,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],  "pct_d_mass_bark:",p_value5[3,2], "wood_density:",p_value5[4,2])
   p_value5<- print( p_value5[-c(2,3,4), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<-lmer(log(Cap_obs_intens_dry_mass) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m6)
   Anova(m6, type=2)
   # check_model(m6)
   AIC(m6)
   r.squaredGLMM(m6)
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood density")
   
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood density")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] ,"d_mass_branch:",p_value6[2,1],   "pct_d_mass_leaves:",p_value6[3,1], "pct_d_mass_wood:",p_value6[4,1], "wood_density:", p_value6[5,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2],"d_mass_branch:",p_value6[2,2],   "pct_d_mass_leaves:",p_value6[3,2], "pct_d_mass_wood:",p_value6[4,2], "wood_density:", p_value6[5,2])
   p_value6<- print( p_value6[-c(2,3,4,5), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model') 
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m4, m5, m6)
   mod.names <- c('d_mass_leaves + d_mass_bark + wood_density', 
                  'd_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + wood_density', 
                  'd_mass_wood + pct_d_mass_bark + pct_d_mass_leaves + wood density',
                  'd_mass_bark + wood density',
                  'd_mass_branch + pct_d_mass_bark + wood density','d_mass_branch + pct_d_mass_leaves + pct_d_mass_wood + wood density')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for cap_observ_intensiv_dry mass NOT FILTER.csv') 
   #######------------Models tested for Cap_obs_intens_RWC NOT using filters############ 
   
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
    m1<-lmer(log(Cap_obs_intens_RWC) ~  log(d_mass_bark) + TLP + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   
   forestplot( R2_2, 
               type = c( "BW", "Ests"),
               line_size = 0.5,
               text_size = 12,
               point_size = 3) 
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + TLP")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + TLP")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_bark:",p_value1[2,1],"TLP:" , p_value1[3,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_bark:",p_value1[2,2], "TLP:", p_value1[3,2])
   p_value1<- print(p_value1[-c(2,3), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood  + TLP+ (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + TLP")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + TLP")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_bark:", p_value2[3,1],"pct_d_mass_wood:", p_value2[4,1], "TLP:", p_value2[5,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_bark:", p_value2[3,2],"pct_d_mass_wood:", p_value2[4,2], "TLP:", p_value2[5,2])
   p_value2<- print( p_value2[-c(2,3,4,5), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m3<-lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves   + TLP+ (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m3)
   Anova(m3, type=2)  
   #check_model(m3)
   AIC(m3)
   r.squaredGLMM(m3)
   AIC_Rsq3<-AIC(m3)
   AIC_Rsq3<-merge(AIC_Rsq3, r.squaredGLMM(m3))
   AIC_Rsq3<- AIC_Rsq3%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood + pct_d_mass_bark + pct_d_mass_leaves + TLP")
   
   p_value3<-as.data.frame(rbind(summary(m3)$coefficients)) %>%
     select(!c('t value',  'Std. Error','df')) %>%
     mutate(model= "d_mass_wood + pct_d_mass_bark + pct_d_mass_leaves + TLP")
   p_value3$Coefficients<- paste("Intercept:",p_value3[1,1] ,"d_mass_wood:", p_value3[2,1],  "pct_d_mass_bark:",p_value3[3,1] , "pct_d_mass_leaves:",p_value3[4,1], "TLP:",p_value3[5,1])
   p_value3$p_values<- paste("Intercept:",p_value3[1,2] ,"d_mass_wood:", p_value3[2,2],  "pct_d_mass_bark:",p_value3[3,2] , "pct_d_mass_leaves:",p_value3[4,2], "TLP:",p_value3[5,2])
   
   p_value3<- print( p_value3[-c(2,3,4,5), ])
   rownames(p_value3)<- NULL
   p_value3<-p_value3%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq3<-merge(AIC_Rsq3,p_value3, all=TRUE, by='model') 
   
 
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<-lmer(log(Cap_obs_intens_RWC) ~  log(d_mass_branch) +  pct_d_mass_bark + TLP+ (1|species/GCUCode), data = Data1)
   summary(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_bark + TLP")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_bark + TLP")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],  "pct_d_mass_bark:",p_value5[3,1],  "TLP:",p_value5[4,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],  "pct_d_mass_bark:",p_value5[3,2],  "TLP:", p_value5[4,2])
   p_value5<- print( p_value5[-c(2,3,4), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<-lmer(log(Cap_obs_intens_RWC) ~ log(d_mass_branch) + pct_d_mass_leaves  + TLP+ (1|species/GCUCode), data = Data1) #model with all variables significance
   summary(m6)
   Anova(m6, type=2)
   # check_model(m6)
   AIC(m6)
   r.squaredGLMM(m6)
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + TLP")
   
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_leaves + TLP")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] ,"d_mass_branch:",p_value6[2,1],   "pct_d_mass_leaves:",p_value6[3,1],"TLP:",p_value6[4,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2],"d_mass_branch:",p_value6[2,2],   "pct_d_mass_leaves:",p_value6[3,2],"TLP:" ,p_value6[4,2])
   p_value6<- print( p_value6[-c(2,3,4), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model') 
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m3, m5, m6)
   mod.names <- c('d_mass_bark + TLP', 
                  'd_mass_leaves + pct_d_mass_bark + pct_d_mass_wood + TLP', 
                  'd_mass_wood + pct_d_mass_bark + pct_d_mass_leaves + TLP',
                  'd_mass_branch + pct_d_mass_bark + TLP','d_mass_branch + pct_d_mass_leaves + TLP')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq3)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for cap_observ_intensiv_RWC NOT FILTER.csv') 
   
   #######------------Models tested for Cap_obs_intens_leaf_area NOT using filters############   
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_wood) + log(d_mass_leaves) + log(d_mass_bark) + wood_density + P50 + TLP + (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_wood) + pct_d_mass_bark + pct_d_mass_leaves + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m1<-lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_wood)   + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m1)
   Anova(m1, type=2)
   #check_model(m1)
   AIC(m1)
   r.squaredGLMM(m1)
   R2_2 <- partR2(m1, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects 
   summary(R2_2)
   
   forestplot( R2_2, 
               type = c( "BW", "Ests"),
               line_size = 0.5,
               text_size = 12,
               point_size = 3) 
   AIC_Rsq1<-AIC(m1)
   AIC_Rsq1<-merge(AIC_Rsq1, r.squaredGLMM(m1))
   AIC_Rsq1<- AIC_Rsq1%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_wood")
   
   p_value1<-as.data.frame(rbind(summary(m1)$coefficients))%>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_wood")
   p_value1$Coefficients<- paste("Intercept:",p_value1[1,1] ,"d_mass_wood:",p_value1[2,1])
   p_value1$p_values<- paste("Intercept:",p_value1[1,2], "d_mass_wood:",p_value1[2,2])
   p_value1<- print(p_value1[-c(2), ])
   rownames(p_value1)<- NULL
   p_value1<-p_value1%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq1<- merge(AIC_Rsq1,p_value1, all=TRUE,by='model')
   
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_leaves) + pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m2<-lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_leaves)  + pct_d_mass_wood + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m2)
   
   Anova(m2, type=2)
   #check_model(m2)
   AIC(m2)
   r.squaredGLMM(m2)
   
   AIC_Rsq2<-AIC(m2)
   AIC_Rsq2<-merge(AIC_Rsq2, r.squaredGLMM(m2))
   AIC_Rsq2<- AIC_Rsq2%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_leaves+ pct_d_mass_wood")
   
   p_value2<-as.data.frame(rbind(summary(m2)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_leaves+ pct_d_mass_wood")
   p_value2$Coefficients<- paste("Intercept:",p_value2[1,1] , "d_mass_leaves:", p_value2[2,1],"pct_d_mass_wood:", p_value2[3,1])
   p_value2$p_values<- paste("Intercept:",p_value2[1,2] ,"d_mass_leaves:", p_value2[2,2],"pct_d_mass_wood:", p_value2[3,2])
   p_value2<- print( p_value2[-c(2,3), ])
   rownames(p_value2)<- NULL
   p_value2<-p_value2%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq2<-merge(AIC_Rsq2,p_value2, all=TRUE, by='model')
   
   
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m4<-lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_bark) + pct_d_mass_leaves + pct_d_mass_wood   + (1|species/GCUCode), data = Data1)#model with all variables significance
   summary(m4)
   Anova(m4, type=2) 
   # check_model(m4)
   AIC(m4)
   r.squaredGLMM(m4)
   AIC_Rsq4<-AIC(m4)
   AIC_Rsq4<-merge(AIC_Rsq4, r.squaredGLMM(m4))
   AIC_Rsq4<- AIC_Rsq4%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood")
   
   p_value4<-as.data.frame(rbind(summary(m4)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_bark + pct_d_mass_leaves + pct_d_mass_wood")
   p_value4$Coefficients<- paste("Intercept:",p_value4[1,1] ,"d_mass_bark:",p_value4[2,1],  "pct_d_mass_leaves:",p_value4[3,1], "pct_d_mass_wood:",p_value4[4,1])
   p_value4$p_values<- paste("Intercept:",p_value4[1,2] ,"d_mass_bark:",p_value4[2,2],  "pct_d_mass_leaves:",p_value4[3,2], "pct_d_mass_wood:",p_value4[4,2]) 
   
   p_value4<- print( p_value4[-c(2,3,4), ])
   rownames(p_value4)<- NULL
   p_value4<-p_value4%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq4<-merge(AIC_Rsq4,p_value4, all=TRUE, by='model') 
   
   
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~  log(d_mass_branch) +  pct_d_mass_bark + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~ log(d_mass_branch) + pct_d_mass_leaves + pct_d_mass_wood + wood_density +P50 + TLP+ (1|species/GCUCode), data = Data1)
   m5<-lmer(log(Cap_obs_intens_leaf_area) ~  log(d_mass_branch) + pct_d_mass_wood  + (1|species/GCUCode), data = Data1)
   summary(m5)
   Anova(m5, type=2)
   # check_model(m5)
   AIC(m5)
   r.squaredGLMM(m5)
   AIC_Rsq5<-AIC(m5)
   AIC_Rsq5<-merge(AIC_Rsq5, r.squaredGLMM(m5))
   AIC_Rsq5<- AIC_Rsq5%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch + pct_d_mass_wood")
   
   p_value5<-as.data.frame(rbind(summary(m5)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch + pct_d_mass_wood")
   p_value5$Coefficients<- paste("Intercept:",p_value5[1,1] , "d_mass_branch:",p_value5[2,1],  "pct_d_mass_wood:",p_value5[3,1])
   p_value5$p_values<- paste("Intercept:",p_value5[1,2] ,"d_mass_branch:",p_value5[2,2],  "pct_d_mass_wood:",p_value5[3,2])
   p_value5<- print( p_value5[-c(2,3), ])
   rownames(p_value5)<- NULL
   p_value5<-p_value5%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   AIC_Rsq5<-merge(AIC_Rsq5,p_value5, all=TRUE, by='model')
   
   
   #Complex model: lmer(log(Cap_obs_intens_leaf_area) ~  log(d_mass_branch) + pct_d_mass_bark + pct_d_mass_leaves + wood_density + P50 + TLP+ (1|species/GCUCode), data = Data1)
   m6<-lmer(log(Cap_obs_intens_leaf_area) ~  log(d_mass_branch)   + (1|species/GCUCode), data = Data1) #model with all variables significance
   summary(m6)
   Anova(m6, type=2)
   # check_model(m6)
   AIC(m6)
   r.squaredGLMM(m6)
   AIC_Rsq6<-AIC(m6)
   AIC_Rsq6<-merge(AIC_Rsq6, r.squaredGLMM(m6))
   AIC_Rsq6<- AIC_Rsq6%>%
     rename(AIC= x)%>%
     mutate(model= "d_mass_branch")
   
   p_value6<-as.data.frame(rbind(summary(m6)$coefficients)) %>%
     select(!c('t value', 'Std. Error','df')) %>%
     mutate(model= "d_mass_branch")
   p_value6$Coefficients<- paste("Intercept:",p_value6[1,1] ,"d_mass_branch:",p_value6[2,1])
   p_value6$p_values<- paste("Intercept:",p_value6[1,2],"d_mass_branch:",p_value6[2,2])
   p_value6<- print( p_value6[-c(2), ])
   rownames(p_value6)<- NULL
   p_value6<-p_value6%>%
     select(!c('Pr(>|t|)', 'Estimate'))
   
   AIC_Rsq6<-merge(AIC_Rsq6,p_value6, all=TRUE, by='model') 
   
   #generate delta AIC with AIC datas 
   library(AICcmodavg)
   models <- list(m1, m2, m4, m5, m6)
   mod.names <- c('d_mass_wood', 
                  'd_mass_leaves+ pct_d_mass_wood', 
                  'd_mass_bark + pct_d_mass_leaves + pct_d_mass_wood',
                  'd_mass_branch + pct_d_mass_wood',
                  'd_mass_branch')
   AIC<-aictab(cand.set = models, modnames = mod.names)
   AIC<-AIC%>%
     rename(model=Modnames)
   
   #merge all models to create a table
   AIC_Rsq_tot<-rbind(AIC_Rsq1, AIC_Rsq2)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq4)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq5)
   AIC_Rsq_tot<-rbind(AIC_Rsq_tot,AIC_Rsq6)
   
   
   AIC_Rsq_tot<-merge(AIC_Rsq_tot,AIC, by='model', all= TRUE) 
   #export data
   setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines")
   write_csv2(AIC_Rsq_tot, file='AIC R-squared and p-values for cap_observ_intensiv_LA NOT FILTER.csv')  
 
