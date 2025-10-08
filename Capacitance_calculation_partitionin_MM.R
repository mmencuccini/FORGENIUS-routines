# FILTERS AT LINES 509 (inside caPacitance) AND 801-2 (inside CREATE FINAL)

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
library(ggpubr) # gives regression line equation, r2 and other details
library(remef)
library(AICcmodavg)
library(partR2)

meanNA   <- function(x) mean(x, na.rm=TRUE)
meanNAN  <- function(x) mean(na.omit(x))
sdNA     <- function(x) sqrt(var(x,na.rm=TRUE))
varNA    <- function(x) var(x,na.rm=TRUE)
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

My_Theme = theme(
  axis.title.x = element_text(size=rel(1.5)),
  axis.text.x = element_text(size=rel(2)),
  axis.title.y = element_text(size=rel(1.5)),
  axis.text.y = element_text(size=rel(2)),
  title = element_text(size=rel(1.5)))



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

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/CAP")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/CAP', substring(all_dirs, first = 3), sep='/')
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

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/CV")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_data/CV', all_dirs, sep='/')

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

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/HV")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/HV', all_dirs, sep='/')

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

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/SLA")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_data/SLA', substring(all_dirs, first = 3), sep='/')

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

setwd("D:/Dropbox/WP2/DATA/2-Curated_data/TLP")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_data/TLP', all_dirs, sep='/')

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

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/WD")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/WD', substring(all_dirs, first = 3), sep='/')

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

setwd("D:/Dropbox/WP2/DATA/2-Curated_data/PV")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_data/PV', all_dirs, sep='/')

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


setwd("D:/Dropbox/WP2/DATA/2-Curated_data/Gmin")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_data/Gmin', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 


Gmin_Pn <- openxlsx::read.xlsx(all_file_names[1], sheet = "Populus_nigra")
Gmin_Pn <- Gmin_Pn  %>%
  mutate(SLA_Wood = as.numeric(SLA))  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood))  %>%
  mutate(SLA_Wood = as.numeric(LMA))  %>%
  mutate(SLA_Wood = as.numeric(gminSlope))

Gmin_Pp <- openxlsx::read.xlsx(all_file_names[1], sheet = "Pinus_pinaster")
Gmin_Pp <- Gmin_Pp  %>%
  mutate(SLA_Wood = as.numeric(SLA))  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood))  %>%
  mutate(SLA_Wood = as.numeric(LMA))  %>%
  mutate(SLA_Wood = as.numeric(gminSlope))

Gmin <- dplyr::full_join(Gmin_Pn, Gmin_Pp) %>% 
  distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
  drop_na(GCUCode)

Gmin_Fs <- openxlsx::read.xlsx(all_file_names[1], sheet = "Fagus_sylvatica")
Gmin_Fs <- Gmin_Fs %>%
  mutate(SLA_Wood = as.numeric(SLA))  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood))  %>%
  mutate(SLA_Wood = as.numeric(LMA))  %>%
  mutate(SLA_Wood = as.numeric(gminSlope))

Gmin <- dplyr::full_join(Gmin, Gmin_Fs) %>% 
  distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
  drop_na(GCUCode)

Gmin_Ps <- openxlsx::read.xlsx(all_file_names[1], sheet = "Pinus_sylvestris")
Gmin_Ps <- Gmin_Ps  %>%
  mutate(SLA_Wood = as.numeric(SLA))  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood))  %>%
  mutate(SLA_Wood = as.numeric(LMA))  %>%
  mutate(SLA_Wood = as.numeric(gminSlope))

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
  filter(water_pot > 1) %>%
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
 
####### c) upscaling and merge into data_CAP_analysis ####

data_CAP_analysis <- full_join(dryweights, capacitance)


data_CAP_analysis <- left_join(data_CAP_analysis, partitioning, 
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
  select(!c('id', 'site', 'individual'))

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
  mutate(SLAwood_from_Gmin  = SLA_Wood) %>%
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
data_CAP_analysis <- data_CAP_analysis %>%
  group_by(species, GCUCode, TreeCode) %>%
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
  
#   (4 * exp(slope/25 * (P12 - P50)) * slope)/(1 + exp(slope/25 * (P12 - P50)))^2
# }


# formula in notebook. Slope is given as positive in y_intercept, but error cancels out in Pentry.
# data_CAP_analysis <- data_CAP_analysis %>% 
#   mutate(slope_P12 = dSigmoid(., slope, P50, P12)) %>% 
#   mutate(y_intecpt = 12 - P12  * slope_P12 ) %>% 
#   mutate(Pentry = (-1) * y_intecpt / slope) 

# _____________________________________________________________________________________
# choose whether to filter WP values that are > P12 or > Pentry (closer to P0) or < P12.
# remember that filter() filters in, i.e., > P12 retains points higher than P12 (which is negative)
# filtering < P12 is used to look at second part of the curve
# a good rational as to why to choose Pentry calculated in this way (slope at P12 projected on X, is given
# in Rosner et al 2019 Figure 2, PLC is much faster than % relative water loss)

data_CAP_analysis <- data_CAP_analysis %>%
  group_by(country, species, GCUCode, TreeCode )%>%
  filter( WP < P12)
# _____________________________________________________________________________________



# estimates water potential at P99 for total capacitance

dSigmoid_99 <- function(df, slope, P50) {
  P50 - 25 / slope * log(99)
}

data_CAP_analysis <- data_CAP_analysis %>%
  group_by(species, GCUCode, TreeCode )%>%
  mutate(WP_99 = dSigmoid_99(., slope, P50))

# _____________________________________________________________________________________
# USE THESE LINES ONLY TO LOOK AT SECOND PART OF THE CURVE (BELOW P12)
data_CAP_analysis<- data_CAP_analysis %>%
  group_by(species, GCUCode, TreeCode )%>%
  mutate(Capacity_tot = (first(weight)- d_mass_branch) ) %>% # subtracts dry weight
  mutate(Cap_obs_extens_tot = Capacity_tot / (first(WP) - WP_99) ) %>% # subtracts first WP after P12
  mutate(Cap_obs_extens_tot = ifelse(Cap_obs_extens_tot < 0, NA, Cap_obs_extens_tot))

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
  #Calculate observed separate components capacitance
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
  
  data_CAP_analysis<- data_CAP_analysis %>% #Calculate observed whole branch capacitance/dry mass
  group_by(species, GCUCode, TreeCode) %>%
  mutate(Cap_obs_intens_dry_mass = Cap_obs_extens / d_mass_branch)
  
data_CAP_analysis<- data_CAP_analysis %>% #Calculate observed whole branch capacitance/RWC
  group_by(species, GCUCode, TreeCode) %>%
  mutate(Cap_obs_intens_RWC = Cap_obs_extens / (s_mass_branch - d_mass_branch) ) 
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


final <- data_CAP_analysis %>%
  group_by(country, species, GCUCode, TreeCode) %>%
  select(!water.loss) %>% 
  summarise(across(where(is.numeric), 
                   meanNA, .names = '{col}')) 

pippo <- data_CAP_analysis %>%
  group_by(country, species, GCUCode, TreeCode) %>%
  summarise(water.loss = maxNA(water.loss))

final <- full_join(final, pippo)

final <- full_join(final, Gmin)


# first two GCU with slightly different protocol
# final <- final %>% filter(!c(GCUCode=='ESP00072' |GCUCode=='ESP00073'))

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
  ggplot(aes(x=Cap_observ_wh_branch, 
             y=Cap_estim_whole_branch_dry_mass))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 0.8, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 0.6, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_observ_wh_branch_wd, 
             y=Cap_mass_wood))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 0.8, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 0.6, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_observ_wh_branch_bk, 
             y=Cap_mass_bark))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 0.8, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 0.6, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_observ_wh_branch_lv, 
             y=Cap_mass_leaves))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1) +
  stat_regline_equation(label.y = 0.8, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 0.6, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

final %>% #Plot to see the slope
  ggplot(aes(x=Cap_observ_wh_branch, 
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


####### EXPORT DATA by Tree  ####

# this will need changing in new version of dplyr,
# as in, "{.col}_{.fn}"

export1 <-  final %>%
  group_by(species, GCUCode, TreeCode) %>%
  select(TLP, P50, gminSlope, Cap_obs_intens_RWC, Wood_HV, SLA_from_HV, wood_density ) 

setwd("D:/Dropbox/WP2/Data/")
write.csv(export1, file='export_Marjana_byTree.csv')


setwd("D:/Dropbox/WP2/R routines/output")
write.csv(TimeExpdata, file='TimeExpdata.csv')


####### EXPORT DATA by GCU  ####

export2 <- final %>%
  group_by(species, GCUCode) %>%
  select(TLP, P50, gminSlope, Cap_obs_intens_RWC, Wood_HV, SLA_from_HV, wood_density
  ) %>%
  summarise(across(
    where(is.numeric),
    list(mn = meanNA, CI = varNA ),
    .names = '{col}_{fn}'))


setwd("D:/Dropbox/WP2/DATA")
write.csv(export2, file='export_Marjana_byGCU.csv')


####### EXPORT DATA by species ####

export3 <- final %>%
  group_by(species) %>%
  select(TLP, P50, gminSlope, Cap_obs_intens_RWC, Wood_HV, SLA_from_HV, wood_density
  ) %>%
  summarise(across(
    where(is.numeric),
    list(mn = meanNA, CI = varNA ),
    .names = '{col}_{fn}'))


setwd("D:/Dropbox/WP2/DATA")
write.csv(export3, file='export_Marjana_byspecies.csv')

####### EXPORT ALL ####
#library(xlsx)
library(openxlsx)
library(readxl)
write.xlsx(as.data.frame(export1), file="Synthesis_CAP.xlsx", sheetName="Individual", row.names=FALSE)
write.xlsx(as.data.frame(export2), file="Synthesis_CAP.xlsx", sheetName="GCU", append=TRUE, row.names=FALSE)
write.xlsx(as.data.frame(export3), file="Synthesis_CAP.xlsx", sheetName="Species", append=TRUE, row.names=FALSE)


######## Boxplots #####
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

######## Linear model regressions capacitance#####
#All species. Linear regression Dry basis method
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch_dry_mass, data_CAP_analysis)
summary(p)
#All species. Linear regression RWC method
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch_RWC, data_CAP_analysis)
summary(p)
#Fagus sylvatica. Linear regression Dry basis method 
p<- lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch_dry_mass, data= data_CAP_analysis,
       subset= species == 'Fagus sylvatica')
summary(p)

#Fagus sylvatica. Linear regression RWC method
       p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch_RWC, data= data_CAP_analysis,
              subset= species == 'Fagus sylvatica')
     
summary(p)
#Pinus sylvestris. Linear regression Dry basis method 
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch_dry_mass, data_CAP_analysis,
     subset= species == 'Pinus sylvestris')
summary(p)
#Pinus sylvestris. Linear regression RWC method
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch_RWC, data_CAP_analysis,
      subset= species == 'Pinus sylvestris')
summary(p)

#Pinus pinaster. Linear regression Dry basis method 
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch_dry_mass, data_CAP_analysis,
      subset= species == 'Pinus pinaster')
summary(p)

#Pinus pinaster. Linear regression RWC method
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch_RWC, data_CAP_analysis,
      subset= species == 'Pinus pinaster')
summary(p)

#Populus nigra. Linear regression Dry basis method 
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch_dry_mass, data_CAP_analysis,
      subset= species == 'Populus nigra')
summary(p)

#Populus nigra. Linear regression RWC method
p<-lm(Cap_observ_whole_branch ~ Cap_estim_whole_branch_RWC, data_CAP_analysis,
      subset= species == 'Populus nigra')
summary(p)

######## Geom point. Capacitance whole branch observed vs estimated #####
#All Species 
{  
  p1<-data_CAP_analysis%>%
    ggplot() + geom_point(aes(x=Cap_observ_whole_branch, 
                              y=Cap_estim_whole_branch_dry_mass,
                              color=species,
                              shape = species),
                          size=4)  + labs(title = "Capacitance observed vs estimated  dry basis. All species ") +
    xlab('Capacitance observed (1/MPA)') +
    ylab(' Capacitance estimated dry basis (1/MPA)')
p2<-data_CAP_analysis%>%
  ggplot() + geom_point(aes(x=Cap_observ_whole_branch, 
                             y=Cap_estim_whole_branch_RWC,
                             color=species,
                             shape = species),
                         size=4)  + labs(title = "Capacitance observed vs estimated  RWC method. All species ") +
  xlab('Capacitance observed (1/MPA)') +
  ylab(' Capacitance estimated RWC method RWC/ΔΨ (1/MPA)')
plot(p2)
g<- grid.arrange(p1, p2)

setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
ggsave("Capacitance whole branch observed vs estimated. All species.pdf", g)
}
#Fagus sylvatica
{p1<-data_CAP_analysis%>%
    filter(species=='Fagus sylvatica')%>% 
    ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch_dry_mass)) + geom_point() + labs(title = "Capacitance observed vs estimated dry basis F. sylvatica") +
    xlab('Capacitance observed dry basis(1/MPA)') +
    ylab(' Capacitance estimated dry basis(1/MPA)')
  plot (p1)
  p2<-data_CAP_analysis%>%
    filter(species=='Fagus sylvatica')%>%
    ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch_RWC)) + geom_point() + labs(title = "Capacitance observed vs estimated RWC method F. sylvatica ") +
    xlab('Capacitance observed RWC method RWC/ΔΨ(1/MPA)') +
    ylab(' Capacitance estimated RWC method RWC/ΔΨ (1/MPA)')
  g<- grid.arrange(p1, p2)
  
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Capacitance whole branch observed vs estimated F. sylvatica.pdf", g)
}
#Pinus sylvestris
{p1<-data_CAP_analysis%>%
    filter(species=='Pinus sylvestris')%>% 
    ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch_dry_mass)) + geom_point() + labs(title = "Capacitance regresion  dry basis P. sylvestris") +
    xlab('Capacitance observed dry basis(1/MPA)') +
    ylab(' Capacitance estimated dry basis(1/MPA)')
  p2<-data_CAP_analysis%>%
    filter(species=='Pinus sylvestris')%>%
    ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch_RWC)) + geom_point() + labs(title = "Capacitance regresion  RWC method P. sylvestris") +
    xlab('Capacitance observed RWC method RWC/ΔΨ(1/MPA)') +
    ylab(' Capacitance estimated RWC method RWC/ΔΨ (1/MPA)')
  g<- grid.arrange(p1, p2)
  
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Capacitance whole branch observed vs estimated P. sylvestris.pdf", g)
}
# Pinus pinaster
{p1<-data_CAP_analysis%>%
    filter(species=='Pinus pinaster')%>% 
    ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch_dry_mass)) + geom_point() + labs(title = "Capacitance observed vs estimated  dry basis P. pinaster") +
    xlab('Capacitance observed dry basis(1/MPA)') +
    ylab(' Capacitance estimated dry basis(1/MPA)')
  p2<-data_CAP_analysis%>%
    filter(species=='Pinus pinaster')%>%
    ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch_RWC)) + geom_point() + labs(title = "Capacitance observed vs estimated RWC method P. pinaster") +
    xlab('Capacitance observed RWC method RWC/ΔΨ(1/MPA)') +
    ylab(' Capacitance estimated RWC method RWC/ΔΨ (1/MPA)')
  g<- grid.arrange(p1, p2)
  
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Capacitance whole branch observed vs estimated P. pinaster.pdf", g)
}

#  Populus nigra
{p1<-data_CAP_analysis%>%
    filter(species=='Populus nigra')%>% 
    ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch_dry_mass)) + geom_point() + labs(title = "Capacitance observed vs estimated  dry basis P. nigra") +
    xlab('Capacitance observed dry basis(1/MPA)') +
    ylab(' Capacitance estimated dry basis(1/MPA)')
  p2<-data_CAP_analysis%>%
    filter(species=='Populus nigra')%>%
    ggplot(., aes(Cap_observ_whole_branch, Cap_estim_whole_branch_RWC)) + geom_point() + labs(title = "Capacitance observed vs estimated RWC method P. nigra") +
    xlab('Capacitance observed RWC method RWC/ΔΨ(1/MPA)') +
    ylab(' Capacitance estimated RWC method RWC/ΔΨ (1/MPA)')
  g<- grid.arrange(p1, p2)
  
  setwd("C:/Users/s.hernando/Dropbox/S/WP2/R routines/Rplots")
  ggsave("Capacitance whole branch observed vs estimated P. nigra.pdf", g)
}

######## Check on whether saturation was reached in segments ####

#Calculate the saturated whole branch estimated to compare with the whole branch saturated observed


final %>% #Plot to see the slope
  ggplot(aes(x = s_mass_branch, 
             y = s_whole_branch_estim))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1)  +
  stat_regline_equation(label.y = 800, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 600, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))


#Plot to see the slope; can also look at wood or bark
final %>% 
  ggplot(aes(x = s_mass_branch, 
             y = s_mass_leaves_estim))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1)  +
  stat_regline_equation(label.y = 800, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 600, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))




######## linear mixed models of basic scaling of capacitance with branch size ####


Data <- final %>% 
  # ungrouping important, otherwise the scaling is done by group, not globally
  # global scaling only important to reduce corr between intercept and slope, not essential
  ungroup() %>% 
  mutate(scld_lg_d_mass_br = scale(log(d_mass_branch), center = TRUE, scale = FALSE)) %>% 
  mutate(scld_lg_s_mass_br = scale(scale(log(s_mass_branch), center = TRUE, scale = FALSE))) %>% 
  mutate(scld_lg_water_mass_br=scale(log(s_water_mass_brch), center = TRUE, scale = FALSE)
  ) %>% 
  mutate(log_Cap_obs_extens_tot = log(Cap_obs_extens_tot),
         log_d_mass_branch = log(d_mass_branch)) %>% 
  drop_na(log_Cap_obs_extens_tot, log_d_mass_branch, 
          P50, TLP, slope, wood_density, 
          species, GCUCode)


# lmer using final on Cap_obs_extens
{

  
  
  # scaling definitely improves performance and avoids correlations among fixed / random effects
  # scaling slope close to 0.67
  m0 <- lmer(log(Cap_obs_extens) ~ log(d_mass_branch) + wood_density + (1|species/GCUCode), data = Data)
  
  summary(m0) 
  anova(m0)
  ranova(m0)
  AIC(m0)
  r.squaredGLMM(m0)
  check_model(m0)


  # scaling slope = 0.81
  m1 <-lmer(log(Cap_obs_extens) ~ scld_lg_d_mass_br + (1|species/GCUCode), data = Data)
  
  summary(m1)
  anova(m1) 
  ranova(m1) 
  AIC(m1)
  r.squaredGLMM(m1)
  check_model(m1)

  # best model, but scaling (0.87) still lower than 1.00 (worth trying with brms?)
  m2 <- lmer(log(Cap_obs_extens) ~ scld_lg_water_mass_br  + (1|species/GCUCode), data = Data)
  
  summary(m2)
  AIC(m2)
  anova(m2)
  ranova(m2)
  r.squaredGLMM(m2)
  check_model(m2)

  # a bit better, not sure it is worth the hassle
  m3 <- lmer(log(Cap_obs_extens) ~ scld_lg_water_mass_br  + 
               (1 +scld_lg_water_mass_br|species/GCUCode), data = Data)
  
  summary(m3)
  AIC(m3)
  anova(m3)
  ranova(m3)
  r.squaredGLMM(m3)
  check_model(m3)
  
  # a bit better, not sure it is worth the hassle
  m4 <- lmer(log(s_water_mass_brch) ~ scld_lg_d_mass_br + wood_density +
               (1|species/GCUCode), data = Data)
  
  summary(m4)
  AIC(m4)
  anova(m4)
  ranova(m4)
  r.squaredGLMM(m4)
  check_model(m4)
  
  m5 <- lmer(log(Cap_obs_extens) ~ log(d_mass_leaves) + log(d_mass_wood) + log(d_mass_bark) + 
               (1|species/GCUCode), data = Data)
  
  summary(m5) 
  anova(m5)
  ranova(m5)
  AIC(m5)
  r.squaredGLMM(m5)
  check_model(m5)
  
  
  # this code for ggplot plots of random effects
  
  m0 <- lmer(log(Cap_obs_extens) ~ log(s_water_mass_brch) + (1|species/GCUCode), 
             na.action = na.omit, data = final)
  
  
  # get the prediction for the fixed effects
  fit <- m0@frame %>% 
    rename(Cap = "log(Cap_obs_extens)",
           log_mass_brch = "log(s_water_mass_brch)") %>% 
    mutate(s_water_mass_brch  = exp(log_mass_brch) ) %>%
    mutate(fxd_mass_mn = predict(m0, newdata = ., re.form = NA) ) %>% 
    mutate(spp_mass_mn = predict(m0, newdata = ., re.form = ~ 1|species) )
  

  
  
  # plots of Cap against individual variables
  fit %>% 
    ggplot(aes(group = species,
               col = species)) +
    geom_point(aes(x = log_mass_brch,
                   y = Cap)) +
    geom_line(aes(x = log_mass_brch,
                  y = fxd_mass_mn),
              size=0.8, show.legend = FALSE,
              col = 'black') +
    geom_line(aes(x = log_mass_brch,
                  y = spp_mass_mn),
              linewidth=0.8, show.legend = FALSE) +
    labs(x = "wood mass",
         y = "whole branch capacitance",
         title = "Extensive definition") +
    # annotate("text", x=1, y=2, label= "R2 = 0.46") +
    theme_classic() +
    My_Theme
  

  
}



# lmer using final on Cap_obs_extens_2
{
  
  # scaling definitely improves performance and avoids correlations among fixed / random effects
  # scaling slope close to 0.67
  m0 <- lmer(log(Cap_obs_extens_tot) ~ log(d_mass_branch) + 
               wood_density + P50 + TLP + slope +
               (1|species/GCUCode), data = Data)
  
  summary(m0) 
  anova(m0)
  ranova(m0)
  AIC(m0)
  r.squaredGLMM(m0)
  check_model(m0)
  
  
  # scaling slope = 0.81
  m1 <-lmer(log(Cap_obs_extens_tot) ~ scld_lg_d_mass_br + 
              wood_density + P50 + TLP + 
              (1|species/GCUCode), data = Data)
  
  summary(m1)
  anova(m1) 
  ranova(m1) 
  AIC(m1)
  r.squaredGLMM(m1)
  check_model(m1)
  
  # best model, but scaling (0.87) still lower than 1.00 (worth trying with brms?)
  m2 <- lmer(log(Cap_obs_extens_tot) ~ scld_lg_water_mass_br  + 
               wood_density + P50 + TLP + 
               (1|species/GCUCode), data = Data)
  
  summary(m2)
  AIC(m2)
  anova(m2)
  ranova(m2)
  r.squaredGLMM(m2)
  check_model(m2)
  
  # a bit better, not sure it is worth the hassle
  m3 <- lmer(log(Cap_obs_extens_tot) ~ scld_lg_water_mass_br  + 
               (1 +scld_lg_water_mass_br|species/GCUCode), data = Data)
  
  summary(m3)
  AIC(m3)
  anova(m3)
  ranova(m3)
  r.squaredGLMM(m3)
  check_model(m3)
  
  
  # this code for ggplot plots of random effects
  
  m0 <- lmer(log_Cap_obs_extens_tot ~ log_d_mass_branch + 
               P50 + TLP + 
               slope + wood_density +
               (1|species/GCUCode), 
             na.action = na.omit, data = Data)
  
  
  # get the prediction for the fixed effects
  fit_mass <- m0@frame %>% 
    mutate(y_partial_mass = remef(m0, fix = c(effect_labels(m0)[3], effect_labels(m0)[4],
                                              effect_labels(m0)[5], effect_labels(m0)[6]),
                                  ran = list(species = c("(Intercept)"), 'GCUCode:species' = c("(Intercept)") ),
                                  keep.intercept = TRUE) ) %>%
    mutate(P50 = meanNA(P50) ) %>% 
    mutate(TLP = meanNA(TLP) ) %>% 
    mutate(slope = meanNA(slope) ) %>% 
    mutate(wood_density = meanNA(wood_density) ) %>% 
    mutate(fxd_mass_mn = predict(m0, newdata = ., re.form =  ~ 0 )) %>% 
    mutate(GCU_mass_mn = predict(m0, newdata = ., re.form = ~ 1|species/GCUCode) )%>% 
    mutate(spp_mass_mn = predict(m0, newdata = ., re.form = ~ 1|species) )
  
  
  
  # plots of Cap against mass
  fit_mass %>% 
    ggplot(aes(group = GCUCode,
               col = species)) +
    geom_point(aes(x = log_d_mass_branch,
                   y = y_partial_mass)) +
    geom_line(aes(x = log_d_mass_branch,
                  y = fxd_mass_mn),
              size=0.8, show.legend = FALSE,
              col = 'black') +
    # geom_line(aes(x = log_d_mass_branch,
    #               y = GCU_mass_mn),
    #           linewidth=0.4, show.legend = FALSE) +
    # geom_line(aes(x = log_d_mass_branch,
    #               y = spp_mass_mn),
    #           linewidth=1.8, show.legend = FALSE) +
    labs(x = "wood mass",
         y = "whole branch capacitance",
         title = "Extensive definition") +
    # annotate("text", x=1, y=2, label= "R2 = 0.46") +
    xlim(1,6) +
    ylim(1,6) +
    theme_classic() +
    My_Theme
  
  # get the prediction for the fixed effects
  fit_slope <- m0@frame %>% 
    mutate(y_partial_slope = remef(m0, fix = c(effect_labels(m0)[2], effect_labels(m0)[3],
                                               effect_labels(m0)[4], effect_labels(m0)[6]),
                                   ran = list(species = c("(Intercept)"), 'GCUCode:species' = c("(Intercept)") ),
                                   keep.intercept = TRUE) ) %>%
    mutate(P50 = 0 ) %>% 
    mutate(TLP = 0 ) %>% 
    mutate(log_d_mass_branch = 0 ) %>% 
    mutate(wood_density = meanNA(wood_density) ) %>% 
    mutate(fxd_mass_mn = predict(m0, newdata = ., re.form =  ~ 0 )) %>% 
    mutate(GCU_mass_mn = predict(m0, newdata = ., re.form = ~ 1|species/GCUCode) )%>% 
    mutate(spp_mass_mn = predict(m0, newdata = ., re.form = ~ 1|species) )
  
  # plots of Cap against slope
  fit_slope %>% 
    ggplot(aes(group = GCUCode,
               col = species)) +
    geom_point(aes(x = slope,
                   y = y_partial_slope)) +
    geom_line(aes(x = slope,
                  y = fxd_mass_mn),
              size=0.8, show.legend = FALSE,
              col = 'black') +
    # geom_line(aes(x = log_d_mass_branch,
    #               y = GCU_mass_mn),
    #           linewidth=0.4, show.legend = FALSE) +
    # geom_line(aes(x = log_d_mass_branch,
    #               y = spp_mass_mn),
    #           linewidth=1.8, show.legend = FALSE) +
    labs(x = "PLC slope",
         y = "whole branch capacitance",
         title = "Extensive definition") +
    # annotate("text", x=1, y=2, label= "R2 = 0.46") +
    # ylim(1,6) +
    theme_classic() +
    My_Theme
  
  R2_2 <- partR2(m0, R2_type = "marginal", nboot = 500, CI = 0.95)#to obtain standardized model estimates and inclusive R2 for fixed effects.
  summary(R2_2)
  
  
  
  
  # plots of Cap against individual variables
  final %>% 
    ggplot(aes(group = species,
               col = species)) +
    geom_point(aes(x = P50,
                   y = slope)) +
    labs(x = "P50",
         y = "slope vulnerability curve",
         title = "") +
    theme_classic() +
    My_Theme
  
}


Data1 <- final %>% 
  drop_na(Cap_obs_extens, P50, TLP, d_mass_bark, d_mass_wood, d_mass_leaves, d_mass_branch,
          pct_d_mass_wood, pct_d_mass_leaves, pct_d_mass_bark)


Data2 <- final %>% 
  select(Cap_obs_extens, P50, TLP_pv, d_mass_bark, d_mass_wood, d_mass_leaves, d_mass_branch,
         pct_d_mass_wood, pct_d_mass_leaves, pct_d_mass_bark) %>% 
  drop_na()


m0 <- lmer(log(Cap_obs_extens)~ log(d_mass_wood) + log(d_mass_leaves) + WD + pct_d_mass_wood + pct_d_mass_leaves + 
             (1|species/GCUCode), na.action = na.omit, data = Data1)


m0 <- lmer(log(Cap_obs_extens)~ log(d_mass_brch) + WD + pct_d_mass_bark + pct_d_mass_leaves + 
             (1|species/GCUCode), na.action = na.omit, data = Data1)


m0 <- lmer(log(Cap_obs_extens)~ log(d_mass_brch) + WD + pct_d_mass_wood + pct_d_mass_bark + 
             (1|species/GCUCode), na.action = na.omit, data = Data1)



# brms fit accounting for model II regression slope (not sure it is correct, since X error << Y error)
{
  
  library(brms)
  
  
  conflicts_prefer(tidyr::expand)
  conflicts_prefer(tidyr::pack)
  conflicts_prefer(tidyr::unpack)
  conflicts_prefer(dplyr::between)
  conflicts_prefer(dplyr::collapse)
  conflicts_prefer(dplyr::combine)
  conflicts_prefer(dplyr::lag)
  conflicts_prefer(purrr::discard)
  conflicts_prefer(purrr::some)
  conflicts_prefer(lubridate::hour)
  conflicts_prefer(lubridate::isoweek)
  conflicts_prefer(lubridate::mday)
  conflicts_prefer(lubridate::second)
  conflicts_prefer(lubridate::minute)
  conflicts_prefer(lubridate::wday)
  conflicts_prefer(lubridate::week)
  conflicts_prefer(lubridate::month)
  conflicts_prefer(lubridate::quarter)
  conflicts_prefer(lubridate::yday)
  conflicts_prefer(lubridate::stamp)
  conflicts_prefer(brms::ar)
  conflicts_prefer(brms::kidney)
  conflicts_prefer(brms::cs)
  conflicts_prefer(brms::loo)
  conflicts_prefer(brms::ma)
  conflicts_prefer(brms::ngrps)
  conflicts_prefer(brms::posterior_samples)
  conflicts_prefer(brms::s)
  conflicts_prefer(brms::t2)
  conflicts_prefer(performance::display)
  conflicts_prefer(gratia::edf)
  conflicts_prefer(ggstance::GeomErrorbarh)
  conflicts_prefer(ggplot2::layer)
  conflicts_prefer(ggpubr::get_legend)
  conflicts_prefer(ggpubr::get_palette)
  conflicts_prefer(cowplot::plot_grid)
  conflicts_prefer(cowplot::save_plot)
  conflicts_prefer(lmerTest::step)
  conflicts_prefer(lme4::checkConv)
  conflicts_prefer(lme4::lmList)
  conflicts_prefer(lme4::refit)
  conflicts_prefer(arm::logit)
  conflicts_prefer(arm::rescale)
  conflicts_prefer(mgcv::multinom)
  conflicts_prefer(AICcmodavg::AICc)
  conflicts_prefer(AICcmodavg::DIC)
  conflicts_prefer(AICcmodavg::importance)
  conflicts_prefer(MuMIn::coefplot)
  conflicts_prefer(scales::col_factor)
  conflicts_prefer(nlstools::overview)
  conflicts_prefer(remef::partial)
  conflicts_prefer(plotfunctions::alpha)
  conflicts_prefer(lattice::qq)
  conflicts_prefer(mgcViz::qqplot)
  conflicts_prefer(latticeExtra::rootogram)
  conflicts_prefer(datasets::sleep)
    
  # best model, but scaling (0.87) still lower than 1.00 (worth trying with brms?)

    
  (do_prior <- get_prior( log(Cap_obs_extens) ~ 
                            log(s_water_mass_brch) + 
                            (1|species/GCUCode),
                          data = final)
  )
  
  
  # with/out measurement error
  fit0 <- brm(formula = log(Cap_obs_extens) ~ log(s_water_mass_brch) + 
                (1 |species/GCUCode), 
              data = final, family = gaussian(),
              prior = do_prior,
              warmup = 3000, iter = 10000, chains = 4,
              control = list(adapt_delta = 0.97))
  
  
  summary(fit, waic = TRUE)
  
  (do_prior <- get_prior( log(Cap_obs_extens) ~ 
                            log(s_water_mass_brch) + 
                            me(log(s_water_mass_brch), sdx = 0.1) + 
                            (1|species/GCUCode),
                          data = final)
  )
  
  # with measurement error
  fit1 <- brm(formula = log(Cap_obs_extens) ~ log(s_water_mass_brch) + 
                me(log(s_water_mass_brch), sdx = 0.1) + 
                (1 |species/GCUCode), 
              data = final, family = gaussian(),
              prior = do_prior,
              warmup = 3000, iter = 10000, chains = 4,
              control = list(adapt_delta = 0.97),
              future = TRUE)
  # not great; slope is higher, but s.e. extremely wide and Pareto K gives 100% of very bad obs
  summary(fit1, waic = TRUE)
  
  WAIC(fit1)
  loo(fit1)
  plot(fit)
  conditional_effects(fit1)
  plot(conditional_effects(fit), ask = FALSE)
  bayes_R2(fit)
  fit  <- add_criterion(fit, c("loo", "waic"))
  fit1 <- add_criterion(fit1, c("loo", "waic"))
  #  leave one out cross-validation index
  print(loo_compare(fit, fit1), simplify = FALSE, digits = 3) 
  # see meaning in stan loo_compare (https://mc-stan.org/loo/reference/loo-glossary.html)
  emmeans(fit, specs = ~ log(s_water_mass_brch))
  fixef(fit)
  ranef(fit, group = 'species')
  posterior_summary(fit)

  }

######## linear mixed models to test allometry/partitioning/traits effects on capacitance ####

# variance partitioning
{
  m0 <- lmer(log(Cap_estim_whole_branch) ~ 1 + (1|species/GCUCode), data = final)

  m0 <- lmer(log(d_mass_branch) ~ 1 + (1|species/GCUCode), data = final)
  
  m0 <- lmer(sqrt(pct_d_mass_wood) ~ 1 + (1|species/GCUCode), data = final)
  
  m0 <- lmer(sqrt(pct_d_mass_bark) ~ 1 + (1|species/GCUCode), data = final)
  
  m0 <- lmer(sqrt(pct_d_mass_leaves) ~ 1 + (1|species/GCUCode), data = final)
  
  m0 <- lmer(P50 ~ 1 + (1|species/GCUCode), data = final)

  m0 <- lmer(TLP ~ 1 + (1|species/GCUCode), data = final)

  m0 <- lmer(TLP_pv ~ 1 + (1|species/GCUCode), data = final)
  
  summary(m0)  
  
  
  m0 <- lmer(log(Cap_estim_whole_branch) ~ 1 + (1|species/GCUCode), data = final)
  summary(m0)
  #check_model(m0)
  
  mean <- mean(log(final$Cap_estim_whole_branch),na.rm=TRUE)
  var_Cap_estim_whole_branch <- as.data.frame(rbind(cbind(unlist(summary(m0)$varcor)),summary(m0)$sigma^2))
  var_Cap_estim_whole_branch <- var_Cap_estim_whole_branch %>%
    mutate(coef_var_log_Cap_intens_DM_final = 100 * sqrt(V1) / abs(mean) ) %>%
    # mutate(coef_var_k_log_Cap_intens_DM_final= sqrt ((coef_var_log_Cap_intens_DM_final^2)/(1+ coef_var_log_Cap_intens_DM_final^2)))%>%
    select(-one_of('V1'))

  }

# simple initial lmer using final on Cap_obs_extens
{
  m0 <- lmer(log(Cap_obs_extens) ~ 
               log(d_mass_wood) +
               log(d_mass_leaves) + 
               log(d_mass_bark) +
               # P50 +
               wood_density +
               (1|species/GCUCode), data = final)
  
  m00 <- lmer(log(Cap_obs_extens) ~ 
                log(d_mass_branch) + 
                # P50 + 
                (1|species/GCUCode), data = final)
  
  m000 <- lmer(log(Cap_obs_extens) ~ 
                 log(d_mass_branch)  + P50 + 
                (1|species/GCUCode), data = final)
  
  summary(m0) 
  summary(m00) 
  summary(m000)
  Anova(m0)
  anova(m00)
  ranova(m00); ranova(m000)
  AIC(m0)
  AIC(m00)
  anova(m00, m000)
  r.squaredGLMM(m00); r.squaredGLMM(m000)
  check_model(m0)
  check_collinearity(m0)
  
  m1<- lmer(log(Cap_obs_extens) ~ 
              # log(d_mass_wood) +
              log(d_mass_leaves) + 
              pct_d_mass_wood +
              # pct_d_mass_bark +
              # pct_d_mass_leaves +
              P50 +
              # TLP +
              (1|species/GCUCode), data = final)
  
  m11<- lmer(log(Cap_obs_extens) ~ 
               pct_d_mass_wood + pct_d_mass_leaves + 
               P50 + 
               (1|species/GCUCode), data = final)
  summary(m1)
  summary(m11)
  AIC(m1)
  anova(m1)
  anova(m11)
  anova(m1, m11)
  r.squaredGLMM(m1)
  check_model(m1)
  check_collinearity(m1)
  
  m20 <-lmer(log(Cap_obs_extens) ~ 
               pct_d_mass_wood +
               pct_d_mass_leaves + 
               # P50 + 
               # TLP + 
               (1|species/GCUCode), data = final)
  
  m21 <-lmer(log(Cap_obs_extens) ~ 
               log(d_mass_branch) +
               pct_d_mass_wood +
               pct_d_mass_leaves + 
               P50 + 
               # TLP + 
               (1|species/GCUCode), data = final)
  
  m22 <-lmer(log(Cap_observ_wh_branch) ~ 
               log(d_mass_branch) +
               pct_d_mass_wood + 
               pct_d_mass_leaves + 
               P50 + (1|species/GCUCode), data = final)
  
  summary(m20); summary(m21); summary(m22)
  anova(m2); 
  AIC(m20); AIC(m21); AIC(m22)
  anova(m2, m22)
  r.squaredGLMM(m2)
  check_model(m2)
  check_collinearity(m2)
  
  # this code for ggplot plots of random effects
  
  m0 <- lmer(log(Cap_obs_extens) ~ 
               log(d_mass_branch) +
               P50 + 
               (1|species/GCUCode), 
             na.action = na.omit, data = final)
  
  
  # get the prediction for the fixed effects
  # fixing mass
  fit_mass_mn <- m0@frame %>% 
    rename(Cap = "log(Cap_obs_extens)",
           log_mass_brch = "log(d_mass_branch)") %>% 
    # fixes P50 at mean value to examine regression against mass
    # mutate(d_mass_branch  = meanNA(log_mass_brch)) %>%
    mutate(d_mass_branch  = 1) %>%
    mutate(fxd_mass_mn = predict(m0, newdata = ., re.form = NA) ) %>% 
    mutate(spp_mass_mn = predict(m0, newdata = ., re.form = ~ 1|species) ) %>% 
    mutate(y_partial = remef(m0, fix = c("log(d_mass_branch)"), 
                             ran = list(species = c("(Intercept)") ) ) )
  
  # fixing P50
  fit_P50_mn <- m0@frame %>% 
    rename(Cap = "log(Cap_obs_extens)",
           log_mass_brch = "log(d_mass_branch)") %>% 
    # fixes P50 at mean value to examine regression against mass
    mutate(d_mass_branch  = exp(log_mass_brch)) %>% 
    # mutate(P50  = meanNA(P50)) %>%
    mutate(P50  = 0) %>%
    mutate(fxd_P50_mn = predict(m0, newdata = ., re.form =  NA) ) %>% 
    mutate(spp_P50_mn = predict(m0, newdata = ., re.form =  ~ 1|species) ) %>% 
    mutate(y_partial = remef(m0, fix = c("P50"), 
                             ran = list(species = c("(Intercept)") ) ) )
  
  
  # plots of Cap against individual variables
  # a) mass fixing P50
  fit_P50_mn %>% 
    ggplot(aes(group = species,
                  col = species)) +
    geom_point(aes(x = log_mass_brch,
                   y = y_partial)) +
    geom_line(aes(x = log_mass_brch,
                  y = fxd_P50_mn),
              size=0.8, show.legend = FALSE,
              col = 'black') +
    geom_line(aes(x = log_mass_brch,
                  y = spp_P50_mn),
              size=0.8, show.legend = FALSE) +
    labs(x = "wood mass",
         y = "whole branch capacitance",
         title = "Extensive definition") +
    # annotate("text", x=1, y=2, label= "R2 = 0.46") +
    theme_classic() +
    My_Theme
  
  # b) P50 fixing mass
  fit_mass_mn %>% 
    ggplot(aes(group = species,
               col = species)) +
    geom_point(aes(x = P50,
                   y = y_partial)) +
    geom_line(aes(x = P50,
                  y = fxd_mass_mn),
              size=0.8, show.legend = FALSE,
              col = 'black') +
    geom_line(aes(x = P50,
                  y = spp_mass_mn),
              size=0.8, show.legend = FALSE) +
    labs(x = "P50",
         y = "whole branch capacitance",
         title = "Extensive definition") +
    # annotate("text", x=1, y=2, label= "R2 = 0.46") +
    theme_classic() +
    My_Theme
 
  
  }

# simple initial lmer using final on Cap_observ_wh_branch = Cap_obs_extens / d_mass_branch
{
  m0 <- lmer(log(Cap_observ_wh_branch) ~ 
               # log(d_mass_wood) +
               log(d_mass_leaves) + 
               log(d_mass_bark) + 
               P50 + 
               # TLP +
               (1|species/GCUCode), data = final)
  
  m00 <- lmer(log(Cap_observ_wh_branch) ~ 
                log(d_mass_wood) +
                log(d_mass_leaves) + 
                log(d_mass_bark) + 
                # P50 + 
                # TLP +
                (1|species/GCUCode), data = final)
  
  m000 <- lmer(log(Cap_observ_wh_branch) ~ log(d_mass_branch)  + P50 + 
                 (1|species/GCUCode), data = final)
  
  summary(m0); summary(m00); summary(m000)
  anova(m0)
  anova(m00)
  ranova(m0); ranova(m00)
  AIC(m0); AIC(m00)
  anova(m0, m00)
  r.squaredGLMM(m0); r.squaredGLMM(m00)
  check_model(m00)
  check_collinearity(m0)

  # without considering scaling with masses  
  m1<- lmer(log(Cap_observ_wh_branch) ~ 
              log(d_mass_leaves) + 
              # pct_d_mass_wood +
              # pct_d_mass_bark +
              pct_d_mass_leaves +
              P50 +
              # TLP +
              (1|species/GCUCode), data = final)
  
  m11<- lmer(log(Cap_obs_extens) ~ 
               pct_d_mass_wood + pct_d_mass_leaves + P50 + 
               (1|species/GCUCode), data = final)
  summary(m1); 
  summary(m11)
  AIC(m1)
  anova(m1)
  anova(m11)
  anova(m1, m11)
  r.squaredGLMM(m1)
  check_model(m1)
  check_collinearity(m1)
  
  m20 <-lmer(log(Cap_obs_extens) ~ 
               pct_d_mass_wood +
               pct_d_mass_leaves + P50 + 
               # TLP + 
               (1|species/GCUCode), data = final)
  
  m21 <-lmer(log(Cap_obs_extens) ~ 
               log(d_mass_branch) +
               pct_d_mass_wood +
               pct_d_mass_leaves + 
               P50 + 
               # TLP + 
               (1|species/GCUCode), data = final)
  
  m22 <-lmer(log(Cap_observ_wh_branch) ~ 
               log(d_mass_branch) +
               pct_d_mass_wood + 
               pct_d_mass_leaves + 
               P50 + (1|species/GCUCode), data = final)
  
  summary(m20); summary(m21); summary(m22)
  anova(m2); 
  AIC(m20); AIC(m21); AIC(m22)
  anova(m2, m22)
  r.squaredGLMM(m2)
  check_model(m2)
  check_collinearity(m2)
  
  # this code for ggplot plots of random effects
  
  m0 <- lmer(log(Cap_obs_extens) ~ 
               log(d_mass_wood) +
               log(d_mass_leaves) +
               P50 + 
               (1|species/GCUCode), 
             na.action = na.omit, data = final)
  
  
  # get the prediction for the fixed effects
  # fixing mass
  fit_mass_mn <- m0@frame %>% 
    rename(Cap = "log(Cap_obs_extens)",
           log_mass_wood = "log(d_mass_wood)",
           log_mass_leaves = "log(d_mass_leaves)") %>% 
    # fixes P50 at mean value to examine regression against mass
    # mutate(log_mass_wood  = meanNA(log_mass_wood)) %>% 
    mutate(log_mass_wood  = 0 ) %>% 
    mutate(d_mass_wood  = exp(log_mass_wood)) %>% 
    # mutate(log_mass_leaves  = meanNA(log_mass_leaves)) %>% 
    mutate(log_mass_leaves  = 0 ) %>% 
    mutate(d_mass_leaves  = exp(log_mass_leaves)) %>% 
    mutate(fxd_mass_mn = predict(m0, newdata = ., re.form = NA) ) %>% 
    mutate(spp_mass_mn = predict(m0, newdata = ., re.form = ~ 1|species) ) %>% 
    mutate(y_partial = remef(m0, fix = c("log(d_mass_leaves)", "log(d_mass_wood)"), 
                             ran = list(species = c("(Intercept)") ) ) )
  
  # fixing P50
  fit_P50_mn <- m0@frame %>% 
    rename(Cap = "log(Cap_obs_extens)",
           log_mass_wood = "log(d_mass_wood)",
           log_mass_leaves = "log(d_mass_leaves)") %>% 
    mutate(d_mass_wood  = exp(log_mass_wood)) %>% 
    # mutate(log_mass_leaves  = meanNA(log_mass_leaves)) %>%
    mutate(log_mass_leaves  = 0 ) %>%
    mutate(d_mass_leaves  = exp(log_mass_leaves)) %>% 
    # fixes P50 at mean value to examine regression against mass
    # mutate(P50  = meanNA(P50)) %>%
    mutate(P50  = 0 ) %>%
    mutate(fxd_P50_mn = predict(m0, newdata = ., re.form =  NA) ) %>% 
    mutate(spp_P50_mn = predict(m0, newdata = ., re.form =  ~ 1|species) ) %>% 
    mutate(y_partial = remef(m0, fix = c("log(d_mass_leaves)", "P50"), 
                             ran = list(species = c("(Intercept)") ) ) )
  
  
  # plots of Cap against individual variables
  # a) mass fixing P50
  fit_P50_mn %>% 
    ggplot(aes(group = species,
               col = species)) +
    geom_point(aes(x = log_mass_wood,
                   y = y_partial)) +
    geom_line(aes(x = log_mass_wood,
                  y = fxd_P50_mn),
              size=0.8, show.legend = FALSE,
              col = 'black') +
    geom_line(aes(x = log_mass_wood,
                  y = spp_P50_mn),
              size=0.8, show.legend = FALSE) +
    labs(x = "wood mass",
         y = "partial effect on log(capacitance)",
         title = "Extensive definition") +
    theme_classic() +
    My_Theme
  
  # b) P50 fixing mass
  fit_mass_mn %>% 
    ggplot(aes(group = species,
               col = species)) +
    geom_point(aes(x = P50,
                   y = y_partial)) +
    geom_line(aes(x = P50,
                  y = fxd_mass_mn),
              size=0.8, show.legend = FALSE,
              col = 'black') +
    geom_line(aes(x = P50,
                  y = spp_mass_mn),
              size=0.8, show.legend = FALSE) +
    labs(x = "P50",
         y = "partial effect on log(capacitance)",
         title = "Extensive definition") +
    # annotate("text", x=1, y=2, label= "R2 = 0.46") +
    theme_classic() +
    My_Theme
  
  final %>% 
    group_by(species) %>% 
    summarise(across(where(is.numeric), 
                     meanNA, .names = '{col}')) %>% 
    ggplot(aes(group = species,
               col = species)) +
    geom_point(aes(x = exp(P50),
                   y = Cap_obs_extens,
                   size = 2)) +
    theme_classic() +
    My_Theme
  
}
                                              
# second lmer separating within and across species patterns
# conclusion: with only 4 spp, no point in centering to separate within from cross-spp effects
{
  
  # creating centred variables
  pippo <- final %>% 
    group_by(species) %>% 
    mutate(d_mass_wood_spp   = meanNA(d_mass_wood)) %>% 
    mutate(d_mass_wood_ctd   = d_mass_wood - meanNA(d_mass_wood)) %>% 
    mutate(d_mass_leaves_spp = meanNA(d_mass_leaves)) %>% 
    mutate(d_mass_leaves_ctd = d_mass_leaves - meanNA(d_mass_leaves)) %>% 
    mutate(d_mass_bark_spp = meanNA(d_mass_bark)) %>% 
    mutate(d_mass_bark_ctd = d_mass_bark - meanNA(d_mass_bark)) %>% 
    mutate(pct_d_mass_wood_spp   = meanNA(pct_d_mass_wood)) %>% 
    mutate(pct_d_mass_wood_ctd   = pct_d_mass_wood - meanNA(pct_d_mass_wood)) %>% 
    mutate(pct_d_mass_leaves_spp = meanNA(pct_d_mass_leaves)) %>% 
    mutate(pct_d_mass_leaves_ctd = pct_d_mass_leaves - meanNA(pct_d_mass_leaves)) %>% 
    mutate(pct_d_mass_bark_spp = meanNA(pct_d_mass_bark)) %>% 
    mutate(pct_d_mass_bark_ctd = pct_d_mass_bark - meanNA(pct_d_mass_bark)) %>% 
    mutate(P50_spp           = meanNA(P50)) %>% 
    mutate(P50_ctd           = P50 - meanNA(P50)) %>% 
    mutate(TLP_spp           = meanNA(TLP)) %>% 
    mutate(TLP_ctd           = TLP - meanNA(TLP)) %>% 
    mutate(TLPpv_spp           = meanNA(TLP_pv)) %>% 
    mutate(TLPpv_ctd           = TLP_pv - meanNA(TLP_pv))
  
  
  m0 <- lmer(log(Cap_obs_extens) ~ 
               # log(d_mass_wood_spp) +
               (d_mass_wood_ctd) + 
               # log(d_mass_leaves_spp) +
               (d_mass_leaves_ctd) + 
               # log(d_mass_bark_spp) +
               (d_mass_bark_ctd) + 
               P50_spp +
               P50_ctd +
               # TLP_spp +
               # TLP_ctd +
               (1|species/GCUCode), data = pippo)
  summary(m0)
  AIC(m0)
  anova(m0)
  ranova(m0)
  r.squaredGLMM(m0)
  check_model(m0)
  check_collinearity(m0)
  
  m000 <- lmer(log(Cap_obs_extens) ~ 
                 log(d_mass_branch)  + 
                 pct_d_mass_wood_ctd +
                 pct_d_mass_leaves_ctd + 
                 # P50_spp +
                 P50 + 
                 (1|species/GCUCode), data = pippo)
  
  anova(m000)  
  AIC(m000)  
  summary(m000)
  ranova(m000)
  r.squaredGLMM(m000)
  check_model(m000)
  check_collinearity(m000)

  # non centred  
  m1<- lmer(log(Cap_obs_extens) ~ 
              log(d_mass_branch)  + 
              (pct_d_mass_wood) +
              (pct_d_mass_leaves) + 
              P50 + 
              # TLP_spp + 
              # TLP_ctd +
              (1|species/GCUCode), data = pippo)
  
  # compare centred versus non-centred
  anova(m000, m1)
  
  summary(m1)
  anova(m1)
  AIC(m1)
  r.squaredGLMM(m1)
  check_model(m1)
  check_collinearity(m0)
  
  m2 <-lmer(log(Cap_obs_extens) ~ 
              # log(pct_d_mass_wood_spp) + 
              # log(pct_d_mass_leaves_spp) + 
              (pct_d_mass_wood_ctd) + 
              # (pct_d_mass_leaves_ctd) + 
              P50_spp +
              P50_ctd + 
              TLPpv_spp +
              TLPpv_ctd +
              (1|species/GCUCode), data = pippo)
  summary(m2)
  anova(m2)
  r.squaredGLMM(m2)
  AIC(m2)
  check_model(m2)
  check_collinearity(m2)
}                                                

# third lmer incorporating slope_P12, Pentry, leaf capacitance and slope of CAV
{
  m0 <- lmer(log(Cap_obs_extens) ~ 
               log(d_mass_wood) +
               log(d_mass_leaves) + 
               # log(d_mass_bark) +
               P50 +
               # C_lf_mass +
               # slope_P12 +
               # C_lf_mass_tlp +
               # wood_density +
               # Pentry +
               (1|species/GCUCode), data = final)
  
  m00 <- lmer(log(Cap_obs_extens) ~ 
                log(d_mass_branch) + 
                # P50 +
                Eb +
                # C_lf_mass +
                # C_lf_mass_tlp +
                # wood_density +
                # slope_P12 +
                # Pentry +
                P12 +
                (1|species/GCUCode), data = final)
  
  m000 <- lmer(log(Cap_obs_extens) ~ 
                 log(d_mass_branch)  + P50 + Eb +
                 (1|species/GCUCode), data = final)
  
  summary(m0) 
  summary(m00) 
  summary(m000)
  anova(m0)
  anova(m00)
  ranova(m00); ranova(m000)
  AIC(m0)
  AIC(m00)
  AIC(m000)
  anova(m00, m000)
  r.squaredGLMM(m00)
  r.squaredGLMM(m000)
  check_model(m0)
  check_collinearity(m0)
  
  m1<- lmer(log(Cap_obs_extens) ~ 
              # log(d_mass_wood) +
              log(d_mass_leaves) + 
              pct_d_mass_wood +
              # pct_d_mass_bark +
              # pct_d_mass_leaves +
              P50 +
              # C_lf_mass_tlp +
              Eb +
              (1|species/GCUCode), data = final)
  
  m11<- lmer(log(Cap_obs_extens) ~ 
               pct_d_mass_wood + pct_d_mass_leaves + 
               P50 + 
               # Eb +
               (1|species/GCUCode), data = final)
  summary(m1)
  summary(m11)
  AIC(m1)
  anova(m1)
  anova(m11)
  anova(m1, m11)
  r.squaredGLMM(m1)
  check_model(m1)
  check_collinearity(m1)
  
  m20 <-lmer(log(Cap_obs_extens) ~ 
               pct_d_mass_wood +
               pct_d_mass_leaves + 
               # P50 + 
               # TLP + 
               (1|species/GCUCode), data = final)
  
  m21 <-lmer(log(Cap_obs_extens) ~ 
               log(d_mass_branch) +
               pct_d_mass_wood +
               pct_d_mass_leaves + 
               P50 + 
               # TLP + 
               (1|species/GCUCode), data = final)
  
  m22 <-lmer(log(Cap_observ_wh_branch) ~ 
               log(d_mass_branch) +
               pct_d_mass_wood + 
               pct_d_mass_leaves + 
               # slope + 
               C_lf_mass +
               (1|species/GCUCode), data = final)
  
  summary(m20); summary(m21)
  summary(m22)
  anova(m2); 
  AIC(m20); AIC(m21); AIC(m22)
  anova(m2, m22)
  r.squaredGLMM(m2)
  check_model(m2)
  check_collinearity(m2)
  
  # this code for ggplot plots of random effects
  
  m0 <- lmer(log(Cap_obs_extens) ~ 
               log(d_mass_branch) +
               P50 + 
               (1|species/GCUCode), 
             na.action = na.omit, data = final)
  
  
  # get the prediction for the fixed effects
  # fixing mass
  fit_mass_mn <- m0@frame %>% 
    rename(Cap = "log(Cap_obs_extens)",
           log_mass_brch = "log(d_mass_branch)") %>% 
    # fixes P50 at mean value to examine regression against mass
    mutate(d_mass_branch  = exp(log_mass_brch)) %>% 
    mutate(d_mass_branch  = meanNA(d_mass_branch)) %>% 
    mutate(fxd_mass_mn = predict(m0, newdata = ., re.form = NA) ) %>% 
    mutate(spp_mass_mn = predict(m0, newdata = ., re.form = ~ 1|species) )
  
  # fixing P50
  fit_P50_mn <- m0@frame %>% 
    rename(Cap = "log(Cap_obs_extens)",
           log_mass_brch = "log(d_mass_branch)") %>% 
    # fixes P50 at mean value to examine regression against mass
    mutate(d_mass_branch  = exp(log_mass_brch)) %>% 
    mutate(P50  = meanNA(P50)) %>% 
    mutate(fxd_P50_mn = predict(m0, newdata = ., re.form =  NA) ) %>% 
    mutate(spp_P50_mn = predict(m0, newdata = ., re.form =  ~ 1|species) )
  
  
  # plots of Cap against individual variables
  # a) mass fixing P50
  fit_P50_mn %>% 
    ggplot(aes(group = species,
               col = species)) +
    geom_point(aes(x = log_mass_brch,
                   y = Cap)) +
    geom_line(aes(x = log_mass_brch,
                  y = fxd_P50_mn),
              size=0.8, show.legend = FALSE,
              col = 'black') +
    geom_line(aes(x = log_mass_brch,
                  y = spp_P50_mn),
              size=0.8, show.legend = FALSE) +
    labs(x = "wood mass",
         y = "whole branch capacitance",
         title = "Extensive definition") +
    # annotate("text", x=1, y=2, label= "R2 = 0.46") +
    theme_classic() +
    My_Theme
  
  # b) P50 fixing mass
  fit_mass_mn %>% 
    ggplot(aes(group = species,
               col = species)) +
    geom_point(aes(x = P50,
                   y = Cap)) +
    geom_line(aes(x = P50,
                  y = fxd_mass_mn),
              size=0.8, show.legend = FALSE,
              col = 'black') +
    geom_line(aes(x = P50,
                  y = spp_mass_mn),
              size=0.8, show.legend = FALSE) +
    labs(x = "P50",
         y = "whole branch capacitance",
         title = "Extensive definition") +
    # annotate("text", x=1, y=2, label= "R2 = 0.46") +
    theme_classic() +
    My_Theme
  
  
}
######## plot cavitation and capacitance curves together   ######

# correct formula is given, with slope<0 and inverted subtraction (P50 - WP)
data_CAP_analysis %>% 
  group_by(species, GCUCode, TreeCode) %>%
  mutate(PLC = 100/(1 + exp((-1) * slope/25*(P50 - WP))) ) %>% 
  # needs to use weight, not f_mass_branch, which is set to last(weight)
  mutate(branch_RWC = 100 * (weight - d_mass_branch) / (s_mass_branch - d_mass_branch) ) %>% 
  mutate(branch_RWL = 100 - branch_RWC) %>% 
  ungroup() %>% 
  ggplot(aes(x = WP, 
             y = branch_RWC))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1)  +
  stat_regline_equation(label.y = 80, aes(label = after_stat(eq.label))) +
  stat_regline_equation(label.y = 60, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(species))

data_CAP_analysis %>% 
  group_by(species, GCUCode, TreeCode) %>%
  mutate(PLC = 100/(1 + exp((-1) * slope/25*(P50 - WP))) ) %>% 
  mutate(branch_RWC = 100 * (weight - d_mass_branch) / (s_mass_branch - d_mass_branch) ) %>% 
  mutate(branch_RWL = 100 - branch_RWC) %>% 
  ungroup() %>% 
  ggplot(aes(x = branch_RWL, 
             y = PLC))  + 
  geom_point(aes(color=species,
                 shape = species),
             size=4)  +
  geom_abline(intercept = 0, slope = 1)  +
  # stat_regline_equation(label.y = 80, aes(label = after_stat(eq.label))) +
  # stat_regline_equation(label.y = 60, aes(label = after_stat(rr.label))) +
  facet_wrap(vars(GCUCode))
