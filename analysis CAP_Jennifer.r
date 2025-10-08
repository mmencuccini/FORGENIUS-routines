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

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/CAP/Pinus pinaster")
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



####### Import data (CAV folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/CV/Pinus pinaster")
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
  


####### Import data (HV folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/HV/Pinus pinaster")
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
HV <- tibble(header)

  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
    HV <- dplyr::full_join(HV, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }

# HV <- HV %>%
# dplyr::select(! c( "Filename.scanner"))


####### Import data (SLA folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/SLA/Pinus pinaster")
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
SLA <- tibble(header)

  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
    SLA <- dplyr::full_join(SLA, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }



####### Import data (TLP folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_data/TLP/Pinus pinaster")
all_file_names <- list.files(pattern = "*.xlsx") 


header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
TLP <- tibble(header)


  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
    TLP <- dplyr::full_join(TLP, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }
  


TLP <- TLP %>%
  mutate(Raw_osm  = measured_osm,     
         Dilution = dilution_coeficient,
         Final_Osm   = adj_osm) %>%
  dplyr::select(! c("measured_osm", "dilution_coeficient", 
                    "adj_osm",    
                    "d_weight"))

####### Import data (WD folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/WD/Pinus pinaster")
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "CURATED_DATA", rows = 1:2)
WD <- tibble(header) %>%
  mutate(notes_WD = as.character(notes_WD))


  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "CURATED_DATA")
    data_sh <- data_sh %>%
      mutate(notes_WD = as.character(notes_WD))
    WD <- dplyr::full_join(WD, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }



WD <- WD %>%
  mutate(TreeCode  = as.factor(TreeCode))

####### Import data (PV folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_data/PV/Pinus pinaster")
all_file_names <- list.files(pattern = "*.xlsx") 

header <- openxlsx::read.xlsx(all_file_names[1], sheet = "Data_PV", rows = 1:2)
PV <- tibble(header) %>%
  mutate(remark_PV = as.character(remark_PV))

  for(i in 1:length(all_file_names) ) {
    data_sh <- openxlsx::read.xlsx(all_file_names[i], sheet = "Data_PV")
    PV <- dplyr::full_join(PV, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }



####### Import data (Gmin folder) #####


setwd("D:/Dropbox/WP2/DATA/2-Curated_data/Gmin")
all_file_names <- list.files(pattern = "*.xlsx") 


Gmin <- openxlsx::read.xlsx(all_file_names[1], sheet = "Pinus_pinaster")
Gmin <- Gmin  %>%
  mutate(SLA_Wood = as.numeric(SLA))  %>%
  mutate(SLA_Wood = as.numeric(SLA_Wood))  %>%
  mutate(SLA_Wood = as.numeric(LMA))  %>%
  mutate(SLA_Wood = as.numeric(gminSlope))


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

####### Complete data_CAP_analysis ####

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
#data_CAP_analysis <- data_CAP_analysis%>%

# _____________________________________________________________________________________
# choose whether to filter WP values that are > P12 or > Pentry (closer to P0)
# a good rational as to why to choose Pentry calculated in this way (slope at P12 projected on X, is given
# in Rosner et al 2019 Figure 2, PLC is much faster than % relative water loss)

# data_CAP_analysis <- data_CAP_analysis %>%
#   group_by(country, species, GCUCode, TreeCode )%>%
#   filter( WP > P12)
# _____________________________________________________________________________________

data_CAP_analysis<- data_CAP_analysis %>%
  group_by(species, GCUCode, TreeCode )%>%
  mutate(pct_d_mass_wood   = (d_mass_wood  /(d_mass_leaves + d_mass_wood + d_mass_bark)) * 100) %>%
  mutate(pct_d_mass_bark   = (d_mass_bark  /(d_mass_leaves + d_mass_wood + d_mass_bark)) * 100) %>%
  mutate(pct_d_mass_leaves = (d_mass_leaves/(d_mass_leaves + d_mass_wood + d_mass_bark)) * 100) 
 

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

####### EXPORT DATA by Tree  ####

# select which variables to output inline 822

export1 <-  final %>%
  group_by(species, GCUCode, TreeCode) %>%
  select(TLP, P50, gminSlope, Cap_obs_intens_RWC, Wood_HV, SLA_from_HV, wood_density ) 

# change directory to your pc

setwd("D:/Dropbox/WP2/Data/")
write.csv(export1, file='export_Jennifer_byTree.csv')



####### EXPORT DATA by GCU  ####

# select which variables to output inline 838

export2 <- final %>%
  group_by(species, GCUCode) %>%
  select(TLP, P50, gminSlope, Cap_obs_intens_RWC, Wood_HV, SLA_from_HV, wood_density
  ) %>%
  summarise(across(
    where(is.numeric),
    list(mn = meanNA, CI = varNA ),
    .names = '{col}_{fn}'))

# change directory to your pc

setwd("D:/Dropbox/WP2/DATA")
write.csv(export2, file='export_Jennifer_byGCU.csv')


####### EXPORT DATA by species ####

# select which variables to output inline 857


export3 <- final %>%
  group_by(species) %>%
  select(TLP, P50, gminSlope, Cap_obs_intens_RWC, Wood_HV, SLA_from_HV, wood_density
  ) %>%
  summarise(across(
    where(is.numeric),
    list(mn = meanNA, CI = varNA ),
    .names = '{col}_{fn}'))

# change directory to your pc

setwd("D:/Dropbox/WP2/DATA")
write.csv(export3, file='export_Jennifer_byspecies.csv')

