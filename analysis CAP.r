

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
library("xlsx")  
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

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/CAP")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/CAP', substring(all_dirs, first = 3), sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 

header <- xlsx::read.xlsx(all_file_names[1], sheetName = "Capacitance", rowIndex = 1:2, header = TRUE)
capacitance <- tibble(header)
header <- xlsx::read.xlsx(all_file_names[1], sheetName = "Dry_Weight", rowIndex = 1:2, header = TRUE)
dryweights <- tibble(header)
header <- xlsx::read.xlsx(all_file_names[1], sheetName = "Tissue_Partitioning", rowIndex = 1:2, header = TRUE)
partitioning <- tibble(header)
header <- xlsx::read.xlsx(all_file_names[1], sheetName = "Upscaling", rowIndex = 1:2, header = TRUE)
upscaling <- tibble(header)


for(l in all_dirs_names) {
  
  setwd(l)
  
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  all_file_names <- all_file_names[all_file_names!="Synthesis_CAP.xlsx"]
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "Capacitance", header = TRUE)
      capacitance <- dplyr::full_join(capacitance, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
    
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "DryWeight", header = TRUE)
      dryweights <- dplyr::full_join(dryweights, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
    
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "tissue partitioning", header = TRUE)
      partitioning <- dplyr::full_join(partitioning, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
    
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "upscaling", header = TRUE)
      upscaling <- dplyr::full_join(upscaling, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
  
}


####### Import data (CV folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/CV")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/CV', all_dirs, sep='/')

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 


header <- xlsx::read.xlsx(all_file_names[1], sheetName = "individual", rowIndex = 1:2, header = TRUE)
CAV <- tibble(header)


for(l in all_dirs_names) {
  
  setwd(l)
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  for(i in 1:length(all_file_names) ) {
    data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "individual", header = TRUE)
    CAV <- dplyr::full_join(CAV, data_sh) %>% 
      distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
      drop_na(GCUCode)
  }
  
}


####### Import data (FS trees folder) #####

setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/FS_trees")
all_dirs <- list.dirs(path = '.')[-1]
all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/FS_trees', all_dirs, sep='/')

# this to only use Year 1 species for the moment
all_dirs_names <- all_dirs_names[c(-1,-3)]

setwd(all_dirs_names[1])
all_file_names <- list.files(pattern = "*.xlsx") 

header <- xlsx::read.xlsx(all_file_names[1], sheetName = "CURATED_DATA", rowIndex = 1:2, header = TRUE)
IndivTree <- tibble(header)


for(l in all_dirs_names) {
  
  setwd(l)
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  for(i in 1:length(all_file_names) ) {
    
  if( all(all_file_names[i] != 'ESP0049_FS_GS_WP2_FIELD_DATA.xlsx'&
          all_file_names[i] != 'ESP0124_FS_GS_WP2_FIELD_DATA.xlsx' &
          all_file_names[i] != 'ESP0156_FS_GS_WP2_FIELD_DATA.xlsx') ) {
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "CURATED_DATA", header = TRUE)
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

####### Import data (Gmin folder : EMPTY!!!) #####
  
####### Import data (HV folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/HV")
  all_dirs <- list.dirs(path = '.')[-1]
  all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/HV', all_dirs, sep='/')
  
  # this to only use Year 1 species for the moment
  all_dirs_names <- all_dirs_names[c(-1)]
  
  setwd(all_dirs_names[1])
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  header <- xlsx::read.xlsx(all_file_names[1], sheetName = "Sheet1", rowIndex = 1:2, header = TRUE)
  HV <- tibble(header)
  
  for(l in all_dirs_names) {
    
    setwd(l)
    all_file_names <- list.files(pattern = "*.xlsx") 
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "Sheet1", header = TRUE)
      HV <- dplyr::full_join(HV, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
  }
  
  HV <- HV %>%
    dplyr::select(! c( "Filename.scanner"))
  
####### Import data (HV DRY LEAVES folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/HV_dry_samples/Pinus pinaster S1")

  all_file_names <- list.files(pattern = "*.xlsx") 
  
  header <- xlsx::read.xlsx(all_file_names[1], sheetName = "Ind.Measures", rowIndex = 1:2, header = TRUE)
  HV_dry <- tibble(header)
  

    for(i in 1:length(all_file_names) ) {
      
      GCU_name <- strsplit(all_file_names[i],'_')[[1]][1]
      
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "Ind.Measures", header = TRUE)
      data_sh <- data_sh %>%
        mutate(GCUCode = GCU_name)
      
      HV_dry <- dplyr::full_join(HV_dry, data_sh) %>% 
        distinct(.keep_all = TRUE) # this avoids replicating values from previous merges
    
    }
  
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/HV/Pinus pinaster")

  all_file_names <- list.files(pattern = "*.xlsx") 
  
  header <- xlsx::read.xlsx(all_file_names[1], sheetName = "Ind.Measures", rowIndex = 1:2, header = TRUE)
  HV_fresh <- tibble(header)
  
    for(i in 1:length(all_file_names) ) {
      
      GCU_name <- strsplit(all_file_names[i],'_')[[1]][1]
      
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "Ind.Measures", header = TRUE)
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
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/PV")
  all_dirs <- list.dirs(path = '.')[-1]
  all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/PV', all_dirs, sep='/')
  
  setwd(all_dirs_names[1])
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  header <- xlsx::read.xlsx(all_file_names[1], sheetName = "Data_PV", rowIndex = 1:2, header = TRUE)
  PV <- tibble(header)
  
  for(l in all_dirs_names) {
    
    setwd(l)
    all_file_names <- list.files(pattern = "*.xlsx") 
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "Data_PV", header = TRUE)
      PV <- dplyr::full_join(PV, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
  }
  
  
####### Import data (SLA folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/SLA")
  all_dirs <- list.dirs(path = '.')[-1]
  all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/SLA', all_dirs, sep='/')
  
  setwd(all_dirs_names[1])
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  header <- xlsx::read.xlsx(all_file_names[1], sheetName = "SLA_HV", rowIndex = 1:2, header = TRUE)
  SLA <- tibble(header)
  
  for(l in all_dirs_names) {
    
    setwd(l)
    all_file_names <- list.files(pattern = "*.xlsx") 
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "SLA_HV", header = TRUE)
      SLA <- dplyr::full_join(SLA, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
  }
  
  
####### Import data (TLP folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/TLP")
  all_dirs <- list.dirs(path = '.')[-1]
  all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/TLP', all_dirs, sep='/')
  
  setwd(all_dirs_names[1])
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  
  header <- xlsx::read.xlsx(all_file_names[1], sheetName = "Turgor loss point", rowIndex = 1:2, header = TRUE)
    TLP <- tibble(header)
  
  
  for(l in all_dirs_names) {
    
    setwd(l)
    all_file_names <- list.files(pattern = "*.xlsx") 
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "Turgor loss point", header = TRUE)
      TLP <- dplyr::full_join(TLP, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
    
  }
  
  TLP <- TLP %>%
    mutate(Raw_osm  = Measured.Osmometry,     
           Dilution = Sample.Dilution.Coeficient,
           Final_Osm   = Adjusted.Osmometry) %>%
    dplyr::select(! c("Measured.Osmometry", "Sample.Dilution.Coeficient", 
                      "Adjusted.Osmometry",    
                      "Dry.Mass", 'Raw_osm'))
  
####### Import data (WD folder) #####
  
  setwd("D:/Dropbox/WP2/DATA/2-Curated_Data/WD")
  all_dirs <- list.dirs(path = '.')[-1]
  all_dirs_names <- paste('D:/Dropbox/WP2/DATA/2-Curated_Data/WD', all_dirs, sep='/')
  
  setwd(all_dirs_names[1])
  all_file_names <- list.files(pattern = "*.xlsx") 
  
  header <- xlsx::read.xlsx(all_file_names[1], sheetName = "CURATED DATA", rowIndex = 1:2, header = TRUE)
  WD <- tibble(header)
  
  for(l in all_dirs_names) {
    
    setwd(l)
    all_file_names <- list.files(pattern = "*.xlsx") 
    
    for(i in 1:length(all_file_names) ) {
      data_sh <- xlsx::read.xlsx(all_file_names[i], sheetName = "CURATED DATA", header = TRUE)
      WD <- dplyr::full_join(WD, data_sh) %>% 
        distinct(.keep_all = TRUE) %>% # this avoids replicating values from previous merges
        drop_na(GCUCode)
    }
  }
  
  
  WD <- WD %>%
    mutate(TreeCode  = as.factor(TreeCode))
  
####### ANALYSIS CAPACITANCE DATA ####

  partitioning <- partitioning %>%
    mutate(RWD_bark_up = (satur.weight.bark.up - fresh.weight.bark.up) / 
             (satur.weight.bark.up - dry.weight.bark.up),
           RWD_bark_low = (satur.weight.bark.low - fresh.weight.bark.low) / 
             (satur.weight.bark.low - dry.weight.bark.low),
           RWD_wood_up = (satur.weight.wood.up - fresh.weight.wood.up) / 
             (satur.weight.wood.up - dry.weight.wood.up),
           RWD_wood_low = (satur.weight.wood.low - fresh.weight.wood.low) / 
             (satur.weight.wood.low - dry.weight.wood.low)
    ) %>%
    mutate(WP_fresh = (-0.1) * fresh.leaf.WP) %>%
    mutate(WP_satur = (-0.1) * saturated.leaf.WP) %>%
    mutate(Species = as.factor(Species)) %>%
    mutate(country = as.factor(country)) %>%
    mutate(GCUCode = as.factor(GCUCode)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    drop_na(GCUCode)
  
  dryweights <- dryweights %>%
    rename(dry_wgt_stem_tot = dry.weight.branch.stem) %>%
    dplyr::select(country, Species, GCUCode, TreeCode, dry.weight.leaf.WP, 
                  dry.weight.branch.leaf, dry_wgt_stem_tot) %>%
    mutate(Species = as.factor(Species)) %>%
    mutate(country = as.factor(country)) %>%
    mutate(GCUCode = as.factor(GCUCode)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    drop_na(GCUCode)
  
  capacitance <- capacitance %>%
    group_by(GCUCode, TreeCode) %>%
    mutate(water.loss = (first(weight) - weight) / first(weight) ) %>% # subtracts saturated weight
    # mutate_at(c('water.loss'), ~.- nth(., 2))  %>% # -nth(2) subtracts the second number from water loss by group
    replace((.)<0, NA ) %>% # eliminates first negative
    mutate(water.loss = (100) * water.loss) %>%
    mutate(WP = (-0.1) * Water.pot) %>%
    mutate(desiccation.time = replace_na(desiccation.time, 0)) %>%
    mutate(cum.desicc.time = cumsum(desiccation.time)) %>%
    mutate(cum.desicc.time = cum.desicc.time - first(cum.desicc.time) ) %>% # subtracts 1st value
    mutate(CumTime = scale(cum.desicc.time, center = FALSE, scale = TRUE)) %>%
    mutate(Species = as.factor(Species)) %>%
    mutate(country = as.factor(country)) %>%
    mutate(GCUCode = as.factor(GCUCode)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    drop_na(GCUCode) %>% 
    ungroup()
  
  upscaling <- upscaling %>%
    mutate(X..satur.mass.in.leaves = satur.mass.leaves /(satur.mass.bark + satur.mass.wood + satur.mass.leaves)) %>%
    mutate(X..dry.mass.in.leaves = dry.mass.leaves /(dry.mass.bark + dry.mass.wood + dry.mass.leaves)) %>%
    mutate(pct_bark_stem_drymass    = X..dry.mass.bark.in.stem * 100) %>%
    mutate(pct_bark_stem_freshmass  = X..fresh.mass.bark.in.stem * 100) %>%
    mutate(pct_bark_stem_saturmass  = X..satur.mass.bark.in.stem * 100) %>%
    mutate(pct_release_bark    = X..release.bark) %>%
    mutate(pct_release_wood    = X..release.wood) %>%
    mutate(pct_release_leaves  = X..release.leaves) %>%
    mutate(pct_leaf_stem_saturmass = X..satur.mass.in.leaves) %>%
    mutate(pct_leaf_stem_drymass = X..dry.mass.in.leaves) %>%
    mutate(dry_mass_stem = (dry.mass.bark + dry.mass.wood)) %>%
    mutate(dry_mass_branch = (dry.mass.bark + dry.mass.wood + dry.mass.leaves)) %>% 
    dplyr::select(!c(water.loss.wood.sample, water.loss.1.leaf.sample, water.loss.bark.sample,
                     X..dry.mass.bark.in.stem, X..fresh.mass.bark.in.stem, X..satur.mass.bark.in.stem)) %>%
    dplyr::select(!starts_with('fresh')) %>%
    dplyr::select(!c(X..release.bark, X..release.wood, X..release.leaves,
                     X..satur.mass.in.leaves, X..dry.mass.in.leaves)) %>%
    mutate(Species = as.factor(Species)) %>%
    mutate(country = as.factor(country)) %>%
    mutate(GCUCode = as.factor(GCUCode)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    drop_na(GCUCode)
  
  
  HV <- HV %>%
    # leaf in cm2; 0.5 transforms to half the total surface area
    mutate(Leaf.area.HV = 0.5 * Leaf.area.sample * Dry.weight.total /(Dry.weight.sample)) %>%
    #  ub_CSA transformed from mm2 to cm2
    mutate(Uncorr_ub_CSA = (Under.bark.diameter * Under.bark.diameter) * pi / (4 * 100) ) %>%
    mutate(Corr_ub_CSA   = Uncorr_ub_CSA * Ratio.of.active.vases) %>%
    # HV in cm2/cm2
    mutate(Uncorr_HV     = Uncorr_ub_CSA / Leaf.area.HV) %>%
    mutate(Wood_HV       = Corr_ub_CSA / Leaf.area.HV) %>%
    # HV mass in cm2/g
    mutate(Wood_HV_mass  = Corr_ub_CSA / Dry.weight.total) %>%
    #  ob_CSA transformed from mm2 to cm2
    mutate(ov_CSA        = (Over.bark.diameter * Over.bark.diameter) * pi / (4 * 100)) %>%
    mutate(Bark_CSA      = ov_CSA - Uncorr_ub_CSA) %>%
    mutate(Bark_HV       = Bark_CSA / Leaf.area.HV) %>%
    mutate(Bark_HV_mass  = Bark_CSA / Dry.weight.total) %>%
    # SLA in m2/g in total surface area; 0.5 transforms to half the total surface area
    mutate(SLA_from_HV           = 0.5 * Leaf.area.HV / (10000 * Dry.weight.total)) %>%
    mutate(GCUCode = as.factor(GCUCode)) %>%
    mutate(Species = as.factor(Species)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    dplyr::select(!c(Dry.weight.sample, Leaf.area.sample, Huber.Value)) %>%
    drop_na(GCUCode)
  
  WD <- WD %>%
    mutate(Species  = as.factor(Species)) %>%
    mutate(GCUCode = as.factor(GCUCode)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    mutate(Diameter.over.bark = Diameter.over.bark / 10) %>% # from mm to cm
    mutate(Diameter.under.bark = Diameter.under.bark / 10) %>% # from mm to cm
    mutate(bark.CSA = bark.CSA / 100) %>% # from mm2 to cm2
    mutate(wood.CSA = wood.CSA / 100) %>% # from mm2 to cm2
    drop_na(GCUCode)
  
  
  TLP <- TLP %>%
    mutate(Species = as.factor(Species)) %>%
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
        
  CAV <- CAV %>%
    mutate(Species = as.factor(Species)) %>%
    mutate(GCUCode  = as.factor(GCUCode)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    mutate(country = as.factor(country)) %>%
    drop_na(GCUCode)
  
  
  
  PV <- PV %>%
    mutate(Species = as.factor(Species)) %>%
    mutate(GCUCode  = as.factor(GCUCode)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    mutate(country = as.factor(country)) %>%
    mutate(SLA_from_PV = SLA) %>% # in m2/g
    mutate(LMA_from_PV = 1 / SLA) %>% # in g/m2
    mutate(Pi100 = (-1) * Pi100) %>%
    mutate(Pitlp = (-1) * Pitlp) %>%
    select(!c(SLA, LMA)) %>%
    drop_na(GCUCode)
  
  
  
  SLA <- SLA %>%
    mutate(Species  = as.factor(Species)) %>%
    mutate(GCUCode  = as.factor(GCUCode)) %>%
    mutate(TreeCode = as.factor(TreeCode)) %>%
    mutate(country = as.factor(country)) %>%
    drop_na(GCUCode)
  
  
  TimeExpdata <- full_join(SLA, capacitance)
  
  
  TimeExpdata <- full_join(TimeExpdata, dryweights) %>%
    group_by(Species, GCUCode, TreeCode) %>%
    mutate(n.lvs = length(WP)) %>%
    mutate(onelfWP.wgt = dry.weight.leaf.WP / n.lvs) %>%
    # rev add dry mass WP leaves sampled from beginning to end of experiment
    mutate(dry_cumlfWP.wgt = rev(cumsum(onelfWP.wgt))) %>%
    # this dry varying leaf weight useful later on to scale transpiration by actual leaf areas
    mutate(dry_wgt_leaf_tot = dry.weight.branch.leaf + dry_cumlfWP.wgt) %>%
    mutate(leaf_stem_mass_ratio = dry_wgt_leaf_tot / dry_wgt_stem_tot) %>%
    dplyr::select(!c(measure.number, equilibration.time, dry.weight.leaf.WP, n.lvs,
                     onelfWP.wgt, dry.weight.branch.leaf, dry.weight.branch.leaf)) %>%
    drop_na(GCUCode)
  
  
  TimeExpdata <- full_join(TimeExpdata, upscaling) 
  
  TimeExpdata <- full_join(TimeExpdata, partitioning)
  
  TimeExpdata <- full_join(TimeExpdata, HV)
  
  TimeExpdata <- TimeExpdata %>%
    group_by(Species, GCUCode, TreeCode) %>%
    drop_na(GCUCode) %>% 
    mutate(Leaf.area.total = SLA * dry_wgt_leaf_tot) %>%
    mutate(water.loss.LA = (first(weight) - weight) / Leaf.area.total ) %>% # subtracts saturated weight
    mutate(water.loss.mass = (first(weight) - weight) / dry_wgt_leaf_tot ) %>% # subtracts saturated weight
    # mutate_at(c('water.loss'), ~.- nth(., 2))  %>% # -nth(2) subtracts the second number from water loss by group
    # replace((.)<0, NA ) %>% # eliminates first negative
    # gives almost the same result
    # mutate(Cap = water.release.branch / (fresh.leaf.WP-saturated.leaf.WP)) %>%
    mutate(Cap = water.release.branch / (first(WP) - WP_fresh)) %>%
    mutate(Cap_mass = Cap / dry_mass_branch) %>%
    mutate(Cap_LA = Cap / (dry.mass.leaves * SLA)) %>%
    mutate(Cum_water_loss = first(weight) - weight)  %>% # subtracts saturated weight
    mutate(M_br_fresh = satur.mass.branch - Cum_water_loss) %>%
    mutate(M_br_dry = dry.mass.bark + dry.mass.wood + dry.mass.leaves) %>%
    mutate(RWC_branch = (M_br_fresh - M_br_dry) / (satur.mass.branch - M_br_dry))
  
  
    
  
####### Merge all data frames #####


TreeData <- full_join(WD, dryweights)
TreeData <- full_join(TreeData, upscaling)
TreeData <- full_join(TreeData, partitioning)
TreeData <- full_join(TreeData, TLP)
TreeData <- full_join(TreeData, CAV)
TreeData <- full_join(TreeData, PV)
TreeData <- full_join(TreeData, SLA)
TreeData <- full_join(TreeData, HV)


IndivTree <- IndivTree %>%
  mutate(Species = as.factor(Species)) %>%
  mutate(country = as.factor(country)) %>%
  mutate(GCUCode = as.factor(GCUCode)) %>%
  mutate(TreeCode = as.factor(TreeCode)) %>%
  mutate(Asw = pi * (lg_tot^2 - (lg_tot - lg_sapwood)^2) ) %>%
  mutate(Crwn_Sz  = (e_crown + w_crown) * (s_crown + n_crown) ) %>%
  mutate(Crwn_Vol = Crwn_Sz * ht) %>%
  dplyr::select(! c(n_crown, e_crown, s_crown, w_crown,
                    lg_tot, lg_sapwood) ) %>%
  mutate(GCUCode = fct_recode(GCUCode, 'AUPO51' = 'AU_PO_51')) %>%
  drop_na(GCUCode)


TreeData <- full_join(TreeData, IndivTree)


# water mass fractions by tissues
TreeData <- TreeData %>%
  mutate(WtrMsFrct_Lf = (satur.mass.leaves - dry.mass.leaves) / (satur.mass.branch - dry_mass_branch)) %>%
  mutate(WtrMsFrct_bk = (satur.mass.bark - dry.mass.bark)     / (satur.mass.branch - dry_mass_branch)) %>%
  mutate(WtrMsFrct_wd = (satur.mass.wood - dry.mass.wood)     / (satur.mass.branch - dry_mass_branch)) %>%
  mutate(WtrRatio_Lf = (satur.mass.leaves - dry.mass.leaves) / (dry.mass.leaves)) %>%
  mutate(WtrRatio_bk = (satur.mass.bark - dry.mass.bark)     / (dry.mass.bark)) %>%
  mutate(WtrRatio_wd = (satur.mass.wood - dry.mass.wood)     / (dry.mass.wood)) %>%
  mutate(WtrMsTot     = (satur.mass.leaves - dry.mass.leaves) + 
           (satur.mass.bark - dry.mass.bark) + 
           (satur.mass.wood - dry.mass.wood) ) %>%
  mutate(pct_leaf_branch_saturmass = satur.mass.leaves / satur.mass.branch,
         pct_bark_branch_saturmass = satur.mass.bark   / satur.mass.branch,
         pct_wood_branch_saturmass = satur.mass.wood   / satur.mass.branch )


CAP1 <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  # gives almost the same result as following line
  # mutate(Cap = water.release.branch / (fresh.leaf.WP-saturated.leaf.WP)) %>%
  do(as.data.frame(rbind(summary(lm(RWC_branch ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('Std. Error', 't value', 'Pr(>|t|)')) %>%
  rename(Cap_RWC = Estimate) 

# this one crashes on '0 (non-NA) cases'; not sure why (it works if only run on split(.$Species)
# TimeExpdata %>%
#   group_by(Species, GCUCode, TreeCode) %>%
#   # drop_na(GCUCode, WP, RWC_branch) %>% 
#   filter(!(GCUCode=='ESP0360' & TreeCode==4)) %>%
#   split(list(.$Species, .$GCUCode, .$TreeCode)) %>% # some combinations must be empty
#   lapply(., function(x) { summary(lm(RWC_branch ~ WP,
#                              x))$coefficients[-1,-c(3,4)] } ) %>%
#   do.call(rbind, .) %>%
#   data.frame(.)
  

CAP2 <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode) %>% 
  summarise(Cap = meanNA(Cap),
            Cap_mass = meanNA(Cap_mass),
            Cap_LA = meanNA(Cap_LA))



TreeData <- full_join(TreeData, CAP1)
TreeData <- full_join(TreeData, CAP2)

####### EXPORT DATA ####

# by tree
export <- TreeData %>%
  group_by(Species, GCUCode, TreeCode) %>%
  select(cbh, Pi100, Pitlp, P50, Cbulk, Wood_HV, ht, hbc, SLA, Wood.density, Bark.density)

setwd("D:/Dropbox/WP2/DATA")
write.csv(export, file='export.csv', sep = ',')

# by GCU
export2 <- TreeData %>%
  group_by(Species, GCUCode) %>%
  select(cbh, Pi100, Pitlp, P50, Cbulk, Wood_HV, ht, hbc, SLA, Wood.density, Bark.density) %>%
  summarise(across(.cols = is.numeric,
                   .funs = list(Mean = meanNA, CI = sterr),
                   na.rm = TRUE, 
                   .names = "{col}_{fn}"))

export2 <- TreeData %>%
  group_by(Species, GCUCode) %>%
  summarise(CI.cbh    = 1.96 * sterr(cbh), 
            CI.Pi100  = 1.96 * sterr(Pi100), 
            CI.Pitlp  = 1.96 * sterr(Pitlp), 
            CI.P50    = 1.96 * sterr(P50), 
            CI.Cbulk  = 1.96 * sterr(Cbulk), 
            CI.Wood_HV= 1.96 * sterr(Wood_HV), 
            CI.ht     = 1.96 * sterr(ht), 
            CI.hbc    = 1.96 * sterr(hbc), 
            CI.SLA    = 1.96 * sterr(SLA), 
            CI.Wood.density  = 1.96 * sterr(Wood.density), 
            CI.Bark.density  = 1.96 * sterr(Bark.density),
            cbh   = meanNA(cbh), 
            Pi0   = meanNA(Pi100), 
            TLP   = meanNA(Pitlp), 
            P50   = meanNA(P50), 
            Cleaf = meanNA(Cbulk), 
            HV    = meanNA(Wood_HV), 
            ht    = meanNA(ht), 
            hcrown= meanNA(hbc), 
            SLA    = meanNA(SLA), 
            WD     = meanNA(Wood.density), 
            BD     = meanNA(Bark.density))

setwd("D:/Dropbox/WP2/DATA")
write.csv(export2, file='export.csv', sep = ',')


####### EXPORT CAPACITANCE DATA ####
CapRWC_Ind <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  do(as.data.frame(rbind(summary(lm(RWC_branch ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('t value', 'Pr(>|t|)')) %>%
  rename(Cap_RWC = Estimate,
         se_RWC = 'Std. Error') 


CapRWC_Ind <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  do(as.data.frame(rbind(summary(lm(RWC_branch ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('t value', 'Pr(>|t|)')) %>%
  rename(Cap_RWC = Estimate,
         se_RWC = 'Std. Error') 


Capmass_Ind <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  mutate(RWC_mass = RWC_branch / dry_mass_branch) %>%
  do(as.data.frame(rbind(summary(lm(RWC_mass ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('t value', 'Pr(>|t|)')) %>%
  rename(Cap_mass = Estimate,
         se_mass = 'Std. Error') 


CapLA_Ind <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  mutate(RWC_LA   = RWC_branch / (dry.mass.leaves * SLA)) %>%
  do(as.data.frame(rbind(summary(lm(RWC_LA ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('t value', 'Pr(>|t|)')) %>%
  rename(Cap_LA = Estimate,
         se_LA = 'Std. Error') 

Cap_Ind <- full_join(CapRWC_Ind, CapLA_Ind, by = c('Species', 'GCUCode', 'TreeCode'))
Cap_Ind <- full_join(Cap_Ind, Capmass_Ind, by = c('Species', 'GCUCode', 'TreeCode'))




CapRWC_GCU <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  do(as.data.frame(rbind(summary(lm(RWC_branch ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('t value', 'Pr(>|t|)')) %>%
  rename(Cap_RWC = Estimate,
         se = 'Std. Error') %>%
  group_by(Species, GCUCode) %>%
  summarise(Cap_RWC = meanNA(Cap_RWC),
            se_RWC = meanNA(se))

Capmass_GCU <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  mutate(RWC_mass = RWC_branch / dry_mass_branch) %>%
  do(as.data.frame(rbind(summary(lm(RWC_mass ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('t value', 'Pr(>|t|)')) %>%
  rename(Cap_mass = Estimate,
         se = 'Std. Error')  %>%
  group_by(Species, GCUCode) %>%
  summarise(Cap_mass = meanNA(Cap_mass),
            se_mass = meanNA(se))


CapLA_GCU <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  mutate(RWC_LA   = RWC_branch / (dry.mass.leaves * SLA)) %>%
  do(as.data.frame(rbind(summary(lm(RWC_LA ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('t value', 'Pr(>|t|)')) %>%
  rename(Cap_LA = Estimate,
         se = 'Std. Error')  %>%
  group_by(Species, GCUCode) %>%
  summarise(Cap_LA = meanNA(Cap_LA),
            se_LA = meanNA(se))


Cap_GCU <- full_join(CapRWC_GCU, CapLA_GCU, by = c('Species', 'GCUCode'))
Cap_GCU <- full_join(Cap_GCU, Capmass_GCU, by = c('Species', 'GCUCode'))


CapRWC_Spp <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  do(as.data.frame(rbind(summary(lm(RWC_branch ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('t value', 'Pr(>|t|)')) %>%
  rename(Cap_RWC = Estimate,
         se = 'Std. Error') %>%
  group_by(Species) %>%
  summarise(Cap_RWC = meanNA(Cap_RWC),
            se_RWC = meanNA(se))

Capmass_Spp <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  mutate(RWC_mass = RWC_branch / dry_mass_branch) %>%
  do(as.data.frame(rbind(summary(lm(RWC_mass ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('t value', 'Pr(>|t|)')) %>%
  rename(Cap_mass = Estimate,
         se = 'Std. Error')  %>%
  group_by(Species) %>%
  summarise(Cap_mass = meanNA(Cap_mass),
            se_mass = meanNA(se))


CapLA_Spp <- TimeExpdata %>%
  group_by(Species, GCUCode, TreeCode) %>%
  drop_na(GCUCode, WP, RWC_branch) %>% 
  mutate(RWC_LA   = RWC_branch / (dry.mass.leaves * SLA)) %>%
  do(as.data.frame(rbind(summary(lm(RWC_LA ~ WP,data=.))$coefficients[-1,]))) %>%
  select(!c('t value', 'Pr(>|t|)')) %>%
  rename(Cap_LA = Estimate,
         se = 'Std. Error')  %>%
  group_by(Species) %>%
  summarise(Cap_LA = meanNA(Cap_LA),
            se_LA = meanNA(se))


Cap_Spp <- full_join(CapRWC_Spp, CapLA_Spp, by = c('Species'))
Cap_Spp <- full_join(Cap_Spp, Capmass_Spp, by = c('Species'))


library(xlsx)

write.xlsx(as.data.frame(Cap_Ind), file="Synthesis_CAP.xlsx", sheetName="Individual", row.names=FALSE)
write.xlsx(as.data.frame(Cap_GCU), file="Synthesis_CAP.xlsx", sheetName="GCU", append=TRUE, row.names=FALSE)
write.xlsx(as.data.frame(Cap_Spp), file="Synthesis_CAP.xlsx", sheetName="Species", append=TRUE, row.names=FALSE)


####### __________ANOVA ANALYSIS LEAF/WOOD ECONOMICS TRAITS _________________________ #####

My_Theme2 = theme(
  axis.title.x = element_text(size=rel(1.2)),
  axis.text.x = element_text(size=rel(1.2)),
  axis.title.y = element_text(size=rel(1.5)),
  axis.text.y = element_text(size=rel(2)),
  title = element_text(size=rel(2.0)))



# Wood density
{
  
m <- lm(Wood.density  ~ GCUCode, data = TreeData)

# pippo <- TreeData %>% filter(Species=='Pinus pinaster')
# anova(lm(Wood.density ~ GCUCode, data = pippo))
# pippo <- TreeData %>% filter(Species=='Populus nigra')
# anova(lm(Wood.density ~ GCUCode, data = pippo))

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


  lay <- rbind(c(1, 2),
               c(1, 3)
  )
  
  grid.arrange(p0, 
               p1, p2,
               nrow =2, ncol = 2, 
               widths = c(0.04, 1), 
               heights= c(1, 1),
               layout_matrix = lay)
  
  p0 <- grid.text("Wood density, g/cm3", x = 0.5,
                  y = 1.15, just = c("center", "bottom"),
                  gp = gpar(fontsize=24), vp = vp)
  
}

# SLA
{
  
  m <- lm(SLA  ~ GCUCode, data = TreeData)
  
  # pippo <- TreeData %>% filter(Species=='Pinus pinaster')
  # anova(lm(SLA ~ GCUCode, data = pippo))
  # pippo <- TreeData %>% filter(Species=='Populus nigra')
  # anova(lm(SLA ~ GCUCode, data = pippo))
  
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


  
####### __________PCA ANALYSIS ALL TRAITS ___________________________________________ #####


pcr_GCU <- TreeData %>%
  group_by(Species, GCUCode) %>%
  # drop_na(c(
  # #   dry_wgt_stem_tot, dry.mass.bark, dry.mass.leaves,
  # #   satur.mass.bark, satur.mass.leaves, pct_release_bark, pct_release_leaves,
  #   Wood_HV, Bark_HV,
  #   P0, TLP, Cap_RWC, Cap_LA, Cap_mass,
  #   P50, slope, Kmax,
  # #   Wsat, Pi100, tlp, Pitlp, Eft, Eb, Cbulk,
  # #   # cbh, ht, hbc, Asw, Crwn_Sz, Crwn_Vol, 
  #   SLA, 
  # Wood.density, Bark.density
  # )) %>%
  mutate(P0=(-1)*P0,
         TLP=(-1)*TLP,
         P50=(-1)*P50,
         slope=(-1)*slope) %>%
  select(c(
    # dry_wgt_stem_tot, dry.mass.bark, dry.mass.leaves,
    # satur.mass.bark, satur.mass.leaves, pct_release_bark, pct_release_leaves,
    Wood_HV, Bark_HV, 
    P0, TLP, Cap_RWC, Cap_LA, Cap_mass,
    P50, slope, Kmax, 
    # Wsat, Pi100, tlp, Pitlp, Eft, Eb, Cbulk,
    # cbh, ht, hbc,Asw, Crwn_Sz, Crwn_Vol, 
    SLA, 
    Wood.density, Bark.density))  %>%
  summarise(across(.cols = everything(), meanNA)) %>% 
  ungroup() 

pcr_Tree <- TreeData %>%
  drop_na(c(
    Wood_HV, Bark_HV,
    P0, TLP, Cap_RWC, Cap_LA, Cap_mass,
    P50, slope, Kmax,
    SLA,
  Wood.density, Bark.density
  )) %>%
mutate(P0=(-1)*P0,
       TLP=(-1)*TLP,
       P50=(-1)*P50,
       slope=(-1)*slope) %>%
  select(c(Species, GCUCode,
    Wood_HV, Bark_HV, 
    P0, TLP, Cap_RWC, Cap_LA, Cap_mass,
    P50, slope, Kmax, 
    SLA, 
    Wood.density, Bark.density))

summary(princomp(pcr_GCU %>%
                   select(!c(Species, GCUCode)), cor = TRUE))
loadings(princomp(pcr_GCU %>%
                    select(!c(Species, GCUCode)), cor = TRUE))

summary(princomp(pcr_Tree %>%
                   select(!c(Species, GCUCode)), cor = TRUE))

loadings(princomp(pcr_Tree %>%
                    select(!c(Species, GCUCode)), cor = TRUE))

pca_GCU <- cbind(pcr_GCU,
                  data.frame(princomp(pcr_GCU%>%
                                        select(!c(Species, GCUCode)), 
                                      cor = TRUE)$scores[,1:4])) %>%
  rename(Score1 =Comp.1,
         Score2 =Comp.2,
         Score3 =Comp.3,
         Score4 =Comp.4)

pca_Tree <- cbind(pcr_Tree,
             data.frame(princomp(pcr_Tree%>%
                          select(!c(Species, GCUCode)), 
                          cor = TRUE)$scores[,1:4])) %>%
  rename(Score1 =Comp.1,
         Score2 =Comp.2,
         Score3 =Comp.3,
         Score4 =Comp.4)

loads <-  data.frame(princomp(pcr_Tree%>%
                    select(!c(Species, GCUCode)), cor = TRUE)$loadings[1:11,1:4]) %>%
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



pca_Tree %>%
  mutate(Spp = fct_recode(Species, 'Pp'='Pinus pinaster')) %>%
  mutate(Spp = fct_recode(Spp, 'Pn'='Populus nigra')) %>%
  ggplot()  + 
  geom_point(aes(x=Score1/2.0905^2, # divide by variance of eigenvectors
                 y=Score2/1.3263^2,
                 color=Species,
                 shape = Species),
             size=4) +
  geom_point(data =pca_GCU, aes(x=Score1/2.5554^2, # divide by variance of eigenvectors
                 y=-1*Score2/1.5023^2,
                 shape = Species),
             color='black',
             size=6) +
  # geom_text_repel(aes(x=Score1/2.56^2, # divide by variance of eigenvectors
  #                     y=Score2/1.34^2,
  #                     group=Species,
  #                     label = Spp),
  #                 box.padding   = 0.35,
  #                 point.padding = 0.2,
  #                 segment.color = 'white') + 
  geom_text_repel(data=loads, aes(x=Load1,
                                  y=Load2,
                                  label = rowname),
                  size=6,
                box.padding   = 0.35,
                point.padding = 0.5,
                segment.color = 'white') +
  geom_segment(data=loads, aes(x=0,
                               y=0,
                               xend=Load1,
                               yend=Load2),
               color='black',
               arrow = arrow(type = "closed", ends = "last",
                             length=unit(0.3, "cm"))
  ) +
  theme_classic() +
  My_Theme + 
  guides(colour = guide_legend(override.aes = list(size=4))) +
  # xlim(0,10) +
  # ylim(-5,1) +
  labs(title = "Trait covariation") +
  labs(x = expression('PCA Axis 1 (' ~ R^2 ~ '=0.50)'),
       y = expression('PCA Axis 2 (' ~ R^2 ~ '=0.15)'))
  



summary(pcr <- TreeData %>%
          group_by(Species, GCUCode) %>%
          drop_na(c(
           # dry_wgt_stem_tot, dry.mass.bark, dry.mass.leaves,
           # satur.mass.bark, satur.mass.leaves, pct_release_bark, pct_release_leaves,
           Wood_HV, Bark_HV, 
           P0, TLP, Cap,
           P12, P50, P88, slope, Kmax, 
           Wsat, Pi100, tlp, Pitlp, Eft, Eb, Cbulk, 
           SLA, SLA_from_PV,
           cbh, ht, hbc,Asw, Crwn_Sz, Crwn_Vol)) %>%
          select(c(
            # dry_wgt_stem_tot, dry.mass.bark, dry.mass.leaves,
            # satur.mass.bark, satur.mass.leaves, pct_release_bark, pct_release_leaves,
            Wood_HV, Bark_HV, 
            P0, TLP, Cap,
            P12, P50, P88, slope, Kmax, 
            Wsat, Pi100, tlp, Pitlp, Eft, Eb, Cbulk,
            # cbh, ht,
            # hbc,Asw, Crwn_Sz, Crwn_Vol, 
            SLA, SLA_from_PV)) %>%
          princomp(cor = TRUE))


format(loadings(pcr <- TreeData %>%
          drop_na(c(
            # dry_wgt_stem_tot, dry.mass.bark, dry.mass.leaves,
            # satur.mass.bark, satur.mass.leaves, pct_release_bark, pct_release_leaves,
            Wood_HV, Bark_HV, 
            P0, TLP, Cap,
            P12, P50, P88, slope, Kmax, 
            Wsat, Pi100, tlp, Pitlp, Eft, Eb, Cbulk, 
            SLA, SLA_from_PV,
            cbh, ht, hbc,Asw, Crwn_Sz, Crwn_Vol)) %>%
            select(c(
              # dry_wgt_stem_tot, dry.mass.bark, dry.mass.leaves,
              # satur.mass.bark, satur.mass.leaves, pct_release_bark, pct_release_leaves,
              Wood_HV, Bark_HV, 
              P0, TLP, Cap,
              P12, P50, P88, slope, Kmax, 
              Wsat, Pi100, tlp, Pitlp, Eft, Eb, Cbulk,
              # cbh, ht, hbc,Asw, Crwn_Sz, Crwn_Vol, 
              SLA, SLA_from_PV)) %>%
            princomp(cor = TRUE))[,1:6], 
       digits = 3)



TreeData %>%
  ggplot(aes(x=SLA, y=SLA_from_PV), group=Species) + geom_point(aes(colour=Species)) +
  geom_abline(slope = 1, intercept = 0)


TreeData %>%
  group_by(Species, GCUCode) %>%
  summarise(TLP=mean(TLP, na.rm =TRUE),
            Pitlp=mean(Pitlp, na.rm =TRUE),
            P50=mean(P50, na.rm =TRUE)) %>%
  ungroup() -> pippo
  ggplot(pippo, aes(x = TLP, 
             y = Pitlp),
         group = Species) + 
  geom_smooth(method=lm, 
              formula= y ~ x, 
              se=TRUE) + 
  geom_point(aes(color = Species),
             size=3) +
    geom_abline(slope = 1, intercept = 0)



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
  My_Theme
  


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


lay <- cbind(c(1),
             c(2)
)

grid.arrange(p1, p0, 
             nrow =1, ncol = 2, 
             widths = c(1, 1), 
             layout_matrix = lay)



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


####### gamm4 to assess curvilinearity #####

# gamm model gives all straight lines in Pinus, more curved in Populus
fitran <- TimeExpdata %>%
  filter(complete.cases(water.loss)) %>%
  gamm4(water.loss ~ s(WP, m = 2, bs = 'tp', by = as.factor(GCUCode)),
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
  filter(complete.cases(water.loss, CumTime, cum.desicc.time))

# exponential rise to asymptote from the origin
startvec <- c(Asym = 80, lrc = -1)
m0 <- nlmer(water.loss ~ SSasympOrig(cum.desicc.time, Asym, lrc) ~ 
              (Asym|GCUCode:TreeCode) + 
              (lrc|GCUCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 

m0 <- nlmer(water.loss ~ SSasympOrig(cum.desicc.time, Asym, lrc) ~ 
              (Asym + lrc|GCUCode:TreeCode) + 
              (Asym|GCUCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 

startvec <- c(Asym = 80, lrc = -1, c0 = 10)
m0 <- nlmer(water.loss ~ SSasympOff(cum.desicc.time, Asym, lrc, c0) ~ 
              (Asym|GCUCode/TreeCode) + 
               + (lrc + c0|GCUCode),
            data = cap, start = startvec, control=glmerControl(optimizer="bobyqa", 
                                                               optCtrl=list(maxfun=100000)) ) 


# startvec <- c(Asym = 80, xmid = 1, scal = 0.5)
# m0 <- nlmer(water.loss ~ SSlogis(CumTime, Asym, xmid, scal) ~ (Asym|GCUCode/TreeCode) + (xmid|GCUCode),
#             data = cap, start = startvec, control=glmerControl(optimizer="bobyqa",
#                                                                optCtrl=list(maxfun=100000)) )

ranef(m0)
qqmath(m0)
summary(m0)
profile(m0)

with(cap, plot(water.loss, predict(m0) ))
abline(0,1)
with(cap, summary(lm(water.loss ~ predict(m0) )))

m0 <-  lmer(water.loss ~ I(CumTime^2) + CumTime *  
              # satur.mass.bark +
              # satur.mass.wood +
              # satur.mass.leaves +
              # pct_bark_stem_drymass +
              # pct_bark_stem_saturmass +
              dry.mass.bark + # P = 0.0033, but AIC actually worse off
              # dry.mass.wood +
              # dry.mass.leaves +
              # pct_leaf_stem_drymass  + # P = 0.039
              # pct_leaf_stem_saturmass + 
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
# m0 <- nlmer(water.loss ~ SSlogis(CumTime, Asym, xmid, scal) ~ (Asym|GCUCode/TreeCode) + (xmid|GCUCode),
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
              # pct_leaf_stem_drymass  + # P = 0.039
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
  filter(complete.cases(water.loss))
m0 <-  lmer(water.loss~  I(WP^2) + 
              # WP *  
              # # satur.mass.bark +
              # # satur.mass.wood +
              # satur.mass.leaves +
              # # pct_bark_stem_drymass +
              # pct_bark_stem_saturmass +
              # dry.mass.bark + # P = 0.0033, but AIC actually worse off
              # dry.mass.wood +
              # dry.mass.leaves +
              # pct_leaf_stem_drymass  + # P = 0.039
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
  geom_point(aes(y = water.loss)) +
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
  mutate(dry_wgt_leaf_tot = dry.weight.leaf.WP + dry.weight.branch.leaf) %>%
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

p0 <-upscaling %>%
  ggplot(aes(x = dry.mass.bark,
             y = pct_release_bark,
             group = GCUCode,
             color = GCUCode)) +
  geom_point(size=2, show.legend = FALSE)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Bark water release, P. nigra") +
  xlab('Bark dry mass') +
  ylab('water release, %')

p1 <-upscaling %>%
  ggplot(aes(x = dry.mass.wood,
             y = pct_release_wood,
             group = GCUCode,
             color = GCUCode)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15, aes(fill = GCUCode),
              formula= y~poly(x,1),
              se = TRUE, show.legend = FALSE) +
  theme_classic() +
  My_Theme +
  labs(title = "Wood water release, P. nigra") +
  xlab('Wood dry mass') +
  ylab('water release, %')


p2 <-upscaling %>%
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
  labs(title = "Bark water release, P. nigra") +
  xlab('% stem dry mass in bark') +
  ylab('water release, %')



p3 <-upscaling %>%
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
  labs(title = "Wood water release, P. nigra") +
  xlab('% stem dry mass in bark') +
  ylab('water release, %')

grid.arrange(p0, p1, p2, p3)


m0 <-  lmer(pct_release_bark ~ pct_leaf_stem_drymass + dry.mass.wood + dry.mass.bark +
              (1 |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)

ranova(m0, reduce.terms = TRUE)
anova(m0)
summary(m0)
r.squaredGLMM(m0)


m1 <-  lmer(pct_release_wood ~ pct_bark_stem_drymass + dry.mass.wood + pct_leaf_stem_drymass +
              (1 |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)

ranova(m1, reduce.terms = TRUE)
anova(m1)
summary(m1)
r.squaredGLMM(m1)


m2 <-  lmer(water.release.bark ~ dry.mass.bark + pct_leaf_stem_drymass +
              (1 |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)

ranova(m2, reduce.terms = TRUE)
anova(m2)
summary(m2)
r.squaredGLMM(m2)


m3 <-  lmer(water.release.wood ~ dry.mass.wood + dry.mass.bark + pct_leaf_stem_drymass +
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

# water.loss in g, desiccation.time in min; Eimp in mol/s
Eimp = with( TimeExpdata, water.loss / (desiccation.time * 60 * H2O.Molmass) )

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


m0 <-  lmer(log(Wood.density) ~ log(Bark.density) +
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
                 measure.vars = c('Wood.density','Bark.density')) %>%
    mutate(variable = recode(variable, 
                             Wood.density = 'Wood density',
                             Bark.density = 'Bark density'))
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


m0 <-  lmer(log(wood.CSA) ~ log(bark.CSA) +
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
  ggplot(aes(x = (wood.CSA),
             y = (bark.CSA))) +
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
  ggplot(aes(x = (wood.CSA),
             y = (bark.CSA),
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
  mutate(BarkWoodCSARatio = wood.CSA/bark.CSA)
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
            sdWD = sd(Wood.density, na.rm = TRUE),
            CV = 100 * sdWD / mean)
summ_WD$x <- rep(0.5, length(summ_WD$GCUCode))
summ_WD$y <- rep(4, length(summ_WD$GCUCode))

TreeData %>%
  ggplot(aes(Wood.density)) +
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
                 measure.vars = c('Uncorr_ub_CSA','wood.CSA')) %>%
    mutate(variable = recode(variable, 
                             Uncorr_ub_CSA = 'woodCSA.HV',
                             wood.CSA = 'woodCSA.WD')) %>%
    rename(Wood_CSA = value) %>%
    mutate(type = variable) %>%
    mutate(type = recode(type, 
                         woodCSA.HV = 'HV',
                         woodCSA.WD = 'WD')) %>%
    dplyr::select(!variable) 
)

dat.m2 <- tibble(
  reshape2::melt(TreeData, id.vars = c('GCUCode', 'TreeCode'), 
                 measure.vars = c('Bark_CSA', 'bark.CSA')) %>%
    mutate(variable = recode(variable, 
                             Bark_CSA = 'barkCSA.HV',
                             bark.CSA = 'barkCSA.WD')) %>%
    rename(Bark_CSA = value) %>%
    mutate(type = variable) %>%
    mutate(type = recode(type, 
                         barkCSA.HV = 'HV',
                         barkCSA.WD = 'WD')) %>%
    dplyr::select(!variable) 
)




dat.m <- full_join(dat.m1, dat.m2)



dat.m %>%
  ggplot(aes(x = (Wood_CSA),
             y = (Bark_CSA))) +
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
  ggplot(aes(x = (Wood_CSA),
             y = (Bark_CSA),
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




m0 <-  lmer(log(Wood_CSA) ~ log(Bark_CSA) +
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
                 measure.vars = c('Uncorr_ub_CSA','Bark_CSA')) %>%
    mutate(variable = recode(variable, 
                             Uncorr_ub_CSA = 'Wood CSA',
                             Bark_CSA = 'Bark CSA'))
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


m0 <-  lmer(log(Uncorr_ub_CSA) ~ log(Bark_CSA) +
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
             y = (Bark_CSA))) +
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
             y = (Bark_CSA),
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
             y = (Leaf.area.total),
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
             y = (Leaf.area.total),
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


m0 <-  lmer(log(Leaf.area.total) ~ log(Corr_ub_CSA) +
              (1  |GCUCode), 
            na.action = na.omit, 
            data = TreeData, REML = TRUE)
anova(m0)
summary(m0)
AIC(m0)
r.squaredGLMM(m0)
ranova(m0, reduce.terms = TRUE)
confint(m0)


m0 <-  lmer(log(Leaf.area.total) ~ log(Bark_CSA) +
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
  ggplot(aes(x = (Bark_CSA),
             y = (Leaf.area.total),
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
#   selm(water.loss ~ CumTime, 
#        na.action = na.omit, family = 'SN',
#        data = ., method = 'MLE')
# 
# summary(pip)

TimeExpdata %>%
  ggplot(aes(x = WP,
             y = water.loss,
             color = Species)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',formula=y~poly(x,2)) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance") +
  xlab('Water potential, MPa') +
  ylab('water loss, % of satur weight')

TimeExpdata %>%
  ggplot(aes(x = WP,
             y = water.loss.mass,
             color = Species)) +
  geom_point(size=2)  +
  geom_smooth(method='lm',formula=y~poly(x,2)) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance") +
  xlab('Water potential, MPa') +
  ylab('% water loss / leaf mass')

TimeExpdata %>%
  ggplot(aes(x = WP,
             y = water.loss.LA,
             color = Species)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~poly(x,2),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance P. nigra") +
  xlab('Water potential, MPa') +
  ylab('% water loss / leaf area') 

TimeExpdata %>%
  ggplot(aes(x = WP,
             y = water.loss.LA)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~poly(x,2),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance P. nigra") +
  xlab('Water potential, MPa') +
  ylab('water loss, relative to branch leaf area') +
  # ylim(0, 0.03) +
facet_wrap(vars(GCUCode))

TimeExpdata %>%
  ggplot(aes(x = cum.desicc.time,
             y = water.loss)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~log(x),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance P. nigra") +
  xlab('time, min') +
  ylab('water loss, % of saturated weight') +
  facet_wrap(vars(GCUCode))


TimeExpdata %>%
  ggplot(aes(x = cum.desicc.time,
             y = WP)) +
  geom_point(size=2)  +
  geom_smooth(method='lm', alpha = .15,
              formula= y~log(x),
              se = TRUE) +
  theme_classic() +
  My_Theme +
  labs(title = "Branch capacitance P. nigra") +
  xlab('time, min') +
  ylab('water potential, MPa') +
  facet_wrap(vars(GCUCode))



####### HV Needle shrinkage calcs #####

HV_compare <- HV_compare %>%
  mutate(Area2= ((2 * thickness + diameter)/4 * pi + diameter) * length) %>%
  select(!Area2) %>%
  rename(TreeCode = Tree.number)

# HV_compare %>%
#   ggplot(aes(x=Area, y=Area2, group=GCUCode))+
#   geom_point(aes(color=GCUCode))
# 
# 
# HV_compare %>%
#   ggplot(aes(x=Area, y=Area2, group=status))+
#   geom_point(aes(color=status))

HV_mean <- HV_compare %>%
  group_by(GCUCode, TreeCode, status) %>%
  summarise(Area = meanNA(Area),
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
HV_mean %>%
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
