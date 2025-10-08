#### libraries ##
{
  
  library(conflicted)
  library(jsonlite)
  library(tidyverse)
  library(ggplot2)
  library(pcaMethods)
  library(reshape)
  library(ggcorrplot)
  library(ggrepel)
  library(ggtext)
  library(nlme)
  library(lme4)
  library(lmerTest)
  library(remef) # needed for adjusting random effects by removing certain effects
  library(sjPlot) # needed to plot random effects
  library(MuMIn)   # For r2(), AIC, AICc, BIC
  # library(r2glmm)   # For r2()
  library(broom.mixed)   # For tidy() on lmer models
  library(performance)   # For r2()
  library(gridExtra)
  library(grid)
  library(cowplot)
  library(scales)
  library(zoo)
  # library(smatr)
  # library(segmented)
  library(brms)
  library(openxlsx)
  # required to use laplace algorythm in brms
  install.packages("cmdstanr", repos = c("https://mc-stan.org/r-packages/", getOption("repos")))
  library(cmdstanr)
  install_cmdstan()  # downloads CmdStan
  
  options(brms.backend = "cmdstanr")
  
  
  meanNA   <- function(x) mean(x, na.rm=TRUE)
  meanNAN  <- function(x) mean(na.omit(x))
  sdNA     <- function(x) sqrt(var(x,na.rm=TRUE))
  sterr    <- function(x) sqrt(var(x,na.rm=TRUE)/length(na.omit(x)))
  medianNA <- function(x) median(x, na.rm=TRUE)
  maxNA    <- function(x) max(x, na.rm=TRUE)
  minNA    <- function(x) min(x, na.rm=TRUE)
  MinNA    <- function(x) if(x>0) { x - min(x, na.rm=TRUE) } else {x=0 }
  
  
  conflicts_prefer(dplyr::filter)
  conflicts_prefer(dplyr::rename)
  conflicts_prefer(dplyr::lag)
  conflicts_prefer(dplyr::select)
  conflicts_prefer(lubridate::setdiff)
  conflicts_prefer(lmerTest::lmer)
  
  
  # formatting for plotting
  My_Theme = theme(
    axis.title.x = element_text(size=rel(1.0)),
    axis.text.x  = element_text(size=rel(1.5)),
    axis.title.y = element_text(size=rel(1.0)),
    axis.text.y  = element_text(size=rel(1.5)),
    title = element_text(size=rel(1.0)))
  
  
  
}

#### import cap data ##
{
  
  # curr.dir <- 'D:/Mencuccini Dropbox/Maurizio Mencuccini/WP2/DATA/2-Curated_data/CAP'
  curr.dir <- 'C:/Users/m.mencuccini/Mencuccini Dropbox/Maurizio Mencuccini/WP2/DATA/2-Curated_data/CAP'
  
  all_dirs <- list.dirs(path = curr.dir)[-1]
  # all_dirs_names <- paste('D:/Mencuccini Dropbox/Maurizio Mencuccini/WP2/DATA/2-Curated_data/CAP', 
  #                         substring(all_dirs, first = 3), sep='/')
  # 
  # all_dirs_names <- all_dirs_names[-2] # excludes Picea abies
  # all_dirs_names <- all_dirs_names[-5] # excludes Quercus robur
  
  setwd(all_dirs[1])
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
  
  
  
  for(l in all_dirs) {
    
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
        mutate(TreeCode = as.factor(as.numeric(TreeCode))) %>% 
        mutate(des_time = as.numeric(if_else(as.character(des_time) == "overnight", "720", 
                                             as.character(des_time))))
      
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
  
  
  
}


### DATA MANIPULATION ####
{
  
  ####### ANALYSIS CAPACITANCE DATA
  ####### CAPACITANCE ####
  capacitance <- capacitance %>%
    group_by(species, GCUCode, TreeCode) %>%
    drop_na(GCUCode) %>% 
    replace((.)<0, NA ) %>% # eliminates first negative
    mutate(WP = (-0.1) * water_pot) %>%
    mutate(desiccation.time = replace_na(des_time, 0)) %>%
    mutate(cum.desicc.time = cumsum(des_time)) %>%
    mutate(cum.desicc.time = cum.desicc.time - first(cum.desicc.time) ) %>% # subtracts 1st value
    mutate(CumTime = scale(cum.desicc.time, center = FALSE, scale = TRUE)) %>%
    mutate(frc_weight = weight / first(weight) ) %>% # subtracts 1st value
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
  
}


### FINAL DATA FRAMES ####
{
  
####### TimeExpdata ####

TimeExpdata <- full_join(capacitance, dryweights) %>%
  group_by(species, GCUCode, TreeCode) %>%
  dplyr::select(!c(measure_num, eq_time, '1/wp', notes)) %>%
  drop_na(GCUCode) %>%
  ungroup()


thresholds <- tibble(
  species = as.character(unique(TimeExpdata$species)),
  # threshold = c(-0.227, -0.241, -0.189, -0.367, -0.50, -0.208, -0.33, -0.214, -0.271, -0.230)
  threshold = c(-0.5, -0.5, -0.5, -0.5, -0.5, -0.5, -0.5, -0.5, -0.5, -0.5)
)


TimeExpdata <- TimeExpdata  %>%
  left_join(thresholds, by = "species") %>%
  filter(WP < threshold)

}


# apply bayesian segmented regression
{
   conflicts_prefer(brms::ar)
  conflicts_prefer(brms::loo)
  conflicts_prefer(brms::ma)
  conflicts_prefer(brms::ngrps)
  conflicts_prefer(dplyr::collapse)
  conflicts_prefer(dplyr::combine)
  conflicts_prefer(purrr::discard)
  conflicts_prefer(tidyr::expand)
  conflicts_prefer(tidyr::pack)
  conflicts_prefer(tidyr::smiths)
  conflicts_prefer(tidyr::unpack)
  conflicts_prefer(purrr::flatten)
  conflicts_prefer(readr::col_factor)
  conflicts_prefer(lubridate::intersect)
  conflicts_prefer(lubridate::stamp)
  conflicts_prefer(lubridate::union)
  conflicts_prefer(lme4::lmList)
  conflicts_prefer(lmerTest::step)
  conflicts_prefer(remef::partial)
  conflicts_prefer(cowplot::plot_grid)
  conflicts_prefer(cowplot::save_plot)
  conflicts_prefer(ggplot2::Position)
  
  
  TimeExpdata_noNA <- TimeExpdata %>% 
    drop_na(WP, frc_weight)
  
  
  # Custom piecewise function
  formula <- bf(
    frc_weight ~ (WP <= psi) * (beta0 + beta1 * WP) +
      (WP > psi)  * (beta0 + beta1 * psi + beta2 * (WP - psi)),
    # beta0 + beta1 + beta2 + psi ~ 1 + (1 | species/GCUCode/TreeCode),
    beta0 + beta1 + beta2 ~ 1 + (1 | species/GCUCode),
    psi ~ 1 + (1 | species/GCUCode),  # psi varies by GCU
    nl = TRUE
  )
  
  
  priors <- c(
    prior(normal(-3, 0.5), nlpar = "psi", ub = 0),
    prior(normal(1, 0.2), nlpar = "beta0"),
    prior(normal(0.2, 1), nlpar = "beta1"),
    prior(normal(0.2, 1), nlpar = "beta2")
  )
  
 
  
  # Fit model
  fit <- brm(
    formula = formula,
    data = TimeExpdata_noNA,
    prior = priors,
    algorithm = "pathfinder",
    backend = "cmdstanr",   # as opposed to standard backend = 'rstan' 
    # Laplace approximation gives uncertainty estimates, but much faster than 
    # MCMC and works for hierarchical models:
    seed = 123,
    # warmup = 5000,
    # iter = 10000,
    # sample_prior = TRUE,
    # thin = 5,
    chains = 4,
    # cores = 4,
    # cores = getOption("mc.cores", 4),
    # control = list(adapt_delta = 0.99)
    init = function() list(beta0 = 1, beta1 = 0.2, beta2 = 0.2, psi = -2)
  )
  
  # Posterior summaries per tree
  summary(fit)
  
  # Or get full posterior samples
  posterior <- as_draws_df(fit)
  
  # Summarized random effects for psi at the tree level
  ranef(fit)$`species:GCUCode:TreeCode`[, , "psi_Intercept"]
  
  # Or combine with species and plot info:
  posterior_summary <- coef(fit)$`species:GCUCode`[, , "psi_Intercept"]
  
  
  
  
}