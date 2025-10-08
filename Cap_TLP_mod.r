
# Load data, libraries and functions
{
  cap <- read.csv('D:/Dropbox/WP2/R routines/output/TimeExpdata.csv')
  
  library(minpack.lm)
  library(tidyverse)
  library(fitplc)
  library(MuMIn)
  library(lme4)
  library(segmented)
  library(conflicted)
  library(emmeans)
  library(multcomp)
  
  conflict_prefer("select", "dplyr")
  conflict_prefer("mutate", "dplyr")
  conflict_prefer("filter", "dplyr")
  
  
  lp <- function(x, a, b, c, d, jp, jp2) {
    if_else(
      condition = x < jp,
      true = a + b * x,
      false = if_else(
        condition = x > jp2,
        true = a + b * jp + c * (jp2 - jp) + d * (x - jp2),
        false = a + b * jp  + c * (x - jp) )
    )
  }
  
  lp_exp <- function(x, alfa, beta, c, d, jp) {
    if_else(
      condition = x < jp,
      true  = alfa * x ^ (-1 * beta),
      false = alfa * (jp) ^ beta + c * ( x - jp) + d * ( x - jp)^2 )
  }

  # Synclair and Venables equation  
  lp_S_and_V <- function(x, y, a, b, c) {
      y  = a * (1 - x / b )^-1 - exp( - c * x)
  }
  
  '%!in%' <- function(x,y)!('%in%'(x,y))
  
  meanNA   <- function(x) mean(x, na.rm=TRUE)
  meanNAN  <- function(x) mean(na.omit(x))
  sdNA     <- function(x) sqrt(var(x,na.rm=TRUE))
  sterr    <- function(x) sqrt(var(x,na.rm=TRUE)/length(na.omit(x)))
  
  My_Theme = theme(
    axis.title.x = element_text(size=rel(1.0)),
    axis.text.x  = element_text(size=rel(1.5)),
    axis.title.y = element_text(size=rel(1.0)),
    axis.text.y  = element_text(size=rel(1.5)),
    title = element_text(size=rel(2.0)))
  
  
  
}

# Is there a TLP in branches?
# first it fits a negative exponential curve. Then it fits a piece-wise regression with a first
# negative exponential and a second linear segment past TLP. Finally, it compares the first 
# against the second model.

# routine to calculate RWD @ tlp from piece-wise regression by TreeCode
# CONCLUSION: only in a few cases, the piece-wise regression is better than the exponential curve
{
  list_spp <- cap %>% 
    select(species) %>% 
    drop_na(species) %>% 
    pull(.) %>% 
    unique(.)
  
  coefs <- tibble(species =NA, GCUCode =NA, TreeCode =NA, intcp =NA, b=NA, d =NA, brk_pt= NA) %>%
    mutate(species = as.character(species),
           GCUCode = as.character(GCUCode),
           TreeCode = as.numeric(TreeCode),
           intcp = as.numeric(intcp),
           b = as.numeric(b),
           d = as.numeric(d),
           brk_pt = as.numeric(brk_pt))
  
  i=1
  
  for(j in list_spp) {
    
    gcu_codes <- cap %>%
      filter(species== j) %>%
      drop_na(GCUCode, inv_postv_WP, RWD_branch) %>%
      select(GCUCode) %>%
      pull(.) %>%
      unique(.)
    
    for(l in gcu_codes) {
      
      print(l)
      tree_codes <- cap %>%
        filter(species==j & GCUCode==l) %>%
        drop_na(GCUCode, TreeCode, inv_postv_WP, RWD_branch) %>%
        select(TreeCode) %>%
        pull(.) %>%
        unique(.)
      
      for(m in tree_codes) {
        
        print(m)
        
        pippo <- cap %>%
          filter(species== j & GCUCode==l & TreeCode == m) %>%
          select(inv_postv_WP, RWD_branch) %>%
          drop_na(inv_postv_WP, RWD_branch) %>%
          rename(x = RWD_branch, 
                 y = inv_postv_WP)
        
        if( length(pippo$x)>0 ) {
          
          cstart <- with(pippo, as.numeric(exp(lm(log(y) ~ x)$coefficients[1])))
          bstart <- with(pippo, as.numeric(    lm(log(y) ~ x)$coefficients[2]))
          
          # attempts two set of starting values and samples intercept before giving up
          count <- 0
          repeat {
            # repeat 100 times to resample from different starting values for b and c
            if (count == 100) break
            count <- count + 1
            smpl_int <- rnorm(n=1, mean=cstart, sd=10)
            smpl_b   <- rnorm(n=1, mean=bstart, sd=abs(0.20 * bstart))
            
            fit.try <- try(nlsLM(formula = y ~ lp_exp(x, int, b0, d0, jp),
                                 data = pippo,
                                 control = nls.lm.control(maxiter = 1000),
                                 start = list(int = smpl_int,
                                              b0  = smpl_b,
                                              d0  = -0.02,
                                              jp  = 15)), 
                           silent=TRUE)
            
            if(count==1) fit <- lm(log(y) ~ x, pippo)
            
            # if check 1=TRUE, fit_try becomes fit only if it is better than old fit
            # and if breakpoint is in sensible range
            else if('try-error' %!in% class(fit.try) & 'try-error' %!in% class(fit)) {
              if( as.numeric(logLik(fit.try)) > as.numeric(logLik(fit)) & 
                  summary(fit.try)$coefficients['jp','Estimate']>0)
                fit <- fit.try
            }
          }
          
          if ('try-error' %in% class(fit) ) {
            
            coefs[i,'species']   <- j
            coefs[i,'GCUCode']   <- l
            coefs[i, 'TreeCode'] <- m
            coefs[i,'intcp']  <- NA
            coefs[i,'b']      <- NA
            coefs[i,'d']      <- NA
            coefs[i,'brk_pt'] <- NA
            
          } else  {
            if( 'nls' %in% class(fit) ) {
              
              coefs[i,'species']   <- j
              coefs[i,'GCUCode'] <- l
              coefs[i, 'TreeCode'] <- m
              coefs[i,'intcp']  <- smpl_int
              coefs[i,'b']      <- summary(fit)$coefficients['b0','Estimate']
              coefs[i,'d']      <- summary(fit)$coefficients['d0','Estimate']
              coefs[i,'brk_pt'] <- summary(fit)$coefficients['jp','Estimate']
              
            } else {
              
              coefs[i,'species']   <- j
              coefs[i,'GCUCode'] <- l
              coefs[i, 'TreeCode'] <- m
              coefs[i,'intcp']  <- summary(fit)$coefficients['(Intercept)','Estimate']
              coefs[i,'b']      <- summary(fit)$coefficients['x','Estimate']
              coefs[i,'d']      <- NA
              coefs[i,'brk_pt'] <- NA
              
            }
          }
          
          print(pippo %>%
                  ggplot(aes(y = y, x = x)) +
                  labs(title = j,
                       subtitle = l,
                       tag = m) +
                  geom_point())
          i=i+1
        } else {
          
          coefs[i,'species']   <- j
          coefs[i,'GCUCode']   <- l
          coefs[i, 'TreeCode'] <- m
          coefs[i,'intcp']  <- NA
          coefs[i,'b']      <- NA
          coefs[i,'d']      <- NA
          coefs[i,'brk_pt'] <- NA
          
        }
      }
    }
  }
}

# routine to calculate RWD @ tlp from piece-wise regression by GCUCode
# CONCLUSION: the piece-wise regression is NEVER better than the exponential curve
{
  list_spp <- cap %>% 
    select(species) %>% 
    drop_na(species) %>% 
    pull(.) %>% 
    unique(.)
  
  coefs <- tibble(species =NA, GCUCode =NA, alfa =NA, beta=NA, c = NA, d =NA, brk_pt= NA) %>%
    mutate(species = as.character(species),
           GCUCode = as.character(GCUCode),
           alfa = as.numeric(alfa),
           beta = as.numeric(beta),
           c = as.numeric(c),
           d = as.numeric(d),
           brk_pt = as.numeric(brk_pt))
  
  i=1
  
  for(j in list_spp) {
    
    gcu_codes <- cap %>%
      filter(species == j) %>%
      drop_na(GCUCode, inv_postv_WP, RWD_branch) %>%
      select(GCUCode) %>%
      pull(.) %>%
      unique(.)
    
    for(l in gcu_codes) {
      
      print(l)
      
      pippo <- cap %>%
        filter(species== j & GCUCode==l) %>%
        select(WP, RWC_branch) %>%
        mutate(WP = (-1) * WP) %>%
        drop_na(WP, RWC_branch) %>%
        rename(x = RWC_branch, 
               y = WP)
      
      if( length(pippo$x)>0 ) {
        
        alfastart <- pippo %>%
          filter(x==1) %>%
          pull(y) %>%
          meanNA(.)
        
        bstart <- 0.25 # assumed quarter-power scaling of volume to crevice's r
        
        # attempts two set of starting values and samples intercept before giving up
        count <- 0
        repeat {
          # repeat 100 times to resample from different starting values for b and c
          if (count == 100) break
          count <- count + 1
          smpl_int <- rnorm(n=1,mean=cstart, sd=abs(0.20 * cstart))
          smpl_b   <- rnorm(n=1,mean=bstart, sd=abs(0.20 * bstart))
          
          fit.try <- try(nlsLM(formula = y ~ lp_exp(x, alfa, beta, c0, d0, jp),
                               data = pippo,
                               control = nls.lm.control(maxiter = 1000),
                               start = list(alfa = alfastart,
                                            beta = smpl_b,
                                            c0 = 0.02,
                                            d0 = -0.2,
                                            jp= 0.80)), 
                         silent=TRUE)
          
          if(count==1) fit <- lm(y ~ log(x), pippo)
          
          # if check=TRUE, fit_try becomes fit only if it is better than old fit
          else if('try-error' %!in% class(fit.try) & 'try-error' %!in% class(fit)) {
            if( as.numeric(logLik(fit.try)) > as.numeric(logLik(fit)) )
              fit <- fit.try
          }
        }
        
        if ('try-error' %in% class(fit) ) {
          
          coefs[i,'species']   <- j
          coefs[i,'GCUCode']   <- l
          coefs[i,'alfa']   <- NA
          coefs[i,'beta']   <- NA
          coefs[i,'a']      <- NA
          coefs[i,'d']      <- NA
          coefs[i,'brk_pt'] <- NA
          
        } else  {
          if( 'nls' %in% class(fit) ) {
            
            coefs[i,'species']   <- j
            coefs[i,'GCUCode']   <- l
            coefs[i,'alfa']   <- summary(fit)$coefficients['alfa','Estimate']
            coefs[i,'beta']   <- summary(fit)$coefficients['beta','Estimate']
            coefs[i,'c']      <- summary(fit)$coefficients['c0','Estimate']
            coefs[i,'d']      <- summary(fit)$coefficients['d0','Estimate']
            coefs[i,'brk_pt'] <- summary(fit)$coefficients['jp','Estimate']
            
          } else {
            
            coefs[i,'species']   <- j
            coefs[i,'GCUCode']   <- l
            coefs[i,'alfa']  <- summary(fit)$coefficients['(Intercept)','Estimate']
            coefs[i,'beta']      <- summary(fit)$coefficients['log(x)','Estimate']
            coefs[i,'c']      <- NA
            coefs[i,'d']      <- NA
            coefs[i,'brk_pt'] <- NA
            
          }
        }
        
        print(pippo %>%
                ggplot(aes(y = y, x = x)) +
                labs(title = j,
                     subtitle = l,
                     tag = m) +
                geom_point())
        i=i+1
        
      } else {
        
        coefs[i,'species']   <- j
        coefs[i,'GCUCode']   <- l
        coefs[i,'alfa']   <- NA
        coefs[i,'b']      <- NA
        coefs[i,'c']      <- NA
        coefs[i,'d']      <- NA
        coefs[i,'brk_pt'] <- NA
        
      }
    }
  }
}


# routine to calculate 3-phase moisture release curves from segmented regression by GCUCode
# CONCLUSION: the piece-wise regression is NEVER better than the exponential curve
{
  list_spp <- cap %>% 
    dplyr::select(species) %>% 
    drop_na(species) %>% 
    pull(.) %>% 
    unique(.)
  
  coefs <- tibble(species =NA, GCUCode =NA, slope1 =NA, slope2=NA, slope3 = NA, brk_pt1 =NA, brk_pt2= NA) %>%
    mutate(species = as.character(species),
           GCUCode = as.character(GCUCode),
           slope1 = as.numeric(slope1),
           slope2 = as.numeric(slope2),
           slope3 = as.numeric(slope3),
           brk_pt1 = as.numeric(brk_pt1),
           brk_pt2 = as.numeric(brk_pt2))
  
  i=1
  
  for(j in list_spp) {
    
    gcu_codes <- cap %>%
      filter(species == j) %>%
      drop_na(GCUCode, inv_postv_WP, RWD_branch) %>%
      select(GCUCode) %>%
      pull(.) %>%
      unique(.)
    
    for(l in gcu_codes) {
      
      print(l)
      
      pippo <- cap %>%
        filter(species== j & GCUCode==l) %>%
        select(WP, RWC_branch) %>%
        mutate(WP = (-1) * WP) %>%
        drop_na(WP, RWC_branch)
      
      if( length(pippo$WP)>0 ) {
        
        out.lm <- lm( RWC_branch ~ WP, data = pippo)
        
        # attempts two set of starting values
        low_bd  <- 0.30
        high_bd <- 1.50
        count <- 0

        repeat {
          # repeat 100 times to resample from different starting values for b and c
          if (count == 20) break
          count <- count + 1
          
          if(count==1) fit <- lm( RWC_branch ~ WP, pippo)
          
          smpl_loq  <- rnorm(n = 1, mean=low_bd,  sd = abs(0.20 * low_bd))
          smpl_high <- rnorm(n = 1, mean=high_bd, sd = abs(0.20 * high_bd))

          fit.try <- try(segmented(out.lm, seg.Z = ~ WP, psi = c(smpl_loq, smpl_high) ), # 2 breakpoints
                         silent=TRUE)
          
          # if check=TRUE, fit_try becomes fit only if it is better than old fit
          if('try-error' %!in% class(fit.try) ) {
            
            # do not penalise for number of parameters and only if slopes <0 
            if( as.numeric(logLik(fit.try)) > as.numeric(logLik(fit)) & all(slope(fit.try)$WP[,'Est.']<0) )
              fit <- fit.try
          }
        }
        
        if ('try-error' %in% class(fit) ) {
          
          coefs[i,'species'] <- j
          coefs[i,'GCUCode'] <- l
          coefs[i,'slope1']  <- NA
          coefs[i,'slope2']  <- NA
          coefs[i,'slope3']  <- NA
          coefs[i,'brk_pt1'] <- NA
          coefs[i,'brk_pt2'] <- NA
          
        } else  {
          
          if( 'segmented' %!in% class(fit) ) {
            
            coefs[i,'species'] <- j
            coefs[i,'GCUCode'] <- l
            coefs[i,'slope1']  <- NA
            coefs[i,'slope2']  <- NA
            coefs[i,'slope3']  <- NA
            coefs[i,'brk_pt1'] <- NA
            coefs[i,'brk_pt2'] <- NA
            
          } else {
            
          coefs[i,'species']  <- j
          coefs[i,'GCUCode']  <- l
          coefs[i,'slope1']   <- slope(fit)$WP['slope1','Est.']
          coefs[i,'slope2']   <- slope(fit)$WP['slope2','Est.']
          coefs[i,'slope3']   <- slope(fit)$WP['slope3','Est.']
          coefs[i,'brk_pt1']  <- fit$psi['psi1.WP', 'Est.']
          coefs[i,'brk_pt2']  <- fit$psi['psi2.WP', 'Est.']
          
          }
        }
        
        print(pippo %>%
                mutate(fit = predict(fit) ) %>%
                ggplot(aes(y = RWC_branch, x = WP)) +
                labs(title = j,
                     subtitle = l) +
                geom_point() +
                geom_line( aes(x = WP,
                               y = fit)
                )
              )

        i=i+1
        
      } else {
        
        coefs[i,'species'] <- j
        coefs[i,'GCUCode'] <- l
        coefs[i,'slope1']  <- NA
        coefs[i,'slope2']  <- NA
        coefs[i,'slope3']  <- NA
        coefs[i,'brk_pt1'] <- NA
        coefs[i,'brk_pt2'] <- NA
        
      }
    }
  }
}


# extraction of TLP, Pi0, etc., from regression
{
coefs$brk_pt
coefs$intcp
coefs$TLP <- 1 / (with(coefs, intcp * ( b * brk_pt) ) )


coefs %>%
  group_by(species, GCUCode, TreeCode) %>%
  filter(TLP>0) %>%
  ggplot(aes(brk_pt,
             fill = species)) +
  geom_freqpoly(aes(color=species), position='identity', size=2, bins=10)


coefs %>%
  group_by(species, GCUCode) %>%
  select(!TreeCode) %>%
  summarise(across(
    where(is.numeric),
    list(mn = meanNA, CI = sterr),
    .names = '{col}_{fn}')) %>%
  filter(TLP_mn>0) %>%
  ggplot(aes(TLP_mn,
             fill = species)) +
  geom_freqpoly(aes(color=species), position='identity', size=2, bins=10)
}

coefs %>%
  group_by(species, GCUCode) %>%
  ggplot(aes(x= slope1,
             y= slope2,
             group=GCUCode,
             color=species)) +
  geom_point(size = 2) +
  # geom_smooth(method = 'lm', aes(colour=GCUCode)) +
  theme_classic() +
  My_Theme +
  # theme(legend.position="none") +
  geom_abline(intercept = 0, slope = 1) +
  labs(title = "Three-phase wood moisture release") +
  labs(x = 'Capillary capacitance',
       y = 'living cells capacitance') 

coefs %>%
  group_by(species) %>%
  select(!GCUCode) %>%
  summarise(across(
    where(is.numeric),
    list(mn = meanNA, CI = sterr),
    .names = '{col}_{fn}')) 

# all three slopes vary by species (esp., 1 and 2), whereas break_pts do not vary
with(coefs, Anova(lm(slope1 ~ species)))
with(coefs, Anova(lm(slope2 ~ species)))
with(coefs, Anova(lm(slope3 ~ species)))
with(coefs, Anova(lm(brk_pt1 ~ species)))
with(coefs, Anova(lm(brk_pt2 ~ species)))

with(coefs, cld(emmeans(lm(slope1 ~ species), specs = 'species')))
with(coefs, cld(emmeans(lm(slope2 ~ species), specs = 'species')))
with(coefs, cld(emmeans(lm(slope3 ~ species), specs = 'species')))
with(coefs, cld(emmeans(lm(brk_pt1 ~ species), specs = 'species')))
with(coefs, cld(emmeans(lm(brk_pt2 ~ species), specs = 'species')))

cap %>%
  group_by(species, GCUCode) %>%
  ggplot(aes(x= Cum_water_loss,
             y= WP,
             group=GCUCode,
             color=GCUCode)) +
  geom_point() +
  # geom_smooth(method = 'lm', aes(colour=GCUCode)) +
  theme_classic() +
  My_Theme +
  theme(legend.position="none") +
  labs(title = "Branch water storage") +
  labs(x = 'Cumulative water loss',
       y = 'Water potential') +
  theme(
    strip.text.x = element_text(size = 14, face = "bold.italic"),
    strip.text.y = element_text(size = 14, face = "bold.italic") ) +
  facet_wrap(~ species)

# routine to calculate PV from nonlinear regression by GCUCode (Sinclair & Venables equation)
# CONCLUSION: this curve not suitable for our purposes, because curvature goes in opposite direction
{
  list_spp <- cap %>% 
    select(species) %>% 
    drop_na(species) %>% 
    pull(.) %>% 
    unique(.)
  
  coefs <- tibble(species =NA, GCUCode =NA, TreeCode =NA, a =NA, b=NA, c =NA) %>%
    mutate(species = as.character(species),
           GCUCode = as.character(GCUCode),
           TreeCode = as.numeric(TreeCode),
           a = as.numeric(a),
           b = as.numeric(b),
           c = as.numeric(c))
  
  i=1
  
  for(j in list_spp) {
    
    print(j)
    
    gcu_codes <- cap %>%
      filter(species== j) %>%
      drop_na(GCUCode, WP, Cum_water_loss) %>%
      select(GCUCode) %>%
      pull(.) %>%
      unique(.)
    
    for(l in gcu_codes) {
      
      print(l)
      
      tree_codes <- cap %>%
        filter(species==j & GCUCode==l) %>%
        drop_na(GCUCode, TreeCode, inv_postv_WP, RWD_branch) %>%
        select(TreeCode) %>%
        pull(.) %>%
        unique(.)
      
      for(m in tree_codes[1]) {
        
        print(m)
        
        pippo <- cap %>%
          filter(species== j & GCUCode==l & TreeCode == m) %>%
          select(species, GCUCode, TreeCode, WP, Cum_water_loss, weight) %>%
          mutate(WP = (-1) * WP ) %>%
          drop_na(WP, Cum_water_loss) %>%
          rename(x = Cum_water_loss, 
                 y = WP)
        
        if( length(pippo$x)>0 ) {
          
          astart <- with(pippo, as.numeric(exp(lm(log(y) ~ x)$coefficients[1])))
          cstart <- (-1) * with(pippo, as.numeric(    lm(log(y) ~ x)$coefficients[2]))
          W0      <- pippo %>% 
            group_by(species, GCUCode, TreeCode) %>%
            mutate(W0 = first(weight)) %>% 
            summarise(W0= meanNA(W0), .groups = 'drop') %>%
            select(W0) %>%
            pull(.)
          
          # attempts two set of starting values and samples intercept before giving up
          count <- 0
          repeat {
            # repeat 100 times to resample from different starting values for b and c
            if (count == 100) break
            count <- count + 1
            
            smpl_int <- rnorm(n=1,mean=astart, sd=abs(0.20 * astart))
            smpl_c   <- rnorm(n=1,mean=cstart, sd=abs(0.20 * cstart))
            
            fit.try <- try(nlsLM(formula = y ~ lp_S_and_V(x, y, a0, b, c0),
                                 data = pippo,
                                 control = nls.lm.control(maxiter = 1000),
                                 start = list(a0 = smpl_int,
                                              b  = W0,
                                              c0 = smpl_c)), 
                           silent=TRUE)
            
            if(count==1) fit <- lm(log(y) ~ x, pippo)
            
            # if check=TRUE, fit_try becomes fit only if it is better than old fit
            else if('try-error' %!in% class(fit.try) & 'try-error' %!in% class(fit)) {
              if( as.numeric(logLik(fit.try)) > as.numeric(logLik(fit)) )
                fit <- fit.try
            }
          }
          
          if ('try-error' %in% class(fit) ) {
            
            coefs[i,'species']   <- j
            coefs[i,'GCUCode']   <- l
            coefs[i,'TreeCode']  <- m
            coefs[i,'a']  <- NA
            coefs[i,'b']  <- NA
            coefs[i,'c']  <- NA

          } else  {
            if( 'nls' %in% class(fit) ) {
              
              coefs[i,'species']   <- j
              coefs[i,'GCUCode']   <- l
              coefs[i,'TreeCode']  <- m
              coefs[i,'a']  <- summary(fit)$coefficients['a0','Estimate']
              coefs[i,'b']  <- W0
              coefs[i,'c']  <- summary(fit)$coefficients['c0','Estimate']

            } else {
              
              coefs[i,'species']   <- j
              coefs[i,'GCUCode']   <- l
              coefs[i,'TreeCode']  <- m
              coefs[i,'a']  <- summary(fit)$coefficients['(Intercept)','Estimate']
              coefs[i,'b']  <- NA
              coefs[i,'c']  <- summary(fit)$coefficients['x','Estimate']

            }
          }
          
          print(pippo %>%
                  mutate(y = (-1) * y) %>%
                  rename(WP = y) %>%
                  rename(Water_loss = x) %>%
                  ggplot(aes(y = 1/WP, x = Water_loss)) +
                  scale_y_reverse() + 
                  labs(title = j,
                       subtitle = l,
                       tag = m) +
                  geom_point())
          i=i+1
          
        } else {
          
          coefs[i,'species']   <- j
          coefs[i,'GCUCode']   <- l
          coefs[i,'TreeCode']  <- m
          coefs[i,'a']  <- NA
          coefs[i,'b']  <- NA
          coefs[i,'c']  <- NA

        }
      }
    }
  }
  }

coefs <- coefs %>%
  rename(Psi0 = a)


cap <- cap %>% 
  drop_na(water_pot, weight, RWD_branch) %>%
  group_by(species, GCUCode, TreeCode) %>%
  mutate(std_weight = weight / first(weight)) %>%
  ungroup()


# routine to calculate PV from fitplc package; not so useful ####
fitc <- fitconds(dfr = cap, varnames=c(K="water_pot", WP="RWD_branch"),
                 group="species", WP_Kmax = -0.3, random = GCUCode)

fitc <- fitconds(dfr = cap, group="species", Kmax = 30, random = GCUCode/TreeCode, 
                 # rescale_Px = TRUE,
                 varnames=c(K="water_pot", WP="std_weight"))
plot(fitc, plotrandom=TRUE)

fitc <- fitconds(dfr = cap %>%
                   filter(species == 'Pinus sylvestris'), 
                 group="GCUCode", 
                 Kmax = 30,
                 # WP_Kmax = 0.75,
                 random = 'TreeCode', 
                 # rescale_Px = TRUE,
                 maxIter = 1000,
                 varnames=c(K="water_pot", WP="std_weight"))
summary(fitc)
plot(fitc, plotrandom=TRUE)

# routine to calculate PV from standard Weibull directly from nlme; excellent fit ####
#                _______________ y = Asym - Drop * exp(-exp(lrc) * x ^ pwr) ____________
# however, Weibull fits two asymptotes at both ends, which implies slope=0 at the extremes
# also, it fits the inverse relationship (of WP=f(RWC) ), instead of RWC=f(WP), which gives C

prefit <- nls(water_pot ~ SSweibull(RWC_branch, Asym, Drop, lrc, pwr), data = cap)

m0 <- nlme(water_pot ~ SSweibull(RWC_branch, Asym, Drop, lrc, pwr),
             fixed = Asym + Drop + lrc + pwr ~ 1,
             random =  Drop + lrc ~ 1|species/GCUCode/TreeCode,
             start = c(Asym = coef(prefit)['Asym'], 
                       Drop = coef(prefit)['Drop'], 
                       lrc  = coef(prefit)['lrc'], 
                       pwr  = coef(prefit)['pwr']),
             data = cap)
anova(m0)
summary(m0)
fixef(m0)
r.squaredGLMM(m0)

# routine to calculate PV from inverted Weibull directly from nlme; excellent fit ####

Inv_Weib <- function(x, Drop, lrc, pwr) {
  
  # ( ( log(Drop) - log(x - Asym) ) / exp(lrc) ) ^(1/pwr)
  # some simplifications to inverted formula to achieve convergence

    ( ( Drop - log(x ) ) / exp(lrc) ) ^(1/pwr)
  
  }


# fit is excellent; only minor problem is r=1 for random effect corr(Drop,lrc) at species level
m1 <- nlme(RWC_branch ~ Inv_Weib(water_pot, Drop, lrc, pwr),
           fixed = Drop + lrc + pwr ~ 1,
           random =  Drop + lrc ~ 1|species/GCUCode/TreeCode,
           control=nlmeControl(opt="nlminb", maxIter = 10000, msMaxIter = 1000, 
                               returnObject = TRUE,
                               msVerbose = TRUE),
           start = c(Drop = log((-1) * fixef(m0)['Drop']), 
                     lrc = fixef(m0)['lrc'], 
                     pwr = fixef(m0)['pwr']),
           data = cap)

anova(m1)
summary(m1)
fixef(m1)

# fit is excellent. Not exactly clear why plot at Tree level sometimes bumpy
# if model stops at GCUCode level (no random TreeCode), no problems in plotting
cap %>%
  mutate(fit = predict(m1) ) %>%
  group_by(species, GCUCode) %>%
  ggplot(aes(y = RWC_branch, x = water_pot, group = TreeCode, color = GCUCode)) +
  geom_point() +
  geom_line( aes(x = water_pot,
                 y = fit)
  ) + 
  theme(legend.position="none") +
  scale_y_reverse() +
  scale_x_reverse()

  cap %>%
  mutate(fit = predict(m1) ) %>%
  group_by(species, GCUCode) %>%
  ggplot(aes(y = RWC_branch, x = fit, group = TreeCode, color = GCUCode)) +
  geom_point() +
  theme(legend.position="none") +
  geom_abline(slope = 1, intercept = 0)

summary(lmer(log(s_mass_leaves) ~ log(d_mass_leaves) + (1 |species/GCUCode/TreeCode),
           # control=nlmeControl(opt="nlminb", maxIter = 10000, msMaxIter = 1000,
           #                     returnObject = TRUE,
           #                     msVerbose = TRUE),
           data = cap))
