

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
  
  
