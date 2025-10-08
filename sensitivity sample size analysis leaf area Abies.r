
curr.dir <- setwd('C:/Users/Maurizio Mencuccini/Downloads')
abies <- read.csv('Leaf Area Tests.csv')

abies <- abies %>%
  mutate(group = 
           ifelse(Set==1 | Set==2, 'A', 
                  ifelse(Set==3| Set==4, 'B', 'C'))) %>% 
  mutate(pool = 
           ifelse(Set==1 | Set==2 | Set==3, 'A', 'B')) 

# groups of 10 averaged 6 times
tens <- abies %>% 
  group_by(branch) %>% 
  slice_sample(n=2) %>% 
  summarise(area_mn = mean(Leaf.area),
            thck_mn = mean(thickness),
            vol_mn = mean(volume),
            area_se = sterr(Leaf.area),
            thck_se = sterr(thickness),
            vol_se = sterr(volume)) %>% 
  mutate(area_cv = area_se/area_mn*100,
         thck_cv = thck_se/thck_mn*100,
         vol_cv = vol_se/vol_mn*100)

# groups of 20 averaged 3 times
twenties <- abies %>% 
  group_by(branch, pool) %>% 
  summarise(area_mn = mean(Leaf.area),
            thck_mn = mean(thickness),
            vol_mn = mean(volume),
            area_se = sterr(Leaf.area),
            thck_se = sterr(thickness),
            vol_se = sterr(volume)) %>% 
  mutate(area_cv = area_se/area_mn*100,
         thck_cv = thck_se/thck_mn*100,
         vol_cv = vol_se/vol_mn*100) %>% 
  ungroup() %>% 
  group_by(branch) %>% 
  slice_sample(n=2) %>% 
  summarise(area_cv = mean(area_cv),
            thck_cv = mean(thck_cv),
            vol_cv = mean(vol_cv))

# groups of 30 averaged 2 times
thirties <- abies %>% 
  group_by(branch, group) %>% 
  summarise(area_mn = mean(Leaf.area),
            thck_mn = mean(thickness),
            vol_mn = mean(volume),
            area_se = sterr(Leaf.area),
            thck_se = sterr(thickness),
            vol_se = sterr(volume)) %>% 
  mutate(area_cv = area_se/area_mn*100,
         thck_cv = thck_se/thck_mn*100,
         vol_cv = vol_se/vol_mn*100) %>% 
  group_by(branch) %>% 
  slice_sample(n=2) %>% 
  summarise(area_cv = mean(area_cv),
            thck_cv = mean(thck_cv),
            vol_cv = mean(vol_cv))

