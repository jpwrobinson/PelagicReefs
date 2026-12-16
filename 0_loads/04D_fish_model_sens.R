# Script to refit models under different y / x methods
load('results/mod_planktivore_metabolic.rds')

#1. Metabolic rates standardised to common temperature (300K SST)
crep300K<-read.csv(file = 'data/metabolic/crep_site_metabolic_rates_300K.csv') 

new_plank<-plank_scaled %>% 
  left_join(crep300K %>% select(SITEVISITID, PLANKTIVORE)) %>% 
  mutate(planktivore_metab = PLANKTIVORE)

# refit with new y
mod_setSST <- update(m2_plank, newdata = new_plank)

# 2. For sites with estimated bathymetry values
new_plank<-plank_scaled %>% 
  select(-bathy_site_distance_m) %>% 
  left_join(depth %>% select(SITEVISITID, bathy_site_distance_m)) %>% 
  filter(bathy_site_distance_m == 0)

dim(new_plank) # 1853
dim(plank_scaled) # 3622

mod_realBathy <- update(m2_plank, newdata = new_plank)