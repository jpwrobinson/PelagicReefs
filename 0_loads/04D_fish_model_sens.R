# Script to refit models under different y / x methods
source('Fig3_func.R')
load('results/mod_planktivore_metabolic.rds')
load('results/mod_herbivore_metabolic.rds')

# 1. Metabolic rates standardised to common temperature (300K SST)
crep300K<-read.csv(file = 'data/metabolic/crep_site_metabolic_rates_300K.csv') 

new_plank<-plank_scaled %>% 
  left_join(crep300K %>% select(SITEVISITID, PLANKTIVORE)) %>% 
  mutate(planktivore_metab = PLANKTIVORE)

new_herb<-herb_scaled %>% 
  left_join(crep300K %>% select(SITEVISITID, PRIMARY)) %>% 
  mutate(herbivore_metab = PRIMARY)

# refit with new y
mod_plank_setSST <- update(m2_plank, newdata = new_plank, backend = "cmdstanr", cores = 4)
mod_herb_setSST <- update(m2_herb, newdata = new_herb, backend = "cmdstanr", cores = 4)

# 2. For sites with estimated bathymetry values
new_plank<-plank_scaled %>% 
  select(-bathy_site_distance_m) %>% 
  left_join(depth %>% select(SITEVISITID, bathy_site_distance_m)) %>% 
  filter(bathy_site_distance_m == 0)

new_herb<-herb_scaled %>% 
  select(-bathy_site_distance_m) %>% 
  left_join(depth %>% select(SITEVISITID, bathy_site_distance_m)) %>% 
  filter(bathy_site_distance_m == 0)

dim(new_plank) # 1853
dim(plank_scaled) # 3622

dim(new_herb) # 1853
dim(herb_scaled) # 3622

mod_plank_realBathy <- update(mod_plank_setSST, newdata = new_plank, cores=4)
mod_herb_realBathy <- update(mod_herb_setSST, newdata = new_herb, cores=4)


gSST<-fig3_run(mod_plank_setSST, mod_herb_setSST, xlab = "Effect on fish-assemblage respiration rate\n[SST fixed to 300 K]")
gBathy<-fig3_run(mod_plank_realBathy, mod_herb_realBathy, xlab = "Effect on fish-assemblage respiration rate\n[excluding gap-filled bathymetry sites]")


pdf(file = 'fig/FigureSX_fishmod_sens.pdf', height=6.5, width=10)
plot_grid(gSST, gBathy, nrow = 2, labels = c('a', 'b'))
dev.off()
