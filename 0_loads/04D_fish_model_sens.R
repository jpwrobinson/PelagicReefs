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

# estimate bathymetry slopes 

mods <- list(
    org_plank = m2_plank,
    new_plank = mod_plank_realBathy,
    org_herb = m2_herb,
    new_herb = mod_herb_realBathy
)

bathy_summ <- imap_dfr(mods, \(m, nm) {
    m |>
        spread_draws(b_site_bathy_400m) |>
        median_qi(b_site_bathy_400m, .width = 0.95) |>
        mutate(model = nm, .before = 1)
})

# model     b_site_bathy_400m .lower .upper .width .point .interval
# <chr>                 <dbl>  <dbl>  <dbl>  <dbl> <chr>  <chr>    
# 1 org_plank             0.282 0.209   0.351   0.95 median qi       
# 2 new_plank             0.289 0.176   0.402   0.95 median qi       
# 3 org_herb              0.150 0.0976  0.203   0.95 median qi       
# 4 new_herb              0.118 0.0291  0.206   0.95 median qi  