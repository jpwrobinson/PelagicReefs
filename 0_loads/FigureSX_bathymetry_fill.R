source('00_crep_metabolic.R')

dists<-depth %>% distinct(region, island, SITEVISITID, bathy_site_distance_m)
stats<-dists %>% 
    group_by(region) %>% summarise(totalN = n_distinct(SITEVISITID), fillN = n_distinct(SITEVISITID[bathy_site_distance_m > 0])) %>% 
    ungroup() %>% mutate(prop_filled = round(fillN / totalN * 100, 1))

pdf(file = 'fig/FigureSX_CREP_bathymetry_fill.pdf', height=4, width=9)
ggplot(dists %>% filter(bathy_site_distance_m > 0), aes(bathy_site_distance_m)) + 
    geom_histogram() +
    facet_grid(~region) +
    labs(x = 'Distance from nearest site with measured bathymetry, m', y = 'Number of sites')
dev.off()
