source('0_loads/00_plot_theme.R')

# Climatological covariates from Gove et al. 2013
island<-readxl::read_excel('data/crep_oceanographic/Gove2013_pone.0061974.s005.xlsx', sheet=2) %>% 
  clean_names() %>% 
  mutate(island = recode(island, 'French Frigate Shoals' = 'French Frigate',
                         'Pearl & Hermes Reef' = 'Pearl & Hermes'))

region_df<-island %>% distinct(island, region) %>% 
  mutate(region2 = ifelse(str_detect(region, 'Haw*'), 'Hawaiian islands', region),
         region2 = ifelse(str_detect(region, 'Mari*'), 'Mariana islands', region2),
         region2 = ifelse(str_detect(island, 'John*'), 'Hawaiian islands', region2),
         region2 = ifelse(str_detect(island, 'Baker|Howland|Swains'), 'Phoenix', region2),
         region2 = ifelse(str_detect(island, 'Palmyra|Jarvis|Kingman'), 'Line islands', region2))

island2<-readxl::read_excel('data/crep_oceanographic/Gove2013_pone.0061974.s005.xlsx', sheet=3) %>% 
  clean_names() %>% 
  mutate(island = island_name, 
         geomorphic_type = ifelse(str_detect(island_type, 'island',), 'Island', 'Atoll'),
         island = recode(island, 'French Frigate Shoals' = 'French Frigate',
                         'Pearl & Hermes Reef' = 'Pearl & Hermes'))

# richardson bathymetry
site_bathy<-read.csv('data/richardson_2023/richardson_crep_site_slope_400m_mean.csv') %>% 
  rename(island = ISLAND) %>% select(-REGION) %>% 
  mutate(island_group = ifelse(island %in% c('Maui', 'Lanai', 'Molokai', 'Lanai', 'Kahoolawe'), 'Maui_C', island),
         island_group = ifelse(island %in% c('Saipan', 'Tinian', 'Aguijan'), 'Saipan_C', island_group),
         island_group = ifelse(island %in% c('Ofu & Olosega', 'Tau'), 'Tau_C', island_group))

# This is island level covariates 
island<- 
  left_join(island, island2 %>% select(-island_name, -island_type, -latitude, -longitude)) %>%
  left_join(site_bathy) %>% 
  left_join(island_cols) %>% 
  mutate(island_group = ifelse(island %in% c('Maui', 'Lanai', 'Molokai', 'Kahoolawe'), 'Maui_C', island),
         island_group = ifelse(island %in% c('Saipan', 'Tinian', 'Aguijan'), 'Saipan_C', island_group),
         island_group = ifelse(island %in% c('Ofu & Olosega', 'Tau'), 'Tau_C', island_group))


# Read in island complex level covariates
island_C<-readxl::read_excel('data/crep_oceanographic/Gove2013_pone.0061974.s005.xlsx', sheet=4) %>% 
  clean_names() %>% select(-region) %>% 
  mutate(island_group = recode(location_name, 'French Frigate Shoals' = 'French Frigate',
                               'Pearl & Hermes Reef' = 'Pearl & Hermes',
                               'Maui, Lanai, Molokai, Lanai, Kahoolawe' = 'Maui_C',
                               'Saipan, Tinian, Aguijan' = 'Saipan_C',
                               'Ofu, Olosega, Tau' = 'Tau_C'))

island_complex<-left_join(
  island %>% group_by(island_group, region) %>% 
    summarise(across(c(sst_mean:irradiance_einsteins_m2_d1_mean), ~ mean(.x))),
  island_C %>% select(-location_name, -location_code)) %>% 
  left_join(island_cols)

## Nihoa doesn't have bathymetry but does have reef and island area in a separate table
island_complex$reef_area[island_complex$island_group=='Nihoa']<-island$reef_area[island$island=='Nihoa']
island_complex$geomorphic_type[island_complex$island_group=='Nihoa']<-island$geomorphic_type[island$island=='Nihoa']
island_complex$lat[island_complex$island_group=='Nihoa']<-island$latitude[island$island=='Nihoa']
island_complex$lon[island_complex$island_group=='Nihoa']<-island$longitude[island$island=='Nihoa']
island_complex$population_status[island_complex$island_group=='Nihoa']<-'U'

# add site level bathymetry from Richardson
island_complex<-left_join(island_complex,
  island %>% group_by(island_group) %>% 
    summarise(across(c(SITE_SLOPE_400m, var_slope), ~ mean(.x))))

# pdf(file = 'fig/ime_crep/site_vs_island_slope.pdf', height=6, width=10)
# print(
#   ggplot(island_complex, aes(bathymetric_slope, SITE_SLOPE_400m)) + geom_point() +
#     geom_text(aes(label = island_group), size=2.5, vjust=-.5) +
#     labs(x = 'Island slope (Gove)', y = 'Mean site slope (Richardson)')
# )
# dev.off()
# 
## add area covariates
island<-island %>% rename(land_area_km2 = land_area, reef_area_km2 = reef_area)

ic_land<-island %>% group_by(island_group) %>% summarise(land_area_km2 = sum(land_area_km2))
island_complex<-island_complex %>% 
  left_join(ic_land %>% select(island_group, land_area_km2)) %>% 
  rename(reef_area_km2 = reef_area)

## Island shapefiles
islands_dat <- read.csv("ime_island_crep_lat_lon.csv")

# shapefiles from https://www.sciencebase.gov/catalog/item/63bdf25dd34e92aad3cda273
# Global Islands database from USGS
# Sayre, R., 2023, Global Islands: U.S. Geological Survey data release, https://doi.org/10.5066/P91ZCSGM.
# https://gkhub.earthobservations.org/records/5wg96-bvv84?package=7yjze-2g558

# islands_big <- st_read("spatial/usgs_islands/usgs_globalislandsv2_bigislands.shp")
# islands_small <- st_read("spatial/usgs_islands/usgs_globalislandsv2_smallislands.shp")
# islands_verysmall <- st_read("spatial/usgs_islands/usgs_globalislandsv2_verysmallislands.shp")
#
# islands <- bind_rows(islands_big, islands_small, islands_verysmall)
# st_write(islands, "spatial/usgs_islands/merged/islands.shp")

# islands<-st_read("data/spatial/usgs_islands/merged/islands.shp")
# 
# # filter islands. doing this manually to catch all islands. atolls are missed and excluded.
# lister<-islands_dat$island
# islands2<-islands %>%  filter(Name_USGSO %in% lister) %>%
#         mutate(island = Name_USGSO) %>%
#         filter(!island %in% c('Baker', 'Rose', 'Johnston'))
# 
# islands3<-islands %>%
#     filter(NAME_wcmcI %in% c('Howland', 'Alamagan', 'Swains', 'Tau', 'Laysan', 'Nihoa', 'Johnston')) %>%
#     mutate(island = NAME_wcmcI)
# 
# # Maug - multiple islands but drop those caught from Belize
# maug<-islands %>% filter(str_detect(NAME_wcmcI, 'Maug')) %>% filter(!str_detect(NAME_wcmcI, 'Mauger')) %>% mutate(island = 'Maug')
# 
# # NWHI
# necker<-islands %>% filter(str_detect(NAME_wcmcI, 'Mokumanamana')) %>% mutate(island = 'Necker')
# 
# # combine Ofu & Oloesega
# ofu<-islands %>% filter(NAME_wcmcI %in% c('Nuusilaelae Island', 'Olosega')) %>% mutate(island = 'Ofu & Olosega')
# 
# # Nuusilaelae Island is misnamed in island database. Confirmed with map plots that it is Ofu.
# # islands %>% filter(str_detect(NAME_wcmcI, 'Manua'))
# 
# # checked Baker is correct lat-lon (out of 18 possible Bakers)
# baker<-islands %>% filter(NAME_wcmcI == 'Baker' & OBJECTID == 799) %>% mutate(island='Baker')
# 
# sf_use_s2(FALSE) # geometry issue with some islands in database
# atolls <- c("Kure", "Midway", "Pearl & Hermes", "French Frigate", "Kingman", "Palmyra", 'Rose')
# pts <- islands_dat %>% filter(island %in% atolls) %>%
#     st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) %>%
#     st_transform(st_crs(islands))
# 
# # All islets within ~20 km of the lat lon midpoint
# hits <- st_is_within_distance(pts, islands, dist = 20e3)
# 
# atoll_poly <- map(seq_len(nrow(pts)), \(i) {
#     if (length(hits[[i]]) == 0) return(NULL)
#     g <- st_union(st_geometry(islands)[hits[[i]]])
#     st_sf(island = pts$island[i],
#           n_islets = length(hits[[i]]),
#           geometry = st_concave_hull(g, ratio = 0.3))   # close the lagoon
# }) %>% bind_rows()
# 
# # Kingman has no hits
# setdiff(atolls, atoll_poly$island)
# 
# ## now Kingman, using reef area
# reef <- st_read("data/spatial/14_001_WCMC008_CoralReefs2018_v4_1/01_Data/WCMC008_CoralReef2018_Py_v4_1.shp")
# 
# kxy <- st_coordinates(st_transform(filter(pts, island == "Kingman"), 4326))
# box <- st_as_sfc(st_bbox(c(xmin = kxy[1] - 0.3, xmax = kxy[1] + 0.3,
#                            ymin = kxy[2] - 0.3, ymax = kxy[2] + 0.3),
#                          crs = st_crs(reef)))
# 
# reef_k <- reef[lengths(st_intersects(reef, box)) > 0, ] %>%
#     st_cast("MULTIPOLYGON") %>%
#     st_cast("POLYGON")
# 
# reef_k <- reef_k[lengths(st_intersects(reef_k, box)) > 0, ]   # keep only Kingman's polygons - this shp has multipolygons across trop pacific
# nrow(reef_k)
# 
# kingman_poly <- reef_k %>%
#     st_transform(3832) %>%
#     st_make_valid() %>%
#     st_union() %>%
#     st_concave_hull(ratio = 0.3) %>%
#     st_sf(island = "Kingman", n_islets = 0,
#           shape_source = "UNEP-WCMC coral reef extent", geometry = .)
# 
# sf_use_s2(TRUE)
# 
# atoll_poly <- bind_rows(atoll_poly, kingman_poly %>% st_transform(st_crs(atoll_poly)))
# 
# # check atolls match up
# for(i in 1:length(atoll_poly$island)){
#     print(
#         mapview::mapview(st_transform(atoll_poly[i,], 4326), zcol = "island", alpha.regions = 0.15,
#                 map.types = "Esri.WorldImagery")
#     )}
# 
# # bind and merge for each island
# sf_use_s2(FALSE)
# isl_dat<-bind_rows(islands2, islands3, maug, necker, ofu, baker, atoll_poly) %>%
#     left_join(islands_dat) %>%
#     st_make_valid() %>%
#     group_by(island) %>%
#     summarise(across(where(~ !inherits(.x, "sfc")), first),   # keep first value of other columns
#               do_union = TRUE, .groups = "drop") %>%
#     st_cast("MULTIPOLYGON")                # same geometry type for every row
# 
# sf_use_s2(TRUE)
# isl_dat %>% dim # 39 islands
# 
# # save isl_dat
# saveRDS(isl_dat, file = 'data/noaa_island_shp.rds')

# mapview::mapview(st_transform(islands3 %>% filter(island=='Johnston'), 4326), zcol = "island", alpha.regions = 0.15,
#                                  map.types = "Esri.WorldImagery")

                 