
# Long-term monthly means for ocean mixed layer depth below sea surface (m) for 1991-2020
# 0.333 degree latitude x 1.0 degree longitude global grid (418x360)
# 74.5S - 64.5N, 0.5E - 359.5E

# this is the long-term monthly mean
mld<-terra::rast('data/godas/dbss_obml.mon.ltm.1991-2020.nc')

# align geometries (wrap sf object latitude)
isl <- isl %>% st_transform(terra::crs(mld)) %>% 
    st_shift_longitude()

isl_mercator <- isl %>% st_transform(terra::crs(mld_crep))
# set buffer around islands
buf <- st_buffer(isl_mercator, dist = 16000)  # 8km (ie the size of a pixel) (but either side of the polygon so double it)


# crop extent
crep_extent <- terra::ext(min(latlon$lon)-5, max(latlon$lon)+5, min(latlon$lat)-5, max(latlon$lat)+5)

# Read directly from NOAA via HTTPS [shell script using wget in godas folder]
file.list <- list.files('data/godas', pattern = 'dbss_obml')
file.list <- setdiff(file.list, 'dbss_obml.mon.ltm.1991-2020.nc')


# Note that GODAS is 1deg resolution. Is this relevant?


mld_vals_m<-numeric()
for (i in 1:length(file.list)){
    nc<-terra::rast(paste0('data/godas/', file.list[i]))
    yr<-str_split_fixed(file.list[i], '\\.', 3)[,2]
    nc <- terra::crop(nc, crep_extent) 
    
    # project for buffer and metres
    nc <- terra::project(nc, "EPSG:3857")      # Project to web Mercator (meters)
    
    # loop through time points and extract each island MLD
    vals<-terra::extract(nc, buf,  touches = TRUE, bind=TRUE,
        fun = function(x) {
            c(mean = mean(x, na.rm = TRUE))
        }) %>% as.data.frame() %>% 
        pivot_longer(-c(island:geomorphic_type), names_to = 'month', values_to = 'mld') %>%
        mutate(month_num = as.numeric(str_replace_all(month, 'dbss_obml_', '')),
               month = month.abb[month_num],
               year = yr)
    
    mld_vals_m<-rbind(mld_vals_m, vals)
    print(paste0('Completed ', i))
}

# get template of cells etc.
vals <- terra::extract(nc$dbss_obml_1, buf, touches = TRUE, bind=TRUE, 
                       fun = function(x) {
                           c(mean = mean(x, na.rm = TRUE),
                             sd   = sd(x, na.rm = TRUE),
                             median = median(x, na.rm = TRUE),
                             n_cells = n_distinct(x[!is.na(x)]),
                             na_cells = n_distinct(x[is.na(x)]))
                       }) %>% as.data.frame() %>% 
    distinct(island, REGION, dbss_obml_1,dbss_obml_1.1, dbss_obml_1.2, dbss_obml_1.3, dbss_obml_1.4) 

names(vals)[c(3:7)]<-c('mean', 'sd', 'median', 'n_cells', 'na_cells')

godas<-mld_vals_m %>% 
    mutate(median = NA, sd = NA, mean = mld, time = as.Date(paste(year, month_num, '01', sep='-')), dataset='GODAS') %>% 
    select(island, REGION, mean, sd, median, time, dataset) %>% 
    left_join(vals %>% select(island, n_cells, na_cells)) %>% 
    select(island, REGION, mean, sd, median, n_cells, na_cells, time, dataset)

write.csv(godas, file = 'data/godas/mld_godas_1990_2024.csv', row.names=FALSE)
