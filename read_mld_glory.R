library(sf)

# get reef lat lon and island shapes
source('0_loads/00_islands.R')
isl<-readRDS('data/noaa_island_shp.rds') # shapefiles
latlon<-data.frame(lon = island$longitude, lat = island$latitude, 
                   REGION = island$region,
                   island_group=island$island_group, island=island$island)
# align projection systems - longitude wrap
latlon$lon<-ifelse(latlon$lon < 0, 360+latlon$lon, latlon$lon)

# read mld, extract time
# Global Ocean Physics Reanalysis
# GLORYS12V1 product is the CMEMS global ocean eddy-resolving (1/12° horizontal resolution, 50 vertical levels) reanalysis 
mld<-terra::rast('data/glorys/cmems_mod_glo_phy_my_0.083deg_P1M-m_mlotst_118.33E-289.42E_49.33S-56.58N_1993-01-01-2026-02-01.nc')
times<-terra::time(mld)

# align geometries (wrap sf object latitude)
isl <- isl %>% st_transform(terra::crs(mld)) %>% 
  st_shift_longitude()

# plot tester
crep_extent <- terra::ext(min(latlon$lon)-5, max(latlon$lon)+5, min(latlon$lat)-5, max(latlon$lat)+5)
mld_crep <- terra::crop(mld, crep_extent)

mld_df <- as.data.frame(mld_crep, xy = TRUE, na.rm = TRUE)
names(mld_df)[3] <- "mld"

ggplot(data=latlon) +
    geom_raster(data = mld_df, aes(x = x, y = y, fill = mld)) +
    geom_point(aes(x = lon, y = lat)) +
    geom_sf(data =isl) +
    coord_sf() +
    lims(x = c(201, 206), y = c(18.5,22.5)) +
    scale_fill_viridis_c(name = "Mixed Layer Depth (m)", direction = -1, na.value = "grey80") +
    labs(x = "Longitude (0–360°)", y = "Latitude", title = "Mixed Layer Depth around Pacific") +
    theme_minimal()

# identify the cells that intersect each island polygon
# project for buffer and metres
mld_crep <- terra::project(mld_crep, "EPSG:3857")      # Project to web Mercator (meters)
isl_mercator <- isl %>% st_transform(terra::crs(mld_crep))

# set buffer around islands
buf <- st_buffer(isl_mercator, dist = 16000)  # 8km (ie the size of a pixel) (but either side of the polygon so double it)
    
# test buffer
ggplot(isl_mercator %>% filter(island=='Baker')) +
  geom_sf(fill='black') +
  geom_sf(data = buf %>% filter(island=='Baker'), alpha=0.5) 
  
## raster output version that we can plot
cropper<-terra::mask(mld_crep$mlotst_1,terra::vect(buf))
cropper2<-terra::extract(mld_crep$mlotst_1, terra::vect(buf), touches=TRUE, cells=TRUE, df = TRUE)

regions_df <- as.data.frame(isl)  # should include region_name
regions_df$ID <- 1:nrow(regions_df)        # match the ID assigned by extract

# Merge to get region_name for each raster cell
cell_region <- merge(cropper2, regions_df, by = "ID")

## attac region to cropper_df
cropper_df<-as.data.frame(cropper, xy=TRUE, cells=TRUE) %>% 
  left_join(cell_region %>% select(cell, REGION, island), by = 'cell')

focal<-cropper_df %>% filter(island=='Howland')
res<-terra::res(mld_crep)*2

ggplot(cropper_df) + geom_tile( aes(x=x, y = y, fill=mlotst_1), col='white') +
  geom_sf(data = buf, color = "black", alpha=0.5) +
  geom_sf(data = isl, color = "black") +
  coord_sf(crs = st_crs(cropper),xlim = c(min(focal$x) - res[1],max(focal$x) + res[1]), ylim = c(min(focal$y) - res[1],max(focal$y) + res[2])) +
  scale_fill_viridis_c(name = "Mixed Layer Depth (m)", direction = -1, na.value = "grey80")

## value output version that we can assign to each island
## this function loops through each layer, or takes the first layer
mld_extract<-function(raster, buffer, test=TRUE){
  
  output<-numeric()
  nvar<-names(raster)
  
  # align coords for atoll extract (point-based)
  raster84 <- terra::project(raster, "EPSG:4326")      # Project to WGS 84
  ll<-cbind(lon = latlon$lon180, lat = latlon$lat)
  
  if(test==TRUE){nvar = 1}
  
  for(i in 1:length(nvar)){
    
    raster$mld<-raster[[i]]
    
    # extract MLD from island buffers
    vals <- terra::extract(raster$mld, buffer, touches = TRUE, bind=TRUE, 
                           fun = function(x) {
        c(mean = mean(x, na.rm = TRUE),
        sd   = sd(x, na.rm = TRUE),
        median = median(x, na.rm = TRUE),
        n_cells = n_distinct(x[!is.na(x)]),
        na_cells = n_distinct(x[is.na(x)]))
    }) %>% as.data.frame() %>% 
      distinct(island, REGION, mld,mld.1, mld.2, mld.3, mld.4) %>% 
      mutate(time = times[i])
    
    output<-rbind(output, vals)  
    print(paste0('Completed ', nvar[i]))
  }
  
  names(output)[c(3:7)]<-c('mean', 'sd', 'median', 'n_cells', 'na_cells')
  return(output)
  }


# loop through time points and extract each island MLD
vals<-mld_extract(raster=mld_crep, buffer=buf, test=FALSE)

write.csv(vals, file = 'data/glorys/mld_1993-2026_glory_island.csv', row.names=FALSE)


## Generate a PDF with each page = 1 island with MLD cells
isls<-unique(vals$island)
vals_test<-mld_extract(raster=mld_crep, buffer=buf, test = TRUE)
vals_test %>% arrange(-n_cells)

# Cell size from the full grid (works even when an island has 1 row/col)
dx <- ggplot2::resolution(cropper_df$x, zero = FALSE)
dy <- ggplot2::resolution(cropper_df$y, zero = FALSE)

plot_crs <- st_crs(isl_mercator)
fill_lim <- range(cropper_df$mlotst_1, na.rm = TRUE)

pdf(file = 'fig/mld_island_cells.pdf', height=5, width=9)

for(i in 1:length(isls)){
    
    focal<-cropper_df %>% filter(island==isls[i])
    if(dim(focal)[1]==0){print(paste0('Missing cells for:', isls[i]))
        next
    }
    
    isl_m <- isl_mercator %>% filter(island == isls[i])
    buf_i <- buf          %>% filter(island == isls[i]) %>% st_transform(plot_crs)
    isl_i <- isl          %>% filter(island == isls[i]) %>% st_transform(plot_crs)
    
    # Combined extent: tile edges + all sf layers
    bb_sf <- st_bbox(st_union(c(st_geometry(isl_m), st_geometry(buf_i), st_geometry(isl_i))))
    xlim  <- range(c(focal$x - dx / 2, focal$x + dx / 2, bb_sf[c("xmin", "xmax")]))
    ylim  <- range(c(focal$y - dy / 2, focal$y + dy / 2, bb_sf[c("ymin", "ymax")]))
    
    p <- ggplot(focal) +
        geom_tile(aes(x = x, y = y, fill = mlotst_1), width = dx, height = dy) +
        geom_sf(data = isl_m) +
        geom_sf(data = buf_i, colour = "black", alpha = 0.5) +
        geom_sf(data = isl_i, colour = "black") +
        annotate("text", x = -Inf, y = Inf,
                 label = paste0("N cells: ", vals_test$n_cells[vals_test$island == isls[i]]),
                 hjust = -0.1, vjust = 1.5) +
        coord_sf(crs = plot_crs, default_crs = plot_crs,
                 xlim = xlim, ylim = ylim, expand = TRUE) +
        labs(subtitle = isls[i], x = NULL, y = NULL) +
        scale_fill_viridis_c(name = "Mixed Layer Depth (m)", limits = fill_lim,
                             direction = -1, na.value = "grey80")
    print(p)
}  

dev.off()

## Compare MLD with previous versions

# simpler atoll buffer (ie point matching)
vals_org <-read.csv(file = 'data/glorys/mld_1993-2026_glory_island_oldBuffer.csv') %>% 
    group_by(island) %>% summarise(mean = mean(mean)) %>% 
    left_join(vals %>% group_by(island) %>% summarise(mean_new = mean(mean)))

ggplot(vals_org, aes(mean, mean_new, label=island)) + 
    geom_text() + labs(x = 'Original MLD buffer', y = 'New MLD buffer')

## Dani's different dataset
mld1<-read.csv('data/crep_oceanographic/MLD_All_Islands-lrg_island_means.csv') %>% 
  clean_names() %>% 
  mutate(date = as.Date(date), year = year(date), month = month(date), 
         time = as.numeric(date))

mld2<-read.csv('data/glorys/mld_1993-2021_glory_island.csv') %>% 
  mutate(mld = mean, date = as.Date(time), year = year(date), month = month(date), 
                time = as.numeric(date))

mld2<-mld2 %>% left_join(mld1 %>% mutate(mld_org = mld) %>% select(island, date, mld_org))

pdf(file = 'fig/mld_pixel_compare.pdf', height = 7 , width = 11)
ggplot(mld2 %>% filter(!is.na(mld_org)), aes(mld_org, mld)) + geom_point(size=.5) + facet_wrap(~island, scales='free')
dev.off()

mld2 %>% filter(!is.na(mld_org)) %>%  group_by(island) %>% summarise(cor(mld_org, mld)) %>% data.frame
