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

# The three reanalyses, used to create the ensemble, covering “altimetric era” period (starting from 1st of January 1993) during which altimeter altimetry data observations are available:
# 1/4° horizontal resolution   
#   GLORYS2V4 from Mercator Ocean (Fr);
# ORAS5 from ECMWF;
# and C-GLORSv7 from CMCC (It);

mld<-terra::rast('data/GLOBAL_MULTIYEAR_PHY_ENS_001_031/cmems_mod_glo_phy-mnstd_my_0.25deg_P1M-m_1796658747852.nc')
times<-terra::time(mld)

# align geometries (wrap sf object latitude)
isl <- isl %>% st_transform(terra::crs(mld)) %>% 
  st_shift_longitude()

# plot tester
crep_extent <- terra::ext(min(latlon$lon)-5, max(latlon$lon)+5, min(latlon$lat)-5, max(latlon$lat)+5)
mld_crep <- terra::crop(mld, crep_extent)

# identify the cells that intersect each island polygon
# project for buffer and metres
mld_crep <- terra::project(mld_crep, "EPSG:3857")      # Project to web Mercator (meters)
isl_mercator <- isl %>% st_transform(terra::crs(mld_crep))

# set buffer around islands
buf <- st_buffer(isl_mercator, dist = 28000)  # 28km (ie the size of a pixel) 

# test buffer
ggplot(isl_mercator %>% filter(island=='Hawaii')) +
  geom_sf(fill='black') +
  geom_sf(data = buf %>% filter(island=='Hawaii'), alpha=0.5) 

## raster output version that we can plot
cropper<-terra::mask(mld_crep$mlotst_mean_1,terra::vect(buf))
cropper2<-terra::extract(mld_crep$mlotst_mean_1, terra::vect(buf), touches=TRUE, cells=TRUE, df = TRUE)

regions_df <- as.data.frame(isl)  # should include region_name
regions_df$ID <- 1:nrow(regions_df)        # match the ID assigned by extract

# Merge to get region_name for each raster cell
cell_region <- merge(cropper2, regions_df, by = "ID")

## attac region to cropper_df
cropper_df<-as.data.frame(cropper, xy=TRUE, cells=TRUE) %>% 
  left_join(cell_region %>% select(cell, REGION, island), by = 'cell')

focal<-cropper_df %>% filter(island=='Hawaii')
res<-terra::res(mld_crep)*2

ggplot(cropper_df) + geom_tile( aes(x=x, y = y, fill=mlotst_mean_1), col='white') +
  geom_sf(data = buf, color = "black", alpha=0.5) +
  geom_sf(data = isl, color = "black") +
  coord_sf(crs = st_crs(cropper),xlim = c(min(focal$x) - res[1],max(focal$x) + res[1]), ylim = c(min(focal$y) - res[1],max(focal$y) + res[2])) +
  scale_fill_viridis_c(name = "Mixed Layer Depth (m)", direction = -1, na.value = "grey80")

## value output version that we can assign to each island
## this function loops through each layer, or takes the first layer
mld_extract<-function(raster, buffer, latlon, test=TRUE){
  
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
    
    # now get atolls
    if(!is.null(latlon)){
      
      raster84$mld<-raster84[[i]]
      vals2 <- terra::extract(raster84$mld, ll) %>% 
        as.data.frame() %>% 
        mutate(island = latlon$island, REGION = latlon$REGION, mld.1=NA, mld.2=NA, mld.3=NA, mld.4=NA, time = times[i])
      
      vals<-rbind(vals, vals2 %>% select(names(vals)))
    }
    
    
    output<-rbind(output, vals)  
    print(paste0('Completed ', nvar[i]))
  }
  
  names(output)[c(3:7)]<-c('mean', 'sd', 'median', 'n_cells', 'na_cells')
  return(output)
}

atolls<-latlon %>% filter(!island %in% isl$island)
# unwrap longitude
atolls$lon180<-with(atolls, ifelse(lon > 180, lon - 360, lon))

# loop through time points and extract each island MLD [atoll points run separately in function]
vals<-mld_extract(raster=mld_crep, buffer=buf, latlon=atolls, test=FALSE)

# average Ofu & Olosega which come as 2 islands
vals<-vals %>% group_by(island, REGION, time) %>% 
  summarise(mean = mean(mean), sd = mean(sd), median = mean(median), n_cells = max(n_cells), na_cells = max(na_cells))

write.csv(vals, file = 'data/GLOBAL_MULTIYEAR_PHY_ENS_001_031/mld_1993-2026_ensemble_island.csv')



## Generate a PDF with each page = 1 island with MLD cells
vals_test<-mld_extract(raster=mld_crep, buffer=buf, latlon = atolls, test = TRUE)
vals_test %>% arrange(-n_cells)
# isls<-unique(isl$island)
isls<-unique(vals_test$island)


# Cell size from the full grid (works even when an island has 1 row/col)
dx <- ggplot2::resolution(cropper_df$x, zero = FALSE)
dy <- ggplot2::resolution(cropper_df$y, zero = FALSE)

plot_crs <- st_crs(isl_mercator)
fill_lim <- range(cropper_df$mlotst_mean_1, na.rm = TRUE)

pdf(file = 'fig/mld_ensemble_island_cells.pdf', height=5, width=9)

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
      geom_tile(aes(x = x, y = y, fill = mlotst_mean_1), width = dx, height = dy) +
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

