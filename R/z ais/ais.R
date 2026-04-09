# rm(list = ls(all = T))
source("R/1_load_data.R")
ext <- readRDS("data/spatial/study.area.ext.rds")

# make example ais data for now from Keen's data and random points in our study area
data(ais_2018, package='shipstrike')
data(ais_2019, package='shipstrike')

ais <- full_join(ais_2018, ais_2019)
class(ais)
st_crs(ais)
obs <- readRDS(file.path(dsm.dir, "data/obs/hw/obs_hw_can2_segid_mar.rds"))
xy <- 

# AIS data
# ais <- st_read("data/ais/Recreational_Boating_Data_Model.gdb") %>% 
#   mutate(VESSEL_TYPE = first_up(tolower(VESSEL_TYPE)),
#          season = factor(dplyr::case_when(
#            Month %in% c(7:9) ~ "Summer",
#            Month %in% c(10:12)  ~ "Fall",
#            Month %in% c(1:3) ~ "Winter",
#            Month %in% c(4:6) ~ "Spring"), levels = c("Winter","Spring","Summer","Fall"))) %>% 
#   st_as_sf(coords = c(x = "Long_X", y = "Lat_Y"), crs = 4326) %>% 
#   st_transform(crs = 3005)
# ais.crop <- st_crop(ais, ext)
# 
# class(ais)
# names(ais)
# 
# nrow(ais)
# ais$VESSEL_TYPE %>% unique
# pool into just 10 types

# vgrid <- vessel_grid(grid_kfs, ais)

# ais %>% st_drop_geometry() %>% group_by(Year) %>% summarise(n())
# ais %>% st_drop_geometry() %>% group_by(season) %>% summarise(n())
# ais %>% st_drop_geometry() %>% group_by(VESSEL_TYPE) %>% summarise(n())
# ais %>% st_drop_geometry() %>% group_by(season, VESSEL_TYPE) %>% summarise(n())
# ais %>% st_drop_geometry() %>% group_by(season) %>% summarise(n())
# 
# ggplot() +
#   geom_sf(data = coast_lr) +
#   geom_sf(data = ext, fill = "blue", alpha = 0.3) +
#   geom_sf(data = grid.crop, fill = "red", alpha = 0.3) +
#   geom_sf(data = ais.crop)
# 
# grid.crop <- readRDS("grid/processing/grid.crop.rds")
# 
# 
# 
# ggplot() +
#   geom_sf(data = coast_lr) +
#   geom_sf(data = ais.grid)

# *** need commercial ais ***

################################################################################
# AIS data from GIS HUB
################################################################################  
# dataset: Fused_AIS_traffic_density_2021_1km
# https://www.gis-hub.ca/dataset/fused-ais-tc

# 2021-2023

# ais <- st_read("data/ais/tc_ais/TD_2021.gdb") # %>% 
# names(ais)
# class(ais)
# 
# ggplot() + geom_sf(data = ais)
# mutate(VESSEL_TYPE = first_up(tolower(VESSEL_TYPE)),
#          season = factor(dplyr::case_when(
#            Month %in% c(7:9) ~ "Summer",
#            Month %in% c(10:12)  ~ "Fall",
#            Month %in% c(1:3) ~ "Winter",
#            Month %in% c(4:6) ~ "Spring"), levels = c("Winter","Spring","Summer","Fall"))) %>% 
#   st_as_sf(coords = c(x = "Long_X", y = "Lat_Y"), crs = 4326) %>% 
#   st_transform(crs = 3005)
# ais.crop <- st_crop(ais, ext)
# 
# names(ais)
# 
# ais %>% st_drop_geometry() %>% group_by(Year) %>% summarise(n())
# ais %>% st_drop_geometry() %>% group_by(season) %>% summarise(n())
# ais %>% st_drop_geometry() %>% group_by(VESSEL_TYPE) %>% summarise(n())
# ais %>% st_drop_geometry() %>% group_by(season, VESSEL_TYPE) %>% summarise(n())
# ais %>% st_drop_geometry() %>% group_by(season) %>% summarise(n())
# 
# 
# ggplot() +
#   geom_sf(data = coast_lr) +
#   geom_sf(data = grid.crop, fill = "blue", alpha = 0.3) +
#   geom_sf(data = ais.crop)
# 
# ais.grid <- st_join(grid.crop, ais.crop)
# ais.grid <- ais %>% st_join(grid.crop)
# 
# geom_point(data= ais_2019 %>% group_by(grid_id) %>% 
#              summarize(n=n(), x=x[1], y=y[1]),
#            mapping=aes(x=x,y=y,color=sqrt(n))) + 
#   scale_colour_gradient(low='white', high='firebrick')
