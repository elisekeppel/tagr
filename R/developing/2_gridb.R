
#######################################################
# Load spatial files in 1. load data.R
#######################################################
rm(list=ls(all=T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
source(file.path(dir,"R/1_load_data.R"))
##############################################################################
# 1. RE-USE GRID FROM DSM ANALYSIS BASED ON EXTENT OF BUFFERED STUDY AREA
#     When creating grid for dsm analysis, used full study area, not just Canada,
#     so we could use the same grid and grid id's in the future
##############################################################################
dsm_dir <- "C:/users/keppele/documents/cemore/analysis/cemore_sdm"

study.area <- read_sf(file.path(dsm_dir, "shapefiles/Full_study_area_UTM9N.shp")) %>% 
  st_transform(crs = 3005)
st_crs(study.area)
coord <- ggplot2::coord_sf(xlim = c(-125.3, -122.95), ylim = c(48.1, 49.5), crs = st_crs(4326))
gg.opts <- theme(
  panel.background = element_blank()
)

# This grid was built on a 5-km buffered study area polygon
grid.extb <- readRDS(file.path(dsm_dir, "grid/grid_2km_study_area_5k_buff_extent.rds")) # 6734 (original grid with grid ids, no data, just for shape)
# saveRDS(grid.ext, file.path(dir, "grid/grid_2km_study_area_5k_buff_extent.rds")) # 6734 (original grid with grid ids, no data, just for shape)
st_crs(grid.ext)
write_sf(study.area, file.path(dir, "data/spatial/Full_study_area_UTM9N.shp"))

ggplot() + geom_sf(data = coast_lr) + 
  geom_sf(data = grid.ext) + 
  geom_sf(data = study.area, colour = "blue") +
  coord + gg.opts
ggsave("plots/grid/1.grid.ext.png")

################################################################################
# 2. Crop to area around survey lines - nope
################################################################################
# st_crop() crops to whole extent (box)
# so, use st_intersection : note : cells end up clipped to polygon, so not all 2x2 - get full cells, then remove cells desired (ie. less than 1 km2)

# Make a non-convex hull around all surveyed transect lines (from all seasons) to crop study area by
# This is necessary to make predgrid not include the shallow area around Roberts Bank which was never surveyed
# Can't crop by depths as there are depths in this area that we surveyed elsewhere
# Need to remove areas that were not surveyed from study area else they end up
# warping the pred grid

# fmesher::non_convex_hull() puts a buffer around that I can't seem to avoid

all_effort <- readRDS(file.path( # 183734
  "C:/users/keppele/documents/cemore/analysis/cemore_analysis/output_cemore/all_effort/all_effort_to_2025_10.rds"))

unique(all_effort$Vessel)
unique(all_effort$SurveyID)

all_effort_lines <- readRDS(file.path( # 1824
  "C:/users/keppele/documents/cemore/analysis/cemore_analysis/output_cemore/all_lines/all_effort_lines_to_2025_09.rds")) %>% 
  st_transform(crs = 3005)

unique(all_effort_lines$Vessel)
unique(all_effort_lines$SurveyID)

# tully.eff <- readRDS(file.path( # 26
#   "C:/users/keppele/documents/cemore/analysis/cemore_analysis/output_cemore/effort_lines/effort_lines_2025_06.rds")) %>% 
#   st_transform(crs = 3005)

# effort_lines <- rbind(all_effort, tully.eff)

# check lines vs study area
ggplot() + 
  geom_sf(data = all_effort_lines$geometry, colour = "red", fill = NA, alpha = 0.5) +
  geom_sf(data = study.area, colour = "blue", shape = 1, alpha = 0.5) +
  coord
ggsave("plots/grid/2.effort.and.study.area.png")

# Crop lines either partially or fully outside of the study area
all_effort_lines <- all_effort_lines %>% st_intersection(study.area)
ggsave("plots/grid/2.effort.and.study.area.clean.png")

# make a non-convex hull around all lines (from all seasons) to crop study area by
# fmesher::non_convex_hull() puts a buffer around that I can't seem to avoid

# build hull around all transects since predgrid will be based on this area
# polygon_sf.025 <- st_concave_hull(st_union(all_effort_lines), ratio = 0.025) # used in dsm analysis
# polygon_sf.03 <- st_concave_hull(st_union(all_effort_lines), ratio = 0.03)
# polygon_sf.04 <- st_concave_hull(st_union(all_effort_lines), ratio = 0.04)
# polygon_sf.05 <- st_concave_hull(st_union(all_effort_lines), ratio = 0.05)
# polygon_sf.06 <- st_concave_hull(st_union(all_effort_lines), ratio = 0.06)
polygon_sf.07 <- st_concave_hull(st_union(all_effort_lines), ratio = 0.07)
# polygon_sf.075 <- st_concave_hull(st_union(all_effort_lines), ratio = 0.075)
# see march/predgrid/hull for plots at diff ratios

g <- ggplot() + 
  geom_sf(data = study.area, colour = "red", fill = "pink", alpha = 0.5) +
  geom_sf(data = all_effort_lines, colour = "grey20", fill = NA) 

g +
  # geom_sf(data=coast_lr, fill="grey", alpha = 0.5)+
  geom_sf(data = polygon_sf.05, colour = "orange", fill = NA, linewidth = 1.25, alpha = 0.5) +
  geom_sf(data = polygon_sf.06, colour = "green", fill = NA, linewidth = 1.25, alpha = 0.5) +
  geom_sf(data = polygon_sf.07, colour="blue", fill = NA, linewidth = 1, alpha=0.5) +
  geom_sf(data = polygon_sf.075, colour="black", fill = NA, linewidth = 1, alpha=0.5) +
  coord
ggsave("plots/grid//3.check_polygons_arond_transects.png", width = 7.5, height = 7.5)
# 0.025 cuts out too much in southern JdF, but 0.04 doesn't cut out enough in small spaces.
# why not try 0.05 and then crop to land?
# went up to 0.075, which doesn't cut out enough of Roberts Bank area. Use 0.07

################################################################################
# crop out land
################################################################################

# Check for errors in polygon
st_is_valid(polygon_sf.07, reason = TRUE)
st_is_valid(coast_hr, reason = TRUE)

class(polygon_sf.07)

# Convert from sfc_polygon to sf object 
polygon_sf <- polygon_sf.07 %>% st_sf()
class(polygon_sf)

# Repair if needed
# polygon_sf <- st_make_valid(polygon_sf)
coast.hr.union <- st_union(st_geometry(coast_hr), by_feature = FALSE)

study.area.new <- st_difference(polygon_sf, coast.hr.union) 
ggplot(study.area.new$geometry) + geom_sf(fill = "grey", alpha= 0.5)

ggplot()+
  geom_sf(data=coast_hr, fill="grey", alpha = 0.5)+
  geom_sf(data = polygon_sf.07, colour = "blue", fill = "blue", alpha = 0.3) +
  
  geom_sf(data = study.area.new, colour = "black", fill="black", alpha = 0.5) 
# geom_sf(data = polygon_sf, colour = "green", fill =NA, alpha = 0.3) +
# geom_sf(data = study.area.new, colour = "red", linewidth = 1.25, fill = NA)

# geom_sf(data = all_effort_lines, colour = "blue", fill = NA, alpha = 0.5)
ggsave("plots/grid/4.effort.hull.and.new.study.area.cropped.to.land.png")

saveRDS(study.area.new, "data/spatial/study.area.new.rds")
write_sf(study.area.can.new, "data/spatial/study.area.new.shp")

##############################################################################################################
#  MAKE PREDGRID!
##############################################################################################################
study.area.new <- read_sf(file.path(dir, "data/spatial/study.area.new.shp"))
pred.data.sf <- readRDS(file.path(dsm.dir, "grid/processing/grid_2km_study_area_5k_buff_extent_w_stat_covs.rds"))

st_crs(pred.data.sf) # 3005
st_crs(study.area.new) # 3005

pred.data <- pred.data.sf %>% st_drop_geometry()
class(pred.data)

grid.crop.study.area <- grid.ext %>% st_intersection(study.area.new)# 1403
ggplot(grid.crop.study.area) + geom_sf(data = coast_hr, fill = "grey") +
  geom_sf(colour = "blue", fill = NA)
ggsave("grid/plots/5.grid.crop.study.area.png")

# include full cells
ind <- grid.crop.study.area$grid.id # (crops faster without the covariates) 
predgrid.full_cells <- grid.ext %>% filter(grid.id %in% ind)  %>% # 1403 == all predgrid cells intersecting study area
  # left_join(pred.data)  %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) 
saveRDS(predgrid.full_cells, "grid/processing/predgrid.full.cells.rds")
write_sf(predgrid.full_cells, "grid/predgrid.full.cells.shp")
ggplot(predgrid.full_cells) + geom_sf(data = coast_hr, fill = "grey") +
  geom_sf(colour = "blue", fill = NA)
ggsave("grid/plots/6.predgrid.full_cells.png")

# crop out land
predgrid.full.cell.crop <- predgrid.full_cells %>% st_difference(coast.hr.union) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1403
ggplot(predgrid.full.cell.crop) + geom_sf(data = coast_hr, fill = "grey") +
  geom_sf(colour = "blue", fill = NA)
ggsave("grid/plots/7.predgrid.full.cell.crop.png")
saveRDS(predgrid.full.cell.crop, "grid/processing/predgrid.full.cell.crop.rds")

# keep cells with at least .25 of the area (less than 75% land)
predgrid.full.cell.crop.25 <-predgrid.full.cell.crop %>% filter(cell.area.km2>1) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1385
ggplot(predgrid.full.cell.crop.25) + geom_sf(data = coast_hr, fill = "grey") +
  geom_sf(colour = "blue", fill = NA)
ggsave("grid/plots/8.predgrid.full.cell.crop.25.png")
saveRDS(predgrid.full.cell.crop.25, "grid/processing/predgrid.full.cell.crop.25.rds")

# keep cells with at least half the area (less than 50% land)
predgrid.full.cell.crop.50 <-predgrid.full.cell.crop %>% filter(cell.area.km2>2) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1360
ggplot(predgrid.full.cell.crop.50) + geom_sf(data = coast_hr, fill = "grey") +
  geom_sf(colour = "blue", fill = NA)
ggsave("grid/plots/9.predgrid.full.cell.crop.50.png")
saveRDS(predgrid.full.cell.crop.50, "grid/processing/predgrid.full.cell.crop.50.rds")

# keep cells with at least .75 of the area (less than 25% land)
predgrid.full.cell.crop.75 <-predgrid.full.cell.crop %>% filter(cell.area.km2>3) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1324
ggplot(predgrid.full.cell.crop.75) + geom_sf(data = coast_hr, fill = "grey") +
  geom_sf(colour = "blue", fill = NA)
ggsave("grid/plots/10.predgrid.full.cell.crop.75.png")
saveRDS(predgrid.full.cell.crop.75, "grid/processing/predgrid.full.cell.crop.75.rds")

# remove all cells including any land 
grid.ext.land.ind <- st_intersection(predgrid.full_cells, coast.hr.union) # 205
ind.land <- grid.ext.land.ind$grid.id # 205
predgrid.full.cell.noland <- predgrid.full.cell.crop %>% filter(!grid.id %in% ind.land) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1198
ggplot(predgrid.full.cell.noland) +   geom_sf(data = coast_hr, fill = "grey") +
  geom_sf(colour = "blue", fill = NA)
ggsave("grid/plots/11.predgrid.full.cell.noland.png")
saveRDS(grid.ext.land.ind, "grid/processing/grid.ext.land.rds")
saveRDS(predgrid.full.cell.noland, "grid/processing/predgrid.full.cell.noland.rds")
# col_name_diff(predgrid.full.cell.crop, predgrid.full_cells)
############################# plot to check ###################################
st_area(predgrid.full.cell.crop) %>% sum()/1000000 # 5402.678
st_area(predgrid.full.cell.crop.50) %>% sum()/1000000 # 5355.721
st_area(predgrid.full.cell.crop.75) %>% sum()/1000000 # 5263.283
st_area(predgrid.full.cell.noland) %>% sum()/1000000 # 4792

ggplot() + 
  geom_sf(data = coast_hr, fill = "grey") +
  geom_sf(data=predgrid.full_cells, colour="black", fill="yellow", alpha = 1) +   # 1403 - all the cells the study area touches
  geom_sf(data=predgrid.full.cell.crop, colour="black", fill="red", alpha = 1) +   # 1403 - all the cells but parts of cells on land cropped
  # geom_sf(data=predgrid.full.cell.crop.25, colour="blue", fill="red") +   # 1385 - all the cells, keep cells with at least 25% sea
  geom_sf(data=predgrid.full.cell.crop.50, colour="black", fill="green", alpha = 1) +   # 1360 - all the cells, keep cells with at least 50% sea
  geom_sf(data=predgrid.full.cell.crop.75, colour="black", fill="blue") +  # 1324 - all the cells, keep cells with at least 75% sea
  geom_sf(data=predgrid.full.cell.noland, colour="black", fill="lightblue", alpha=1) +   # 1198 - all the cells, then remove those with ANY LAND AT ALL
  ggtitle("yellow = full cells intersecting study area (some overlap land), red=keep all cells but cropped to study area",
          "green=cells with >50% land removed, blue=cells with >25% land removed, lt blue=all cells touching land removed,
          dsm we did the dark blue (removed cells wtih >25% land)") +coord
ggsave("grid/plots/12.predgrid.crop.check.png")


write_sf(predgrid.full.cell.crop.75, "grid/predgrid.full.cell.crop.75.shp")
saveRDS(predgrid.full.cell.crop.75, "grid/predgrid.full.cell.crop.75.rds")


# grid.crop - grid cropped to 2km buffered cdn study area and land (fully covers buffer, none on land, tiny cells)
# predgrid.full_cells - all full grid cells that encounter buffered cdn study area (fully covers buffer, some over land, full cells)
# predgrid.full.cell.crop - all grid cells that encounter buffered cdn study area, land cropped (fully covers buffer, some tiny cells, none on land)
# predgrid.full.cell.crop.1/2/3 - all grid cells that encounter buffered cdn study area, land cropped and <75/50/25% cells removed (still some tiny cells, none on land)
# predgrid.full.cell.noland - only grid cells that encounter buffered cdn study area and don't have any land (fully covers buffer, some tiny cells, none on land)
#############################################
#############################################

#####################################################################
#####################################################################
# CROP GRID TO Full STUDY AREA (ie. around all transects lines, and without Roberts Bank) AND LAND CROPPED OUT
# 
# JOIN IN STATIC COV DATA BELOW
#####################################################################
#####################################################################

############################# crop to study area plus 2 km buffer ###################################
# crop to 2k buffered Canadian study area 
# st_crop() crops to whole extent (box)
# use st_intersection : note : cells end up clipped to 2km buffer, so not all 2x2 - get full cells, then crop cells desired (ie. less than 0.5 km2)
# grid.crop2can <- grid.ext %>% st_intersection(study.area.can2)# 1289
# saveRDS(grid.crop2can, "grid/processing/grid.crop2can.rds")
grid.crop2can <- readRDS("grid/processing/grid.crop2can.rds")
plot(grid.crop2can$geometry)

predgrid.can.my.sf.crop.new <- predgrid.my.sf %>% st_intersection(study.area.can.new)# 45864 (all seasons) or 11232 for fall
saveRDS(predgrid.can.my.sf.crop.new, file.path(dir, "march/predgrid/predgrid.can.my.sf.crop.new.rds"))
# 42728 after removing roberts bank

# include full cells
ind <- predgrid.can.my.sf.crop.new$grid.id # 45864
predgrid.can.full_cells <- predgrid.my.sf %>% filter(grid.id %in% ind)  %>% # 1226 == all predgrid cells intersecting 2km buffered can study area
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000)
# saveRDS(predgrid.can.full_cells, "grid/predgrid.can.full.cells.rds")
saveRDS(predgrid.can.full_cells, "march/predgrid/predgrid.can.full.cells.new.rds")

# remove cells with less than .75 of the area
predgrid.can.my.sf.new <- predgrid.can.full_cells %>% filter(cell.area.km2>1) %>%
  mutate(off.set = drop_units(st_area(geometry))/1000000)# %>% # 45864/936 // new 42728/
# select(grid.id, off.set, x, y, year, fYear, season, seasonYear, month, month_abb, fMonth, monthYear,
#        depth.m, slope, rug, dist.htidal.km, tidal, dist2shore.km,
#        sst, mean.chl)# %>%  # log.sst, log.chl, sqr.sst, sqr.chl,
# mutate(std.x = standardize(x), std.y = standardize(y), std.sqr.chl = standardize(sqrt(mean.chl)))
# saveRDS(predgrid.can.my.sf, "grid/predgrid.can.my.sf.rds")
saveRDS(predgrid.can.my.sf.new, "march/predgrid/predgrid.can.my.sf.new.rds")

predgrid.can.my.df <- st_drop_geometry(predgrid.can.my.sf.new)
saveRDS(predgrid.can.my.df, "march/predgrid/predgrid.can.my.df.new.rds")

######################################
# # crop out land
# grid.crop <- grid.crop2can %>% st_difference(land_crop) %>% 
#   mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1226
# saveRDS(grid.crop, "grid/processing/grid.crop.rds")
grid.crop <- readRDS("grid/processing/grid.crop.rds")
class(grid.crop)
plot(grid.crop$geometry, col = "blue", add = T)
##############################################################################################################
#  MAKE PREDGRID!
##############################################################################################################
pred.data.sf <- readRDS("grid/processing/grid_2km_study_area_5k_buff_extent_w_stat_covs.rds")
plot(pred.data.sf)
st_crs(pred.data.sf) # 3005
prd.data <- pred.data.sf %>% st_drop_geometry()
class(pred.data)

# include full cells
ind <- grid.crop$grid.id 
predgrid.full_cells <- grid.ext %>% filter(grid.id %in% ind)  %>% # 1226 == all predgrid cells intersecting 2km buffered can study area
  left_join(pred.data)  %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) 
saveRDS(predgrid.full_cells, "grid/stat/predgrid.full.cells.rds")
plot(predgrid.full_cells)

# crop out land
predgrid.full.cell.crop <- predgrid.full_cells %>% st_difference(land_crop) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1226
saveRDS(predgrid.full.cell.crop, "grid/stat/predgrid.full.cell.crop.rds")

# remove cells with less than .75 of the area
predgrid.full.cell.crop.3 <-predgrid.full.cell.crop %>% filter(cell.area.km2>3) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1102
saveRDS(predgrid.full.cell.crop.3, "grid/stat/predgrid.full.cell.crop.3.rds")

# remove cells with less than half the area
predgrid.full.cell.crop.2 <-predgrid.full.cell.crop %>% filter(cell.area.km2>2) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1141
saveRDS(predgrid.full.cell.crop.2, "grid/stat/predgrid.full.cell.crop.2.rds")

# remove cells with less than .25 of the area
predgrid.full.cell.crop.1 <-predgrid.full.cell.crop %>% filter(cell.area.km2>1) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1178
saveRDS(predgrid.full.cell.crop.1, "grid/stat/predgrid.full.cell.crop.1.sf.rds")

# remove all cells including land 
grid.ext.land.ind <- st_intersection(grid.ext, land_crop) # 3488
ind.land <- grid.ext.land.ind$grid.id 
predgrid.full.cell.noland <- predgrid.full.cell.crop %>% filter(!grid.id %in% ind.land) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1034
saveRDS(grid.ext.land.ind, "grid/processing/grid.ext.land.rds")
saveRDS(predgrid.full.cell.noland, "grid/stat/predgrid.full.cell.noland.rds")
# col_name_diff(predgrid.full.cell.crop, predgrid.full_cells)
############################# plot to check ###################################
ggplot()+
  # geom_sf(data=coast_lr, fill="grey") + 
  # geom_sf(data=study.area.can2.crop, fill="lightblue") +
  # geom_sf(data=study.area.can, fill="blue") +
  # geom_sf(data=predgrid.crop, fill=NA, colour="red") +    #
  geom_sf(data=predgrid.full_cells, aes(fill=dist2shore.km.old)) +    #
  # geom_sf(data=predgrid.full_cells, aes(fill=dist2shore.km)) +    #
  # geom_sf(data=predgrid.full_cells, colour="black", fill=NA) +   # 1226
  # geom_sf(data=predgrid.full.cell.crop, colour="purple", fill="purple") +   # 1226
  # geom_sf(data=predgrid.full.cell.crop.1, colour="blue", fill="blue") +   # 1178
  # geom_sf(data=predgrid.full.cell.crop.2, colour="green", fill="green") +   # 1141
  # geom_sf(data=predgrid.full.cell.crop.3, colour="orange", fill="orange") +   # 1102
  # geom_sf(data=predgrid.full.cell.noland, colour="red", fill="red", alpha=0.5) +    # 1034
  scale_fill_viridis_c() +
  coord


study.area5 <- read_sf(file.path(sdm_dir,"shapefiles/study.area5.shp")) #includes 5 km buffer
st_crs(study.area5) # 3005
ggplot() + 
  geom_sf(data=coast_hr) +
  geom_sf(data=study.area5, fill="grey", col="grey30") +
  # geom_sf(data=study.area.can2.crop, fill=NA, col="blue") +
  # geom_sf(data=study.area.can, fill=NA, col="red") +
  coord

grid <-  st_make_grid(study.area5, square = T, cellsize = c(units::set_units(4, "km^2")))
par(mfrow=c(1,1))
plot(grid)
st_crs(grid) # aea

# add grid id
grid.sf <- st_sf(grid.id = seq_along(grid), geometry = grid) %>% st_as_sf()
plot(grid.sf)
saveRDS(grid.sf, "grid/grid_2km_study_area_5k_buff_extent.rds")
grid.sf <- readRDS("grid/grid_2km_study_area_5k_buff_extent.rds")

##############################################################################
# GET CELL CENTROIDS
##############################################################################
grid.sf.cent <- st_centroid(grid.sf) %>% select(grid.id)
plot(grid.sf.cent)

# get x and y into grid (km)
grid.sf %<>% dplyr::mutate(x = sf::st_coordinates(grid.sf.cent)[,"X"]/1000,
                           y = sf::st_coordinates(grid.sf.cent)[,"Y"]/1000)
saveRDS(grid.sf.cent, "grid/processing/grid_2km_study_area_5k_buff_extent_cent.rds")

##############################################################################
##############################################################################
# ADD COVARIATES BEFORE CROPPING TO STUDY AREA AND CANADIAN STUDY AREA
##############################################################################
##############################################################################
grid.sf <- readRDS("grid/grid_2km_study_area_5k_buff_extent.rds")

#####################################################################################
# extract depth values from dem.aea (5k buffed study area extent) to grid
#####################################################################################
# populate 2x2 grid covering the buffered extent of the buffered study area
# later, use st_intersection to get just cdn study area + 2km buffer
dem.aea <- readAll(raster::raster("data/covariates/dem/dem.5kextent.aea.grd")) # created in 4a.R

# Extract the depth values from the dem raster for each grid cell
depth.m <- raster::extract(dem.aea, grid.sf, fun=mean, na.rm=TRUE, sp=TRUE)
grid.sf$depth.m <- NA
grid.sf$depth.m <- depth.m@data$w001001

range(dem.aea@data@values, na.rm = TRUE) 
range(grid.sf$depth.m, na.rm=T)

ggplot(grid.sf)+geom_sf(aes(fill=depth.m))

#####################################################################################
# Extract slope for each grid cell
#####################################################################################
slope.raw <- raster::terrain(dem.aea, opt='slope', unit='degrees', neighbors=8)
slope <- raster::extract(slope.raw, grid.sf, fun=mean, na.rm=TRUE, sp=TRUE)
slope.max <- raster::extract(slope.raw, grid.sf, fun=max, na.rm=TRUE, sp=TRUE)

grid.sf$slope <- slope@data$slope
grid.sf$slope.max <- slope.max@data$slope

range(slope.raw@data@values, na.rm = TRUE) 
range(grid.sf$slope) 
range(grid.sf$slope.max) 

# colfunc<-colorRampPalette(c("red","yellow","springgreen","royalblue"))
# plot(rep(1,50),col=(colfunc(50)), pch=19,cex=2)
ggplot(grid.sf)+geom_sf(aes(fill=slope.max))#+scale_fill_manual(colfunc(50))

#####################################################################################
# Extract ruggedness index for each grid cell
#####################################################################################
rug.raw <- raster::terrain(dem.aea, opt='TRI')
rug <- raster::extract(rug.raw, grid.sf, fun=mean, na.rm=TRUE, sp=TRUE)
rug.max <- raster::extract(rug.raw, grid.sf, fun=max, na.rm=TRUE, sp=TRUE)

grid.sf$rug <- rug@data$tri
grid.sf$rug.max <- rug.max@data$tri
range(rug.raw@data@values, na.rm = TRUE) # 0.0000 153.3088
range(grid.sf$rug) # 0.00000 12.56395
range(grid.sf$rug.max) # 0.00000 83.47388

# saveRDS(grid.sf, "grid/grid_2km_study_area_5k_buff_extent_w_dem.rds")
#####################################################################################
# Compute distance from shore based on grid cell centroid locations
#####################################################################################

grid.sf <- readRDS("grid/processing/grid_2km_study_area_5k_buff_extent_w_stat_covs.rds") %>% 
  select(-c(dist2shore.km.old, dist2shore.km))
grid.sf.cent <- readRDS("grid/processing/grid_2km_study_area_5k_buff_extent_cent.rds")

dist2shore.old <- grid.sf.cent$geometry %>% 
  st_distance(coast_lr$geometry) %>% data.frame() %>% 
  mutate(distance.m=units::drop_units(round(pmin(X1,X2),0)))
grid.sf$dist2shore.km.old <- dist2shore.old$distance.m/1000

dist2shore.hr <- grid.sf.cent %>% 
  st_distance(coast_hr) #%>% data.frame() #%>% 
# mutate(distance.m=units::drop_units(round(pmin(.data),0)))
grid.sf$dist2shore.km <- units::drop_units(round(dist2shore.hr[,1],0))/1000

# dist2shore.cl <- grid.sf.cent$geometry %>% 
#   st_distance(coastland_crop$geometry) #%>% data.frame() %>% 
#   # mutate(distance.m=units::drop_units(round(pmin(X1,X2),0)))
# grid.sf$dist2shore.km.cl <- units::drop_units(round(dist2shore.cl/1000,0))

saveRDS(grid.sf, "grid/processing/grid_2km_study_area_5k_buff_extent_w_stat_covs.rds")

#----------------- checking -----------------------
# grid.sf <- readRDS("grid/processing/grid_2km_study_area_5k_buff_extent_w_stat_covs.rds")
x <- grid.sf %>% filter(dist2shore.km.old == 0) # 3624
y <- grid.sf %>% filter(dist2shore.km == 0) # 3928
z <- grid.sf %>% filter(dist2shore.km.cl == 0) # 3932
# ggplot() + 
# geom_sf(data=coast_lr, colour="red", fill=NA, alpha=0.3) +
# geom_sf(data=coast_hr, colour="blue", fill=NA, alpha=0.3) +
# geom_sf(data=coastland_crop, colour="yellow", fill = "yellow") +

# geom_sf(data=grid.sf, aes(fill=dist2shore.km.old)) +
# geom_sf(data=grid.sf, aes(fill=dist2shore.km)) +
# geom_sf(data=grid.sf, aes(fill=dist2shore.km.cl)) +

# geom_sf(data=coast_lr, colour="red", fill=NA, alpha=0.3) +
# geom_sf(data=coast_hr, colour="blue", fill=NA, alpha=0.3) +
# geom_sf(data=coastland_crop, colour="yellow", fill = NA) +

# geom_sf(data=x, fill="red", alpha=0.3) +
# geom_sf(data=y,  fill="red", alpha=0.3) +
# geom_sf(data=z, fill="red", alpha=0.3) +
# gg.opts

#####################################################################################
# Extract Tidal Current Speed data 
#####################################################################################
grid.sf <- readRDS("grid/processing/grid_2km_study_area_5k_buff_extent_w_stat_covs.rds")

# Description: "Data illustrated here are modelled values representing 
# average tidal speeds in metres per second over a large number of tidal cycles. Root mean square (RMS) is a measure of average tidal speed used 
# to avoid calculating near zero average values over tidal cycles..."

# formatted into raster from a smooth in 4b env cov tidal.R
TidalSpd <- raster::raster("data/covariates/tidal current/TidalCurrent_RasterFromSmooth.grd")
crs(TidalSpd)<-3005# Set AEA projection to match strata shapefiles
st_crs(TidalSpd)

grid.sf$tidal<-raster::extract(TidalSpd, grid.sf.cent, fun=mean, na.rm=TRUE, sp=TRUE)@data$layer
grid.sf[is.na(grid.sf$tidal),] %>% nrow() # cells on land in grid extent are NA

#############################################################################
# distance to high tidal current
# Find shortest distance between each grid centroid and the areas of high tidal current
htidal <- read_sf("data/covariates/tidal current/BCMCA_ECO_Physical_highTidalCurrent_Data.shp")  %>%
  st_transform(crs=3005) %>% st_crop(study.area5) 
# Extract distance between grid centroids and areas of high tidal current
nearest.htidal <- htidal[st_nearest_feature(grid.sf.cent, htidal),]
dist.htidal <- st_distance(grid.sf.cent, nearest.htidal, by_element = T) %>% units::drop_units()

grid.sf$dist.htidal.km <- dist.htidal/1000 #%>% round(digits= 1)

grid.sf <- grid.sf %>% mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000)
saveRDS(grid.sf, "grid/processing/grid_2km_study_area_5k_buff_extent_w_stat_covs.rds")

#######################################################################
#########################################################################
# Add dynamic covs - sst and chl
#########################################################################
#########################################################################
# using grid.ext to make grid w all monthYear's then join back static grid data
######################################################
grid.ext <- readRDS("grid/processing/grid_2km_study_area_5k_buff_extent.rds") # 6734 created above

my.func <- function(my){
  cbind(grid.ext, monthYear=my)
}

##################################################
# use all months and years in pred grid, not just those with survey data
##################################################
monthYears <- monthYears  %>% dplyr::filter(!monthYear=="Jul2020") 
my.lev.all <- unique(monthYears$monthYear) %>% droplevels()

grid.my.all <- map_df(my.lev.all, my.func) %>% # 329966 x 16
  left_join(monthYears) %>% 
  mutate(season = factor(dplyr::case_when(
    month %in% c(7:9) ~ "Summer",
    month %in% c(10:12)  ~ "Fall",
    month %in% c(1:3) ~ "Winter",
    month %in% c(4:6) ~ "Spring"), levels = c("Winter","Spring","Summer","Fall")),
    seasonYear = paste0(tolower(season), year),
    seasonYear = factor(seasonYear, levels = unique(seasonYear)))
# fYear=factor(year), fMonth=factor(month.abb[month], levels=unique(month.abb[1:12])))
saveRDS(grid.my.all, "grid/processing/grid_2km_study_area_5k_buff_extent_my_all.rds")

##################################################
# add my sst to grid
#####################################################
grid.sf.cent <- readRDS("grid/processing/grid_2km_study_area_5k_buff_extent_cent.rds")
sst <- readRDS("covariates/sst/sst_dataframe_long.sf.jan3.2025.rds") %>% # 6200 x 6 (already in month years in seg)
  arrange(year, month) %>% 
  filter(!is.na(sst)) %>% filter(!monthYear %in% c("Jun2020", "Jul2020"))
st_crs(sst)


get.sst.temporal <- function(my){ 
  s <- sst[which(sst$monthYear==my),]
  ind <- st_nearest_feature(grid.sf.cent, s)
  grid.sf.cent$monthYear <- my
  grid.df.cent <- grid.sf.cent %>% st_drop_geometry() #%>% select(c(grid.id, monthYear))
  res <- cbind(grid.df.cent, sst=s[ind,]$sst)
}

grid.sst.all <- map_df(my.lev.all, get.sst.temporal)
sum(is.na(grid.sst.all$sst))

##################################################
# add my chl to grid
#####################################################
chl <- readRDS("covariates/chl/data/for_analysis/chl.final.sf_combined.jan.to.nov.rds") %>% # 50260 x 11 (already in month years in seg)
  arrange(year, month) %>% 
  mutate(monthYear=as.character(monthYear)) %>% 
  filter(!is.na(mean.chl)) %>% filter(!monthYear=="Jul2020")
st_crs(chl)

get.chl.temporal <- function(my){ 
  c <- chl[which(chl$monthYear==my),]
  ind <- st_nearest_feature(grid.sf.cent, c)
  grid.sf.cent$monthYear <- my
  grid.sf.cent %<>% st_drop_geometry() %>% select(c(grid.id, monthYear))
  grid.df.cent <- grid.sf.cent %>% st_drop_geometry()
  res <- cbind(grid.df.cent, mean.chl=c[ind,]$mean.chl)
}

grid.chl.all <- map_df(my.lev.all, get.chl.temporal)
# how many na's?
sum(is.na(grid.chl.all$mean.chl))
# when?
x <- unique(grid.chl.all[which(is.na(grid.chl.all$mean.chl)),]$monthYear %>% droplevels())
x # all dec's

# need to create mean of preceeding nov and following jan for each Dec
chl.nov2020 <- chl %>% filter(monthYear == "Nov2020") # 1193
chl.jan2021 <- chl %>% filter(monthYear == "Jan2021") # 363

chl.nov2021 <- chl %>% filter(monthYear == "Nov2021") # 1193
chl.jan2022 <- chl %>% filter(monthYear == "Jan2022") # 339

chl.nov2022 <- chl %>% filter(monthYear == "Nov2022") # 1193
chl.jan2023 <- chl %>% filter(monthYear == "Jan2023") # 318

chl.nov2023 <- chl %>% filter(monthYear == "Nov2023") # 1193
chl.jan2024 <- chl %>% filter(monthYear == "Jan2024") # 312

# NOTE: They are at diff spatial resolutions so, get nearest jan points to dec 
# seg midpoints, then get nearest nov points to dec seg mids then average


# need dataframe back as a spatial object, so may as well join chl and sst data together with spatial first
grid.my.all.covs <- left_join(grid.my.all, grid.sst.all) %>% left_join(grid.chl.all) %>%
  mutate(monthYear=as.character(monthYear))
# grid.my.all.covs <- left_join(grid.my.all, grid.chl.all) %>%
#   mutate(monthYear=as.character(monthYear))

fill.chl <- function(my){ 
  if(my == "Dec2020"){
    nov <- chl.nov2020 
    jan <- chl.jan2021
  }else if(my == "Dec2021"){
    nov <- chl.nov2021
    jan <- chl.jan2022
  }else if(my == "Dec2022"){
    nov <- chl.nov2022 
    jan <- chl.jan2023
  }else if(my == "Dec2023"){
    nov <- chl.nov2023 
    jan <- chl.jan2024
  }
  
  # lifted from 5c env cov's to segs.R
  dat <- grid.my.all.covs[which(is.na(grid.my.all.covs$mean.chl) & grid.my.all.covs$monthYear==my),] 
  dat$mean.chl <- rowMeans(cbind(
    nov[st_nearest_feature(grid.my.all.covs[which(is.na(grid.my.all.covs$mean.chl) & grid.my.all.covs$monthYear==my),], nov),]$mean.chl,
    jan[st_nearest_feature(grid.my.all.covs[which(is.na(grid.my.all.covs$mean.chl) & grid.my.all.covs$monthYear==my),], jan),]$mean.chl))
  
  # grid.my.all.covs[which(is.na(grid.my.all.covs$mean.chl)),] %>% nrow()
  return(dat)
}

grid.chl.not.na <- grid.my.all.covs %>% filter(!month == 12)
grid.chl.all.filled <- map_df(x, fill.chl) %>% rbind(grid.chl.not.na) %>% 
  select(-monthYear) %>% arrange(year, month, grid.id) %>% left_join(monthYears) %>% 
  arrange(month) %>% 
  mutate(months=case_when(
    month %in% c(1,2) ~ "Jan-Feb",
    month %in% c(3,4) ~ "Mar-Apr",
    month %in% c(5,6) ~ "May-Jun",
    month %in% c(7,8) ~ "Jul-Aug",
    month %in% c(9,10) ~ "Sep-Oct",
    month %in% c(11,12) ~ "Nov-Dec"),
    months=factor(months, levels=unique(months)
    )) 

# how many na's?
sum(is.na(grid.chl.all.filled$mean.chl))

saveRDS(grid.chl.all.filled, "grid/processing/grid_2km_study_area_5k_buff_extent_my_all_w_dyn.rds")

#####################################################################
#####################################################################
# CROP GRID TO CDN STUDY AREA WITH 2 KM BUFFER AND LAND
# this is to accommodate any sightings made on effort (also included effort & sgts within 2 km buffer as some data is better than no data!)
# 
# JOIN IN STATIC COV DATA BELOW
#####################################################################
#####################################################################
grid.ext <- readRDS("grid/grid_2km_study_area_5k_buff_extent.rds") # 6734 created above
class(grid.ext)
############################# crop to study area plus 2 km buffer ###################################
# crop to 2k buffered Canadian study area 
# st_crop() crops to whole extent (box)
# cells end up clipped to 2km buffer, so not all 2x2 - get full cells, then crop cells desired (ie. less than 0.5 km2)
# grid.crop2can <- grid.ext %>% st_intersection(study.area.can2)# 1289
# saveRDS(grid.crop2can, "grid/processing/grid.crop2can.rds")
# 
# # crop out land
# grid.crop <- grid.crop2can %>% st_difference(land_crop) %>% 
#   mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1226
# saveRDS(grid.crop, "grid/processing/grid.crop.rds")
grid.crop <- readRDS("grid/processing/grid.crop.rds")
class(grid.crop)
##############################################################################################################
#  MAKE PREDGRID!
##############################################################################################################
pred.data <- readRDS("grid/processing/grid_2km_study_area_5k_buff_extent_w_stat_covs.rds") %>%
  st_drop_geometry()
class(pred.data)
# include full cells
ind <- grid.crop$grid.id 
predgrid.full_cells <- grid.ext %>% filter(grid.id %in% ind)  %>% # 1226 == all predgrid cells intersecting 2km buffered can study area
  left_join(pred.data)  %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) 
saveRDS(predgrid.full_cells, "grid/stat/predgrid.full.cells.rds")

# crop out land
predgrid.full.cell.crop <- predgrid.full_cells %>% st_difference(land_crop) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1226
saveRDS(predgrid.full.cell.crop, "grid/stat/predgrid.full.cell.crop.rds")

# remove cells with less than .75 of the area
predgrid.full.cell.crop.3 <-predgrid.full.cell.crop %>% filter(cell.area.km2>3) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1102
saveRDS(predgrid.full.cell.crop.3, "grid/stat/predgrid.full.cell.crop.3.rds")

# remove cells with less than half the area
predgrid.full.cell.crop.2 <-predgrid.full.cell.crop %>% filter(cell.area.km2>2) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1141
saveRDS(predgrid.full.cell.crop.2, "grid/stat/predgrid.full.cell.crop.2.rds")

# remove cells with less than .25 of the area
predgrid.full.cell.crop.1 <-predgrid.full.cell.crop %>% filter(cell.area.km2>1) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1178
saveRDS(predgrid.full.cell.crop.1, "grid/stat/predgrid.full.cell.crop.1.sf.rds")

# remove all cells including land 
grid.ext.land.ind <- st_intersection(grid.ext, land_crop) # 3488
ind.land <- grid.ext.land.ind$grid.id 
predgrid.full.cell.noland <- predgrid.full.cell.crop %>% filter(!grid.id %in% ind.land) %>% 
  mutate(cell.area.km2 = drop_units(st_area(geometry))/1000000) # 1034
saveRDS(grid.ext.land.ind, "grid/processing/grid.ext.land.rds")
saveRDS(predgrid.full.cell.noland, "grid/stat/predgrid.full.cell.noland.rds")
# col_name_diff(predgrid.full.cell.crop, predgrid.full_cells)
############################# plot to check ###################################
ggplot()+
  # geom_sf(data=coast_lr, fill="grey") + 
  # geom_sf(data=study.area.can2.crop, fill="lightblue") +
  # geom_sf(data=study.area.can, fill="blue") +
  # geom_sf(data=predgrid.crop, fill=NA, colour="red") +    #
  geom_sf(data=predgrid.full_cells, aes(fill=dist2shore.km.old)) +    #
  # geom_sf(data=predgrid.full_cells, aes(fill=dist2shore.km)) +    #
  # geom_sf(data=predgrid.full_cells, colour="black", fill=NA) +   # 1226
  # geom_sf(data=predgrid.full.cell.crop, colour="purple", fill="purple") +   # 1226
  # geom_sf(data=predgrid.full.cell.crop.1, colour="blue", fill="blue") +   # 1178
  # geom_sf(data=predgrid.full.cell.crop.2, colour="green", fill="green") +   # 1141
  # geom_sf(data=predgrid.full.cell.crop.3, colour="orange", fill="orange") +   # 1102
  # geom_sf(data=predgrid.full.cell.noland, colour="red", fill="red", alpha=0.5) +    # 1034
  scale_fill_viridis_c() +
  coord

ggsave("plots/grid/predgrid.crop.check.png")

# grid.crop - grid cropped to 2km buffered cdn study area and land (fully covers buffer, none on land, tiny cells)
# predgrid.full_cells - all full grid cells that encounter buffered cdn study area (fully covers buffer, some over land, full cells)
# predgrid.full.cell.crop - all grid cells that encounter buffered cdn study area, land cropped (fully covers buffer, some tiny cells, none on land)
# predgrid.full.cell.crop.1/2/3 - all grid cells that encounter buffered cdn study area, land cropped and <75/50/25% cells removed (still some tiny cells, none on land)
# predgrid.full.cell.noland - only grid cells that encounter buffered cdn study area and don't have any land (fully covers buffer, some tiny cells, none on land)

#########################################################################
#########################################################################
# join my to stat grid
#########################################################################
#########################################################################
# read in my.all grid
grid.my.all.covs <- readRDS( "grid/processing/grid_2km_study_area_5k_buff_extent_my_all_w_dyn.rds") 
predgrid.my.sf.rds
# read in stat grids
# predgrid.full_cells         <- readRDS( "grid/stat/predgrid.full.cells.rds")#[,c(1:6, 8, 10:15)]
# predgrid.full.cell.crop     <- readRDS( "grid/stat/predgrid.full.cell.crop.rds")#[,c(1:6, 8, 10:15)]
# predgrid.full.cell.crop.1 <- readRDS( "grid/stat/predgrid.full.cell.crop.1.rds")#[,c(1:6, 8, 10:15)]
# predgrid.full.cell.crop.2 <- readRDS( "grid/stat/predgrid.full.cell.crop.2.rds")#[,c(1:6, 8, 10:15)]
# predgrid.full.cell.crop.3 <- readRDS( "grid/stat/predgrid.full.cell.crop.3.rds")#[,c(1:6, 8, 10:15)]
# predgrid.full.cell.noland   <- readRDS( "grid/stat/predgrid.full.cell.noland.rds")#[,c(1:6, 8, 10:15)]

# join stat to all my
predgrid.my.all.full_cells       <- inner_join(predgrid.full_cells      , grid.my.all.covs %>% st_drop_geometry() )
predgrid.my.all.full.cell.crop   <- inner_join(predgrid.full.cell.crop  , grid.my.all.covs %>% st_drop_geometry() )
predgrid.my.all.full.cell.crop.3 <- inner_join(predgrid.full.cell.crop.3, grid.my.all.covs %>% st_drop_geometry())
predgrid.my.all.full.cell.crop.2 <- inner_join(predgrid.full.cell.crop.2, grid.my.all.covs %>% st_drop_geometry())
predgrid.my.all.full.cell.crop.1 <- inner_join(predgrid.full.cell.crop.1, grid.my.all.covs %>% st_drop_geometry())
predgrid.my.all.full.cell.noland <- inner_join(predgrid.full.cell.noland, grid.my.all.covs %>% st_drop_geometry() )

saveRDS(predgrid.my.all.full_cells        , "grid/my.all/predgrid.my.all.full.cells.rds")
saveRDS(predgrid.my.all.full.cell.crop    , "grid/my.all/predgrid.my.all.full.cell.crop.rds")
saveRDS(predgrid.my.all.full.cell.crop.3,   "grid/my.all/predgrid.my.all.full.cell.crop.3.rds")
saveRDS(predgrid.my.all.full.cell.crop.2,   "grid/my.all/predgrid.my.all.full.cell.crop.2.rds")
saveRDS(predgrid.my.all.full.cell.crop.1,   "grid/my.all/predgrid.my.all.full.cell.crop.1.sf.rds")
saveRDS(predgrid.my.all.full.cell.noland  , "grid/my.all/predgrid.my.all.full.cell.noland.rds")

predgrid.df      <- predgrid.my.all.full.cell.crop.1 %>% st_drop_geometry()
predgrid.stat.df <-        predgrid.full.cell.crop.1 %>% st_drop_geometry()

saveRDS(predgrid.df, "grid/my.all/predgrid.my.all.full.cell.crop.1.df.rds")
saveRDS(predgrid.stat.df, "grid/stat/predgrid.full.cell.crop.1.df.rds")

#########################################################################
#########################################################################
# WORKING ON SIMPLIFIED LAYER FOR CROPPING PREIDCTIONS LATER
#########################################################################
# #########################################################################
# study.area.can.buff <- study.area.can %>%
#   st_buffer(1000)
# study.area.can.simp <- st_simplify(
#   study.area.can.buff, dTolerance=2000)
# 
# study.area.can.buff2 <- study.area.can %>%
#   st_buffer(1000)
# study.area.can.simp2 <- st_simplify(
#   study.area.can.buff2, dTolerance=3000)
# 
# study.area.can.buff3 <- study.area.can %>%
#   st_buffer(1000)
# study.area.can.simp3 <- st_simplify(
#   study.area.can.buff3, dTolerance=4000) # reducing tol allows maybe more segs and then more wiggleiness
# 
# library(inlabru)
# x <- study.area.can %>% fm_nonconvex_hull(convex=-0.003)
# plot(x)
# plot(x, col="green")
# plot(study.area.can, add=T)
# 
# # y <- study.area.can %>% st_buffer(set_units(0.5, "km")) %>% 
# #   st_concave_hull(0.5) needs GEOS >=3.11
# 
# # gSimplify(gBuffer(Domain,width=15),tol=20)
# ggplot()+
#   # geom_sf(data=coast_hr)+
#    geom_sf(data=study.area.can.simp, colour="black", fill=NA) + # cropped to edge of buffer
#    geom_sf(data=study.area.can, colour="red", fill=NA)

# saveRDS(grid.can.sf, "grid/grid.can2.2km.dep.sl.rug.dist.rds")

# off.set=st_area(geometry) %>% units::set_units("km^2") %>% units::drop_units()
#################################################################
#################################################################
# plots of stat covs in 5c.Rmd
#################################################################
#################################################################


####################################
####################################
# WOO HOO!!!
####################################
####################################

# In the end, cropping by land (and islands) doesn't exlude much
# as the cell size is larger than most of the islands. It mostly removes
# portions of the buffer that go on land (ie. where the study area
# abuts land). You can see the cropping by land effect in the png file
# at : grid/cropped_grid_gr_buff_rd_crop_org_study_area.png. The green 
# buffer layer is overlayn by the red cropped buffered layer. So,
# where green shows through, the cropped layer has cut away from land.
# The original, unbuffered, study area is shown in orange. The grid
# is plotted in black. It plots over the edge of the red cropped buffer
# layer, but not over the edge of the green as it is already going over the 
# edge of the red bounary inside of the green buffer.


##########################################################################
##########################################################################
# making a grid ie. from dfo sdm worshop 2021 - take away - simplify and add buffer
# st_buffer with 2km simplifies already so don't also need to do that separately
##########################################################################
##########################################################################
# The study area in its raw form has a very complex and 'wiggly' coast_lrline. Modeling
# functions require a grid that covers the survey area (here, Cdn only). Unfortunately,
# the 'wigglyness' of the coast_lrline with a grid requires it to have some incomplete cells. 
# 
# we can smooth the study area using the function `gSimplify()`. `gSimplify()` attempts 
# to reduce the number of segments used to define the area polygon. The amount of reduction
# is determined by the argument `tol=`.
# 
# While we want to simplify the coast_lrline, we still need to accurately capture the shape 
# of the coast_lrline. Failing to do so can lead to some of the encounters to fall outside the
# grid, forcing us to discard them. To stop some of the encounters from falling outside of the 
# grid, we will use `gBuffer()` in combination to `gSimplify()`. `gBuffer()` will extend (or buffer)
# the boundary of the study area by an amount determined by the argument `width=`.
# 
# 
# ** maybe i need to not crop by land after the buffer? But rather ...???
# study.area.can.2k.crop <- gSimplify(gBuffer(Domain,width=15),tol=20)
# # Plot
# ggplot() +
#   gg(Domain_restricted) +
#   gg(Domain, color='red') +
#   gg(Effort_survey, color='blue')
# # Does the new domain contain all the survey tracklines?
# gContains(Domain_restricted,Effort_survey)
# 
# `inlabru` requires that every covariate is defined at every point within the computational mesh. When the computational mesh is created later, the boundary may expand slightly. If the covariates are defined on the original domain, there may end up being points of the mesh that do not have a well-defined covariate value. By creating a second extended domain that is slightly larger than the first extended domain created above, we can ensure that a covariate value is properly defined at every value in the computational mesh. We create this extended domain:
#   
#   
# 
# # Create a new domain that is slightly larger - for defining covariates later
# # Notice width of gBuffer is larger
# Domain_restricted2 <- gSimplify(gBuffer(Domain,width=35),tol=20)
# # Plot
# ggplot() +
#   gg(Domain_restricted) +
#   gg(Domain_restricted2, color='green') +
#   gg(Domain, color='red')
# # Does it contain the old 
# gContains(Domain_restricted2,Domain_restricted)

#########################################################
#########################################################
# creating grid using methods in Gam jan 2024 highland course
TAKE AWAY  -
  # no point in cropping land. Just use grid to relate env cov's to seg data and then
  # will assign value of NA to predictions output outside of actual study area after predicting
  pred.grid[which]
#########################################################
#########################################################
#' #' Define bounding box (xmin, xmax, ymin, ymax).
#' # bb <- st_bbox(c(xmin = -70, xmax = -60, 
#' #                 ymin = 43, ymax = 48),
#' #               crs = st_crs(Canada))
#' extent(study.area.can)
#' bb <- st_bbox(study.area.can)
#' st_crs(bb)
#' 
#' #' Crop Canada to the bounding box.
#' CroppedCanada <- st_crop(Canada, bb)
#' 
#' 
#' #' This is what we now have.
#' ggplot(data = CroppedCanada) +
#'   geom_sf(fill = "transparent") +
#'   theme_minimal() +
#'   labs(title = "Study area") +
#'   geom_point(data = OW, aes(x = Long, y = Lat))
#' bb_coords <- matrix(
#'   c(-70, 43,
#'     -60, 43,
#'     -60, 48,
#'     -70, 48,
#'     -70, 43), # Closing the loop
#'   byrow = TRUE, ncol = 2)
#' 
#' bb_coords
#' 
#' 
#' #' 2. Create a polygon from the bb_coords coordinates.
#' bb_polygon <- st_polygon(list(bb_coords))
#' 
#' #' Convert this polygon to an sf object. Give it the same crs as 
#' #' CroppedCanada.
#' bb_sf <- st_sfc(bb_polygon, crs = st_crs(CroppedCanada))
#' plot(bb_sf) #' Empty box.
#' 
#' 
#' #' 3. Subtract the cropped land area (CroppedCanada) from the bounding box 
#' #' to create the sea polygon
#' SeaPolygon <- st_difference(bb_sf, st_geometry(CroppedCanada))
#' 
#' 
#' #' Plot the result. 
#' #'  The SeaPolygon is in light blue.
#' #'  Land (CroppedCanada) is in transparent with a black boundary.
#' ggplot() +
#'   geom_sf(data = st_sf(SeaPolygon), 
#'           alpha = 0.5,
#'           fill = "lightblue") + # Sea
#'   geom_sf(data = CroppedCanada, 
#'           fill = "transparent", 
#'           color = "black") + # Land
#'   theme_minimal() +
#'   labs(title = "Study area") +
#'   geom_point(data = OW, 
#'              aes(x = Long, y = Lat),
#'              size = 0.5,
#'              alpha = 0.5) 
#' 
#' grid.ll <- seg.df %>% 
#'   expand.grid(Year = seq(from = min(seg.df$year), to = max(seg.df$year), by = 1),
#'               Xkm = evenly(seg.df$x, by=2), 
#'               Ykm = evenly(seg.df$y, by=2))
#'               
#'              

#' # from zuur gam course
#' MyData <- expand.grid(Xkm = evenly(Owls$Xkm, n = 100), 
#'                       Ykm = evenly(Owls$Ykm, n = 100))
#' 
#' #' Set Year to its median value. ek doesn't matter what you set it to
#' MyData$Year <- median(Owls$Year)
#' 
#' #' Predict mu_i for all values in MyData. 
#' Pred1 <- predict(M1, 
#'                  newdata = MyData, 
#'                  type = "terms", 
#'                  se = FALSE)
#' 
#' #' Extract the smoother.
#' MyData$te.xy <- Pred1[,"te(Xkm,Ykm)"]  
#' 
#' 
#' #' We will now plot the 2-d smoothers, but we want to omit those parts
#' #' of the 2-d smoother te.xy that are outside the study area (i.e. in the sea).
#' #' To do this, we carry out the following steps.
#' #'  1. Convert MyData to a sf object.
#' #'  2. Determine which points are inside the study. Use st_contains() for this.
#' #'  3. Set the smoother values of the sites outside the study area to NA.
#' 
#' 
#' #' 1. Convert MyData to a sf object.
#' MyData.sp <- st_as_sf(MyData, 
#'                       coords = c("Xkm", "Ykm"), 
#'                       crs = "+proj=utm +zone=20 +north +ellps=WGS84 +units=km  +datum=WGS84")
#' 
#' 
#' #' Determine which points in MyData are contained within the study area
#' Contained <- st_contains(CroppedCanada_UTM, MyData.sp)
#' 
#' #' Extract indices of the points that are on land.
#' contained_indices <- unlist(Contained)
#' 
#' #' Create a logical vector where TRUE indicates the point is on La Palma
#' OnLand <- rep(FALSE, nrow(MyData))
#' OnLand[contained_indices] <- TRUE
#' OnLand
#' 
#' #' 3. Set the values of the 2-d smoothers that are not on land to NA.
#' MyData$te.xy[!OnLand]  <- NA 
#' 
#' 
#' #' Plot the result (in UTM).
#' ggplot() +
#'   geom_sf(data = st_sf(SeaPolygon_UTM), 
#'           alpha = 0.5,
#'           fill = "lightblue") + # Sea
#'   geom_sf(data = CroppedCanada_UTM, 
#'           fill = "transparent", 
#'           color = "black") + # Land
#'   geom_raster(data = MyData, 
#'               aes(x = Xkm, 
#'                   y = Ykm, 
#'                   fill = te.xy)) + 
#'   scale_fill_gradient2(name = "Spatial smoother",
#'                        midpoint = 0,
#'                        low = "blue", 
#'                        mid = "white",
#'                        high = "red",
#'                        na.value = NA) +
#'   theme_minimal() +
#'   labs(title = "Study area") +
#'   geom_point(data = Owls, 
#'              aes(x = Xkm, y = Ykm),
#'              size = 0.5,
#'              alpha = 0.5) 
