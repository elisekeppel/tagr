rm(list = ls(all = T))
source("R/1_load_data.R")
#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------
#--------------------------------- MAKE GRID # ---------------------------------
#-------------------------------------------------------------------------------
#-------------------------------------------------------------------------------

#-------------------------------------------------------------------------------
# get all tag data
#-------------------------------------------------------------------------------

# TO DO 
# when we have all tag datasets
# files <- list.files(loc.Datasets.dir)
# data <- map(files, read_sf) %>% data.frame()

loc.sf <- locDataset %>% 
  filter(Long > -130, Lat < 54) %>% # remove points on the north coast
  st_as_sf(coords = c(x="Long", y="Lat"), crs = 4326) %>%
  st_transform(crs=3005)
class(loc.sf)

#-------------------------------------------------------------------------------
# combine all tag data, add buffer (and study area?) to get tag data study area
#-------------------------------------------------------------------------------
loc.ext <- loc.sf %>% 
  summarize(geometry = st_union(geometry)) %>%
  st_convex_hull()  %>% 
  st_buffer(10000)
class(loc.ext)

ggplot() + 
  geom_sf(data = coast_lr) +
  geom_sf(data = loc.ext, colour = "green", fill = "green", alpha = 0.3) +
  geom_sf(data = study.area5, colour = "red", fill = "red", alpha = 0.3) 

ext <- st_union(loc.ext$geometry, study.area5$geometry) %>% st_sf()
class(ext)
saveRDS(ext, "data/spatial/study.area.ext.rds")

ggplot() + 
  geom_sf(data = coast_lr) +
  geom_sf(data = ext, colour = "red", fill = "red", alpha = 0.3) 

# create shp for cropping data to land
land.crop <- coast_hr %>% select(geometry) %>% 
  st_crop(ext) %>% st_intersection(ext) %>% st_union() %>% st_sf()
plot(land.crop$geometry)
write_sf(land.crop, "data/spatial/land.crop.shp")

#-------------------------------------------------------------------------------
# get overall extent of entire dataset :
#-------------------------------------------------------------------------------
bb <- st_bbox(ext)
coast_ext <- st_crop(coast_hr, bb) %>% summarize(geometry = st_union(geometry))
plot(coast_ext$geometry) 
saveRDS(coast_ext, "data/spatial/coast_ext.rds")

# FROM CEMORE_SDM
# load(file = file.path(dir, "march/paper/data/for_plotting.Rdata")) # prepped in march/R/plot_dens.R
# names   <- pred.cv.sf %>% st_bbox() %>% names()
# extents <- list(pred.cv.sf, mod.obs.sf, mod.seg.sf)
# 
# bb <- map_df(extents, function(.){
#   bb <- st_bbox(.) %>% as.vector() %>% t() %>% data.frame()
#   names(bb) <- names; bb
# # }) %>% summarise(xmin = min(xmin) - 20, xmax = max(xmax) + 20,
# #                  ymin = min(ymin) - 20, ymax = max(ymax) + 20)
# 
# }) %>% summarise(xmin = min(xmin), xmax = max(xmax),
#                  ymin = min(ymin), ymax = max(ymax))
# 
# coord.aea <- ggplot2::coord_sf(c(bb$xmin, bb$xmax), c(bb$ymin, bb$ymax), crs = st_crs(3005),
#                                label_axes =  "--EN") # bottom, left
# for plotting the coviarates for which the extent grid is a teeny bit small
# coord.aea.small <- ggplot2::coord_sf(c(bb$xmin + 6000, bb$xmax-1000), c(bb$ymin + 2500, bb$ymax - 1000), crs = st_crs(3005),
#                                      label_axes =  "--EN") # bottom, left
# saveRDS(coord.aea.small, file.path(dir, "march/paper/data/coord.aea.small.rds"))
# coord.aea.small <- readRDS(file.path(dir, "march/paper/data/coord.aea.small.rds"))

# grid <- make_grid(xlims = c(min(locDataset$Long), max(locDataset$Long)),
#                   ylims = c(min(locDataset$Lat), max(locDataset$Lat)),
#                   grid_int = 2)
# grid.sf <- st_as_sf(grid, coords = c(x="x", y="y"), crs = 4326)

#-------------------------------------------------------------------------------
# make grid
#-------------------------------------------------------------------------------
grid <-  st_make_grid(ext, square = T, cellsize = units::set_units(2, "km"))
class(grid)
plot(grid, add = T)
saveRDS(grid, "grid/processing/grid_2km_study_area_5k_buff_ext.rds")

#-------------------------------------------------------------------------------
# assign grid id's
#-------------------------------------------------------------------------------
grid.sf <- st_sf(grid.id = seq_along(grid), geometry = grid) %>% st_as_sf()
class(grid.sf)

#-------------------------------------------------------------------------------
# get grid centroids
#-------------------------------------------------------------------------------
grid.sf.cent <- st_centroid(grid.sf) %>% select(grid.id)
# plot(grid.sf.cent, add = T, col = "blue")

#-------------------------------------------------------------------------------
# get x and y into grid (km)
#-------------------------------------------------------------------------------
grid.sf %<>% dplyr::mutate(x = sf::st_coordinates(grid.sf.cent)[,"X"]/1000,
                           y = sf::st_coordinates(grid.sf.cent)[,"Y"]/1000)
saveRDS(grid.sf.cent, "grid/processing/grid_2km_study_area_5k_buff_extent_cent.rds")

#-------------------------------------------------------------------------------
# crop to study area
#-------------------------------------------------------------------------------
# st_crop() crops to whole extent (box)
# st_intersection : cells end up clipped to study area, so not all 2x2 - get full cells, then crop cells desired (ie. less than 0.5 km2)
grid.study <- grid.sf %>% st_intersection(ext)
saveRDS(grid.study, "grid/processing/grid.study.RDS")

# crop out land
grid.crop <- grid.study %>% st_difference(land.crop) %>%
  mutate(cell.area.km2 = units::drop_units(st_area(geometry))/1000000)
# class(grid.crop)

ggplot() +
  geom_sf(data = ext, colour = "yellow", fill = "yellow", alpha = 0.3) +
  # geom_sf(data = grid, colour = "red", fill = NA) 
  geom_sf(data = grid.sf, colour = "blue", fill = NA, alpha = 0.3) +
  geom_sf(data = grid.study, colour = "black", fill = NA, alpha = 0.3) +
  geom_sf(data = grid.crop, colour = "red", fill = NA, alpha = 0.3)

saveRDS(grid.crop, "grid/processing/grid.crop.rds")
# grid.crop <- readRDS("grid/processing/grid.crop.rds")
