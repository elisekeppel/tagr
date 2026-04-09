# rm(list = ls(all = T))
dir <- "C:/users/keppele/documents/cemore/analysis/ship_strike"
source(file.path(dir, "R/0_Setup.R"))

# load data 

#-------------------------------------------------------------------------------
# LOAD COASTLINE
#-------------------------------------------------------------------------------
# coast <- read_sf("C:/users/keppele/documents/cemore/analysis/cemore_sdm/shapefiles/BC_AK_WA_union_polygon.shp") # incl WA AK
# coast.lr <- read_sf("C:/users/keppele/documents/cemore/analysis/cemore_sdm/shapefiles/BC_coast_UTM9.shp") # not cropped
coast.lr.crop <- read_sf("C:/users/keppele/documents/cemore/analysis/cemore_sdm/shapefiles/coast_lr.shp") # cropped to study area
coast.hr <- read_sf("C:/users/keppele/documents/cemore/analysis/cemore_sdm/shapefiles/coast_hr.shp") # hr
# coast.hr.union <- st_union(st_geometry(coast.hr), by_feature = FALSE)

study.area <- readRDS(file.path(dir, "data/spatial", paste0("study.area", ".rds")))
# study.area5 <- readRDS(file.path(dir, "data/spatial", paste0("study.area5", ".rds")))
# ext <- readRDS(file.path(dir, "data/spatial", paste0("ext", ".rds"))) # to create coords.ext
# coord.ext <- coord_sf(xlim = ext[1:2], ylim = ext[3:4], crs = 3005)

# coord.ext <- readRDS(file.path(dir, paste0("data/spatial/cemore.surveys.coord.ext", ".rds")))
coord.tag.ext <- readRDS(file.path(dir, paste0("data/spatial/cemore.tag.coord.ext", ".rds")))
# total_ext <- readRDS(file.path(dir, paste0("data/spatial/total_ext", ".rds")))

# tss <- st_read(dsn = "C:/Users/KeppelE/Documents/CeMoRe/Analysis/cemore_analysis/shapefiles", "SBC_TSS_SIMPLE") %>% st_transform(crs=3156)
gg.opts <- theme(
  panel.background = element_blank()
)

#-------------------------------------------------------------------------------
# load tag data 
#-------------------------------------------------------------------------------
# downloaded from Lisa's onenote data folder:
# https://can01.safelinks.protection.outlook.com/?url=https%3A%2F%2F1drv.ms%2Ff%2Fc%2F1132f7bdf6ace28a%2FEkEL8oCJecNLqekW8dWmHYgBgORsm1cfKuU3eUWY5Oi_Cw%3Fe%3Do2YfXR&data=05%7C02%7CElise.Keppel%40dfo-mpo.gc.ca%7C7f9c5580e6bd48b5865908dd88e78bc8%7C1594fdaea1d94405915d011467234338%7C0%7C0%7C638817250262024957%7CUnknown%7CTWFpbGZsb3d8eyJFbXB0eU1hcGkiOnRydWUsIlYiOiIwLjAuMDAwMCIsIlAiOiJXaW4zMiIsIkFOIjoiTWFpbCIsIldUIjoyfQ%3D%3D%7C0%7C%7C%7C&sdata=Glw5rHZAyIPG2qS7vDKug0z%2F9fl1Ov%2FNJkXdDu9H6ps%3D&reserved=0
# load("data/dataset1hz.RData")
# load("data/diveDataset_Astro.RData")
# load("data/diveDataset_Feeding.RData")
# load("data/diveDataset.RData")
# load("data/locDataset.RData")
# load("data/lungeDataset.RData")
# load("data/SummaryDataset.RData")

load(file.path(dir, "data/Data_Processed/dataset1hz.RData"))
# load(file.path(dir, "data/Data_Processed/diveDataset_Astro.RData"))
# load(file.path(dir, "data/Data_Processed/diveDataset_Feeding.RData"))
# load(file.path(dir, "data/Data_Processed/diveDataset.RData"))
# load(file.path(dir, "data/Data_Processed/locDataset.RData"))
# load(file.path(dir, "data/Data_Processed/lungeDataset.RData"))
# load(file.path(dir, "data/Data_Processed/SummaryDataset.RData"))
# monthYears <- readRDS(file.path(dir, "data/monthYears2025.rds"))

# From 3a
# locDataset <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDataset", ".rds")))
# locDataset.sf <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDataset", ".rds")))
# locDatasetLines.sf <- readRDS(file.path(dir, "data/processing_locdata", paste0("locDataset", ".rds")))
# locations <- readRDS(file.path(dir, "data/processing_locdata", paste0("locations", ".rds")))
# locations.ss <- readRDS(file.path(dir, "data/processing_locdata", paste0("locations.ss", ".rds")))

# From 3b
# dep.data <- readRDS(file.path(dir, "data/processing_depdata", paste0("dep.data.astro", ".rds"))) # 3176305 x 32
# sum.hr.bins <- readRDS(file.path(dir, "data/processing_depdata", paste0("sum.hr.bins", ".rds")))
# sum.depid <- readRDS(file.path(dir, "data/processing_depdata", paste0("sum.depid", ".rds")))
# sum.depth.hr.bins <- readRDS(file.path(dir, "data/processing_depdata", paste0("sum.depth.hr.bins", ".rds"))) # 1820
# sum.depth.hr.bins.shallow <- readRDS(file.path(dir, "data/processing_depdata", paste0("sum.depth.hr.bins.shallow", ".rds"))) # 1820
# sum.hr.bins.astro <- readRDS(file.path(dir, "data/processing_depdata", paste0("sum.hr.bins.astro", ".rds"))) # 1820
# dep.data.depth.hr.bins <- readRDS(file.path(dir, "data/processing_depdata", paste0("dep.data.depth.hr.bins", ".rds")))
# dep.data.depth.hr.bins.prop <- readRDS(file.path(dir, "data/processing_depdata", paste0("dep.data.depth.hr.bins.prop", ".rds")))

# From 3c
# dep.data.depth.hr.bins.prop.astro <- readRDS(file.path(dir, "data/processing_astro", paste0("dep.data.depth.hr.bins.prop.astro", ".rds"))) # 3 207 165
# sum.depth.hr.bins.shallow.astro <- readRDS(file.path(dir, "data/processing_astro", paste0("sum.depth.hr.bins.shallow.astro", ".rds")))
# sum.data.long <- readRDS(file.path(dir, "data/processing_astro", paste0("sum.data.long", ".rds")))

# From 3d
# locations.new <- readRDS(file.path(dir, "data", paste0("locations.new", ".rds")))
# loc.months <- readRDS(file.path(dir, "data", paste0("loc.months", ".rds"))) # 890x5
# ss.big <- readRDS(file.path(dir, "data", paste0("ss.big.split.lon", ".rds"))) # 3064209 x 59
# ss.sf <-  readRDS(file.path(dir, "data", paste0("ss.sf", ".rds"))) # 39 x 10
# ss <-     readRDS(file.path(dir, "data", paste0("ss.for.plotting", ".rds")))

#########################
# TO PLOT NORTH COAST FOR CM FOR PRESENTATION OCT 3 2-25
# dsm_dir <- "C:/users/keppele/documents/cemore/analysis/cemore_sdm"
# coast          <- sf::read_sf(dsn = file.path(dsm_dir,"shapefiles"), layer = "BC_coast_UTM9", quiet = T)
# # ggplot(coast)+geom_sf()
# coast_hr_large <- sf::read_sf(dsn = file.path(dsm_dir,"shapefiles"), layer = "BC_AK_WA_union_polygon", quiet = T)
# # coastland <- sf::read_sf(dsn = file.path("C:/users/keppele/documents/ArcGis/basemaps/Coastland"), layer = "CoastLand", quiet = T)
# 
# # get_sf_ext(coast_hr_large) # has a little more resolution along coastline
# # 
# loc_sf <- locDataset %>% 
#   filter(Long < -130) %>%
#   st_as_sf(coords = c("Long", "Lat"), crs = 4326) %>% 
#   st_transform(crs = 3005)
# # loc_ext <- get_sf_ext(loc_sf)
# 
# # coord_loc <- coord_fr_extent(st_buffer(loc_sf, dist = 100))
# coord_loc <- coord_fr_extent(loc_sf, crs = 3005)
# 
# ggplot() +
#   # geom_sf(data=coast_lr, fill="orange") +
#   # geom_sf(data=coastland_crop, fill="blue") +
#   geom_sf(data=coast_hr, fill="black") +
#   # geom_sf(data=loc_ext, fill="purple") +
#   geom_sf(data=loc_sf, colour="blue", alpha=0.5) #+
#   coord_loc 
# 
# ####################
# 
# # create shp for cropping anything to buffered study area extent (just use st_crop(study.area5))
# # create shp for plotting (high res)
# 
# coast_hr <- coast_hr_large %>% # st_transform(4326) %>% 
#   st_crop(st_buffer(loc_sf, dist=20000)) %>% 
#   dplyr::select(geometry) %>% st_union() %>% st_sf() %>% st_union()
# write_sf(coast_hr, "data/spatial/n_coast_hr.shp")
# 
# 
# # create shp for plotting (low res)
# coast_lr <- coast %>% st_transform(3005) %>% 
#   st_crop(st_buffer(loc_sf, dist=20000)) #%>%
# # select(geometry)  %>%
# # st_union() %>% st_sf()
# write_sf(coast_lr, "data/spatial/n_coast_lr.shp")

# # 3b.R
# # 0a. # 3176530 raw deployment data from 1 hz dataset
# dep.data <- readRDS(file.path("data/processing", paste0("dep.data", ".rds"))) 
# # 0b.
# dep.data.astro <- readRDS(file.path("data/processing", paste0("dep.data.astro", ".rds")))
# 
# # 2 # loc data joined and astro data found with find_astro()
# dep.data.astro <- readRDS(file.path("data/processing", paste0("dep.data.astro", ".rds"))) 
# # 40 tag dep summary
# sum.depid <- readRDS(file.path("data/processing", paste0("sum.depid", ".rds"))) 
# sum.dep.data.hr.bins <- readRDS(file.path("data/processing", paste0("sum.dep.data.hr.bins", ".rds"))) # 922 Summarise time in each continuous hr_bin sequence in each deployment
# 
# # Add up the times within the shallow depth (and deeper than it) for each hr_bin in each deployment
# sum.depth.bins.hrs <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.bins.hrs", ".rds"))) # 1840 (931 of just shallow)
# 
# # 3b. Roll up total time within the shallow depth (and deeper than it) for each deployment
# sum.depth.bins.hrs.depid <- readRDS(file.path(dir, "data/processing", paste0("sum.depth.bins.hrs.depid", ".rds")))


