# Feb 3, 2026
# This is 2 files from pacea:
# - raw-data/roms/roms-data-interpolation-full-to-2024.R
# - R/point2rast_interpolation.R
# 
# Feb 4, 2026
# - last week was able to step through this code and process all avail data (not current speed)
# with the output being just the cemore study area
# - currently trying to export to cemore predgrid instead of to pacea grid, but may 
# have to find a way to transfer to cemore grid after the fact
# - so far, tried using cemore study area and cemore predgrid with terra:raster and didn't work
# - using cemore predgrid centroid with terra:raster gave a grid output that was offset by 1 km in each direction
# - will try creating raster with centroid points going to a corner instead or creating points that aren't centered first
# - else will just interpolate after the fact (may be useful for other data coming from rasters anyways)
# - maybe could use how I got data from dem to our grid?
# or try using terra::interpolate (as was used within pacea aswell)


# Interpolating the data for the full BCCM grid, not just inshore_poly and
# offshore_poly. ...-full-to-2024.r is including the updated model outputs to
# the end of 2024 from Angelica.

# Copying roms-data-interpolation-full.R to then edit, based on
#  hotssea-data-interpolation.R in which worked out the parallel stuff.

# From Angelica's email (5/11/2025):


## There are 8 files:  6 are similar to the ones I sent you before and the 2 other have surface and bottom velocities, as we discussed.
## bcc42_era5glo12r6_mon1993to2024_avg0to40m_TSOpH.nc has average values in the upper 40 m.
## bcc42_era5glo12r6_mon1993to2024_avg40to100m_TSOpH.nc has average values from 40 to 100 m.
## bcc42_era5glo12r6_mon1993to2024_avg100mtoBot_TSOpH.nc has average values below 100 m
## bcc42_era5glo12r6_mon1993to2024_surTSOpH.nc has the same surface values as before
## bcc42_era5glo12r6_mon1993to2024_botTSOpH.nc has the same bottom values as before
## bcc42_era5glo12r6_mon1993to2024_zInt_PT.nc has depth-integrated values of
##  primary production as before but, for phytoplankton I replaced the
##  depth-integrated values with the average value in the upper layer which I
##  think it is more meaningful and easy to compare to observations

## The other 2 files:
## bcc42_era5glo12r6_mon1993to2024_surVel and bcc42_era5glo12r6_mon1993to2024_botVel have the surface and bottom velocities, respectively.

## The TSOpH files have the following variable names are: temp (=temperature in oC), salt (=salinity), Oxygen (=dissolved oxygen in mmol-oxygen m-3), and pH values.
## The PT file has two variables: total phytoplankton biomass (phytoplankton in mmol-nitrogen m-3), and PTproduction (total primary production in gC m-2 d-1)
## The Vel files have the u (=x component of velocity in m/s), v(=y component of
##   velocity in m/s) and angle (=grid angle of rotation from east to y in
##   radians). Note: if you prefer to include the u_northward and v_eastward, you
##   will need to rotate the values using the angle.
## In addition all files have the following variables: lat_rho and lon_rho (the
##   latitude and longitude of the center of the model grid), mask_rho (a mask for
##   model grids that are on land=0 and ocean=1), and ocean_time (time in days
##   since 1-Jan-1970)
## This time, I did not masked any region of the model but, instead I am
##   including the mask file that I used previously, which mask the areas where
##   the model is questionable due to the relatively coarse resolution (nearshore
##   regions, SoG, JdF and inlets). Although, I think it is important to let users
##   know that the model output is likely garbage in inlets and nearshore areas,
##   depending on the application, users might want to include some region of the
##   SoG and JdF, which are less of a problem. They could also decide to use all
##   regions despite the warning.


# Below is from -full.R, need to adapt for full-to-2024.

# Run with option <- 1 then option <- 2.
# 1/11/24 overnight:
# Full option 1 took 10 hours to do all 20 files. Using 6 cores. pH files all
# got made last, but each depth range is its own file (so pH should have got
# made with the others), so I'm thinking memory got too full and those got
# reserved to the end. So if do again maybe just do 4 cores. CPUE was maxed out,
# and memory still 12Gb used after it finished (I thought things were cleaned
# up). Ah, each R session is still open, I forget to add the closing parallel thing.
# Full option 2:
# Only two files, think took about 2 hours each. Not sure why not parallel though.

# From hotssea-data-interpolation.R, think these ideas still hold, but sticking
# with filename stuff that Travis did for first bccm variables.
# Filenames that we save to (as .rds in pacea-data/data-bccm-full/) do need to match what we're calling them in pacea, but can have
#  version number at the end.

# To clarify, there are:
#  - .nc files as saved by Angelica. Have more than one variable in them
# (unlike hotssea). Greig.
#  - .rds files that get saved to pacea-data/data-bccm-full/ with filename <object_name>-01.rds for
#       version number.
#  - <object_name> when loaded from pacea-data/data-bccm-full and loaded into R using
#   <object_name>()
#  - object names must then be added to bccm_data_full for download functions TODO

library(devtools)
library(dplyr)
library(terra)
library(gstat)
library(sf)
library(stars)
library(ncdf4)
library(ggplot2)
library(concaveman)
library(parallel)
library(foreach)

sf_use_s2(FALSE)  # remove spherical geometry (s2) for sf operations

# load pacea
load_all()

# Set up parallel cluster (from https://www.blasbenito.com/post/02_parallelizing_loops_with_r/)

num_cores <- parallel::detectCores() - 2   # Think memory might get limited if
# do too many
# Create the cluster
my_cluster <- parallel::makeCluster(
  num_cores,
  type = "PSOCK")

my_cluster

# Register it to be used by %dopar%
doParallel::registerDoParallel(cl = my_cluster)

# Set up directories

pacea_dir <- here::here()   # Will give local pacea/
# pacea_data_dir <- paste0("../pacea-data/data-bccm-full/")  # Where to save .rds
pacea_data_dir <- paste0("pacea-data/data-bccm-full/")  # Where to save .rds # EK edit
# files. Then uploading to Zenodo, not
# commiting those to GitHub.

# TODO add in mkdir if it's not already there.

#####
# START - load data to environment

# transform bc_coast
tbc <- bc_coast

# convert to multilinestring
tbc.line <- st_cast(tbc, "MULTILINESTRING")

#####
# PARAMETERS


# bccm raw data folder
raw_dir <-"bccm-output-to-2024"

# Do OPTION 1 or 2 or 3. Then re-run.
# option 1 = temp, sal, oxygen, ph
# option 2 = phytoplankton
# option 3 = velocity
option <- 2

# OPTION 1 FOR LOOPING THROUGH VARIABLES FOR EACH DEPTH
# loop variables
if(option == 1){
  
  nc_filenames <- list.files(paste0(pacea_dir,
                                    "/data-raw/roms/bccm-raw-data/", raw_dir, "/"),
                             # pattern = "TSOpH.nc") # EK edit
                             pattern = "TSOpH")
  
  jvars <- c("temp", "salt", "Oxygen", "pH")
  
  # index table
  vars_fullname <- c("temperature", "salinity", "oxygen", "pH")
  vars_units <- c("Temperature (\u00B0C)",
                  "Salinity (ppt)",
                  "Dissolved oxygen content (mmol-oxygen m^-3)",
                  "pH")
  jvars_table <- cbind(jvars, vars_fullname, vars_units)
}

# OPTION 2 FOR LOOPING THROUGH ONLY SURFACE VARIABLES (PRIMARY PRODUCTION)
# loop variables
if(option == 2){
  nc_filenames <- list.files(paste0(pacea_dir,
                                    "/data-raw/roms/bccm-raw-data/", raw_dir, "/"),
                             pattern = "zInt_PT_v2.nc")
  jvars <- c("phytoplankton", "PTproduction")
  
  # index table
  vars_fullname <- c("phytoplankton", "primaryproduction")
  vars_units <- c("Phytoplankton (mmol-nitrogen m^-2)",
                  "Total primary production (gC m^-2 d^-1)")
  jvars_table <- cbind(jvars, vars_fullname, vars_units)
}

# OPTION 3 FOR VELOCITY (CURRENTS)
# loop variables
if(option == 3){
  nc_filenames <- list.files(paste0(pacea_dir,
                                    "/data-raw/roms/bccm-raw-data/", raw_dir, "/"),
                             pattern = "Vel.nc")
  jvars <- c("angle", "u", "v")
  
  # index table
  vars_fullname <- c("angle", "u_currentvelocity", "v_currentvelocity")
  vars_units <- c("Angle rotation (radians)", "Eastward Current velocity (m/s)", "Northward Current velocity (m/s)")
  jvars_table <- cbind(jvars, vars_fullname, vars_units)
}



# function argument
llnames <- c("x", "y")
nmax <- 4

# column names. See hotssea-data-interpolation.R for automated version (if
# there's a time_counter in the .nc file).
# EK edit:
# cnames <- paste(rep(1993:2024, each=12), 1:12, sep="_")
cnames <- paste(rep(2020:2024, each=12), 1:12, sep="_")

# version of data update
version <- "01"

# processing times output
proctimes <- vector()

# surface mask layer EK edit:
# snc_dat <- nc_open(paste0(pacea_dir,
#                           "/data-raw/roms/bccm-raw-data/", raw_dir, 
#                           # "/bcc42_era5glo12r6_mon1993to2024_surTSOpH.nc")) # EK edit
#                           "/bcc42_era5glo12r6_mon1993to2024_surTSOpH_v3.nc"))
# snc_lon <- as.vector(ncvar_get(snc_dat, "lon_rho"))
# snc_lat <- as.vector(ncvar_get(snc_dat, "lat_rho"))
# svar <- as.vector(ncvar_get(snc_dat, "temp", count = c(-1, -1, 1)))
# 
# sdat <- data.frame(x = snc_lon, y = snc_lat, value = svar) %>%
#   st_as_sf(coords = c("x", "y"), crs = "EPSG:4326") %>%
#   st_transform(crs = "EPSG:3005")
# 
# sroms_cave <- sdat %>%
#   na.omit() %>%
#   concaveman::concaveman()
# sroms_buff <- sdat %>%
#   na.omit() %>%
#   st_geometry() %>%
#   st_buffer(dist = 2000) %>%
#   st_union() %>%
#   st_as_sf()
# 
# nc_close(snc_dat)
# rm(snc_dat, snc_lon, snc_lat, svar, sdat)
# END parameters
#####
i <- 1
# Loop through all files, saving to an .rds (so nothing output from each loop)
# foreach(i = 1:length(nc_filenames)) %dopar% {
this_filename <- nc_filenames[i]

# devtools::load_all()                 # Else get error in not finding %>%

nc_dat <- ncdf4::nc_open(paste0(pacea_dir,
                                "/data-raw/roms/bccm-raw-data/", raw_dir, "/",
                                this_filename))

# load lon-lat and mask layers from netcdf
nc_lon <- as.vector(ncdf4::ncvar_get(nc_dat, "lon_rho"))
nc_lat <- as.vector(ncdf4::ncvar_get(nc_dat, "lat_rho"))

# depth from file name
if(substr(this_filename, 33, 35) %in% c("bot", "sur")){
  ti <- substr(this_filename, 33, 35)
  if(ti == "bot") {ti <- "bottom"} else {ti <- "surface"}
} else {
  ti <- strsplit(substr(this_filename, 33, nchar(this_filename)), "_")[[1]][1]
}

for(j in jvars) {
  j <- jvars[1]
  start <- Sys.time()
  
  nc_var <- ncdf4::ncvar_get(nc_dat, j)
  nc_varmat <- apply(nc_var, 3, c)
  
  # put sst into dataframe and sf object
  dat <- data.frame(x = nc_lon, y = nc_lat) %>% cbind(nc_varmat) # EK edit: 96760 x 386
  # dat <- dat[,c(1,2, 327:387)]
  dat <- dat[,c(1,2, 375:386)] # just x, y, and 12 months in 2024
  # ll <- predgrid.full.cell %>% 
  #   select(-c(x, y)) %>%
  #   st_transform(4326)
  # ll %<>% mutate(x = st_coordinates(suppressWarnings(st_centroid(ll)))[,1],
  #                y = st_coordinates(suppressWarnings(st_centroid(ll)))[,2]) %>%
  #   st_drop_geometry() %>% 
  #   summarise(minx = min(x), maxx = max(x), miny = min(y), maxy = max(y))
  # dat %<>% filter(x>ll$minx, x<ll$maxx, y>ll$miny, y<ll$maxy)
  dat_sf <- sf::st_as_sf(dat,
                         coords = c("x", "y"),
                         crs = "EPSG:4326", remove = F) # EK edit
  # plot(dat_sf)
  tdat_sf <- sf::st_transform(dat_sf, crs = "EPSG: 3005") # 96760 x 15
  my.dir <- "C:/users/keppele/documents/cemore/analysis/cemore_sdm"
  study.area5 <- sf::read_sf(file.path(my.dir,"shapefiles/study.area5.shp")) # cemore study area plus 5 km buffer cropped out land
  tdat_sf <- tdat_sf[study.area5,] # 894
  # temp <- predgrid.full.cell %>% st_union()%>% st_sf()
  # tdat_sf <- tdat_sf[temp,] # 632
  
  # EK edit:
  # if(any(is.na(tdat_sf))) {tdat_sf <- tdat_sf[,1:375]}
  # sum(is.na(tdat_sf))
  # 12 * (2024-1993+1) + 3 == ncol(tdat_sf) # 12 months * count of years in dataset should equal the number of columns + 3 for geometry, x and y columns
  # 12 + 3 == ncol(tdat_sf) # 12 months * count of years in dataset should equal the number of columns + 3 for geometry, x and y columns
  # colSums(is.na(tdat_sf)) # all seem to have the same number of na's (except none in geometry column)
  # rowSums(is.na(tdat_sf)) # just certain rows
  # plot(tdat_sf[which(!rowSums(is.na(tdat_sf))==0),]$geometry) # looks like land
  # plot(tdat_sf[which(rowSums(is.na(tdat_sf))==0),]$geometry) # everything but land
  # so the empty values are just all the land values, so remove them
  tdat_sf <- tdat_sf[which(rowSums(is.na(tdat_sf))==0),] # 75243 x 385 (or 735 if already cropped to study area x 385)
  # create polygon for cropping ROMS data
  # EK edit: crop down to cemore study area first
  # study.area <- read_sf(file.path(my.dir,"shapefiles/study.area.shp"))  # 5025 km^2
  # coast_lr <- sf::read_sf(file.path(my.dir,"shapefiles/coast_lr.shp")) # 
  
  # predgrid.full.cell <- readRDS("C:/users/keppele/documents/cemore/analysis/ship_strike/grid/processing/predgrid.full.cells.rds")
  # predgrid.full.cell.crop <- readRDS("C:/users/keppele/documents/cemore/analysis/ship_strike/grid/processing/predgrid.full.cell.crop.rds")
  tdat_sf <- tdat_sf[study.area5,] # %>% sf::st_intersection(study.area5) %>% dplyr::select(-FID)
  
  roms_cave <- tdat_sf %>%
    na.omit() %>%
    concaveman::concaveman()
  roms_buff <- tdat_sf %>%
    na.omit() %>%
    sf::st_geometry() %>%
    sf::st_buffer(dist = 2000) %>%
    sf::st_union() %>%
    sf::st_as_sf()
  # EK edit
  # st_crs(roms_buff2)
  # ggplot() + 
  #   geom_sf(data = tdat_sf)
  #   # geom_sf(data = roms_buff) +
  #   geom_sf(data = roms_buff2, colour = "red")
  
  # interpolate data
  # 2 km res
  # output2 <- point2rast(data = tdat_sf, spatobj = inshore_poly, loc = llnames, cellsize = 2000, nnmax = nmax, as = "SpatRast")
  # 6 km res
  # output6 <- point2rast(data = tdat_sf, spatobj = offshore_poly, loc = llnames, cellsize = 6000, nnmax = nmax, as = "SpatRast")
  # 2x2 on full domain
  
  # Took maybe an hour for temp, avg0to40m. Should be the same for any though I
  # think. Think it's doing over the whole grid, even interpolating over land. For
  # which there isn't tons. 200,000 cellsize took about 4 mins for each
  # complete file.
  # EK edit:
  # ggplot()+geom_sf(data = coast_lr)+ geom_sf(data = bccm_hotssea_poly, colour = "blue", fill =NA)
  # output2_full <- point2rast(
  data = tdat_sf
  # spatobj = bccm_hotssea_poly,
  spatobj = study.area5 # EK edit: use my shp
  loc = llnames
  # cellsize = 2000,
  nnmax = nmax
  as = "SpatRast"
  
  ############################################################################
  ############################################################################
  
  # point2rast <- function(data, spatobj, 
  # loc = c("x", "y")
  # , cellsize, nnmax = 4, 
  # as = c("SpatRast","SpatVect")) {
  
  requireNamespace("methods", quietly = TRUE)
  requireNamespace("terra", quietly = TRUE)
  requireNamespace("gstat", quietly = TRUE)
  requireNamespace("sf", quietly = TRUE)
  requireNamespace("stats", quietly = TRUE)
  
  stopifnot("must provide cellsize value" = exists("cellsize"))
  stopifnot("must specify valid value for 'as'" = as %in% c("SpatRast", "SpatVect"))
  
  if(!any(sapply(c("sf", "Spatial"), function(cl) methods::is(data, cl)))) {
    
    data <- as.data.frame(data)
    
    if(!length(dim(loc))){
      
      stopifnot("loc vector must of be of length==2 " = length(loc)==2)
      stopifnot("loc names not found in data" = loc %in% names(data))
      
      coords <- setNames(as.data.frame(data[, loc]), c("x", "y"))
      
      tdat <- as.data.frame(data[, -which(colnames(data) %in% loc), drop = FALSE])
      
    } else { 
      
      stopifnot("loc data must be a matrix or dataframe of two columns" = 
                  length(dim(loc)) == 2 & dim(loc)[2] == 2)
      stopifnot("loc data is not of equal length to data" = nrow(data) == nrow(loc))
      
      coords <- setNames(as.data.frame(loc), c("x", "y"))
      
      tdat <- as.data.frame(data[, !colnames(data) %in% colnames(loc), drop = FALSE])
      
    }
  }
  
  if(methods::is(data, "Spatial")) {
    coords <- setNames(as.data.frame(data)[,c("coords.x1", "coords.x2")], c("x", "y"))
    tdat <- as.data.frame(data)[, names(data), drop = FALSE]    
  }
  
  if(methods::is(data, "sf")) {
    coords <- setNames(as.data.frame(matrix(unlist(data$geometry), ncol=2, byrow = TRUE)), c("x", "y"))
    tdat <- as.data.frame(data)[, -which(names(data) == "geometry"), drop = FALSE]
  }
  
  tbb <- terra::ext(spatobj)
  if(!any(coords$x >= tbb$xmin & coords$x <= tbb$xmax & 
          coords$y >= tbb$ymin & coords$y <= tbb$ymax)) {
    warning("'loc' coordinates within spatobj extent = 0; check crs or extent of spatobj")
  }
  
  terror <- try(terra::crs(spatobj), silent = TRUE)
  # EK edit:
  # if("try-error" %in% class(terror)) {
  #   r <- terra::rast(terra::ext(spatobj), res = c(cellsize))
  # } else {
  #   r <- terra::rast(terra::ext(spatobj), res = c(cellsize), crs = terra::crs(spatobj))
  # }
  predgrid.full.cell <- readRDS("C:/users/keppele/documents/cemore/analysis/ship_strike/grid/processing/predgrid.full.cells.rds")
  temp <- rast(vect(predgrid.full.cell), res=2000)
  r <- rasterize(vect(predgrid.full.cell), temp, field = "grid.id")
  # need to keep full r
  names(r) # grid.id
  plot(r, colNA = "purple") # plots only study area
  df = as.data.frame(r,  xy = TRUE)
  df = as.data.frame(r,  xy = TRUE, na.rm = F)
  # ggplot + geom_raster(data = df)#, aes(x, y, fill = grid.id)) # doesn't work for terra raster
  ncell(r) # 5934 (=69*86)
  freq(r, value=NA) # 4454 (+1480 predgrid cells = 5934 full raster cells, so still there)

  grid.ext <- readRDS(paste0("C:/users/keppele/documents/cemore/analysis/ship_strike/grid/processing/grid_study_area_5k_buff_extent", ".rds"))
  temp <- rast(vect(grid.ext), res=2000)
  r <- rasterize(vect(grid.ext), temp, field = "grid.id")
  # need to keep full r
  names(r) # grid.id
  plot(r, colNA = "purple") # plots only study area
  df = as.data.frame(r,  xy = TRUE)
  df = as.data.frame(r,  xy = TRUE, na.rm = F)
  # ggplot + geom_raster(data = df)#, aes(x, y, fill = grid.id)) # doesn't work for terra raster
  ncell(r) # 5934 (=69*86)
  freq(r, value=NA) # 4454 (+1480 predgrid cells = 5934 full raster cells, so still there)
  
  # r <- rast(stars::st_rasterize(grid.ext,  cellsize = 2000, crs = terra::crs(grid.ext)))
  # names(r) <- c("grid.id", "x", "y")
  # plot(r)
  # ncell(r)
  # sum(is.na(r))
  
  nn.pred <- apply(tdat, 2, FUN = nnfit, r=r, loc=loc, coords=coords, nnmax=nnmax) # 94276
  xyz <- cbind(as.data.frame(suppressWarnings(terra::crds(r, na.rm=F))), nn.pred) # 6734 x 16
  
  if(as[1]=="SpatRast"){
    spat <- terra::rast(xyz, type="xyz", crs = terra::crs(r))
  } 
  if(as[1]=="SpatVect"){
    spat <- terra::vect(xyz, geom = c("x", "y"), crs = terra::crs(r))
  } 
  
  return(spat)
}

#' nearest neighbour fit function
#' @noRd
nnfit <- function(x, r, loc, coords, nnmax) {
  
  requireNamespace("stats", quietly = TRUE)
  
  xdat <- stats::na.omit(data.frame(xvar = as.vector(x), coords))
  
  f <- paste0("xvar", " ~ 1")
  lf <- paste0("~", paste(loc, collapse = "+"))
  
  gs <- gstat::gstat(formula = xvar~1, locations = ~x+y, data = xdat, nmax = nnmax, set=list(idp = 0))
  nn <- terra::interpolate(r, gs, debug.level=0, na.rm=F)
  return(as.vector(nn$var1.pred))
}

############################################################################
## > output2_full # EK edit
## class       : SpatRaster 
## size        : 72, 90, 376  (nrow, ncol, nlyr)
## resolution  : 2003.987, 2006.716  (x, y)
## extent      : 1053320, 1233679, 348180.9, 492664.5  (xmin, xmax, ymin, ymax)
## coord. ref. : NAD83 / BC Albers (EPSG:3005) 
## source(s)   : memory
## names       :       X1,       X2,       X3,       X4,       X5,        X6, ... 
## min values  : 7.287822, 7.351166, 7.691576, 8.253960,  8.73727,  8.865899, ... 
## max values  : 8.657502, 8.337342, 8.832045, 9.352756, 10.59558, 11.447405, ... 

## > output2_full
## class       : SpatRaster
## dimensions  : 710, 651, 324  (nrow, ncol, nlyr)
## resolution  : 2000, 2000  (x, y)
## extent      : 108882.9, 1410883, -165260, 1254740  (xmin, xmax, ymin, ymax)
## coord. ref. : NAD83 / BC Albers (EPSG:3005)
## source(s)   : memory
## names       :         1,        2,        3,         4,         5,         6, ...
## min values  :  4.572711, 5.013850, 5.028921,  5.877672,  7.549509,  9.270278, ...
## max values  : 10.229637, 9.604419, 9.817786, 10.668157, 12.789614, 13.939012, ...
## > dim(output2_full)
## [1] 710 651 324


# crop out grid cells with polygon masks
#    t2_sf2 <- output2 %>%
#      mask(bccm_eez_poly) %>%
#      mask(inshore_poly) %>%
#     stars::st_as_stars() %>%  ## check here for converting to points (not raster)
#      st_as_sf()

# Quick:
output2_full <- spat
t2_sf2_full <- output2_full %>%
  #      mask(bccm_eez_poly) %>%
  #      mask(inshore_poly) %>%
  stars::st_as_stars() %>%  ## check here for converting to points (not raster)
  sf::st_as_sf() # 6734 * 15


## t2_sf6 <- output6 %>%
##   mask(bccm_eez_poly) %>%
##   mask(offshore_poly) %>%
##   stars::st_as_stars() %>%
##   st_as_sf()

# _full - not sure if need any of this, don't think so
# mask 2k grid with 6k grid, then combine grids
#    t2_sf26a <- t2_sf2[!st_intersects(st_union(t2_sf6), t2_sf2, sparse=FALSE, prepared=TRUE),] %>%
#      rbind(t2_sf2[st_intersects(st_union(t2_sf6), t2_sf2, sparse=FALSE, prepared=TRUE),]) %>%
#      rbind(t2_sf6)



# Still don't understand the reason for four here:
#dim(t2_sf2_full)
#> [1] 462210    325

# 1. use roms_cave TODO change that name plus some of these
mask.predgrid <- predgrid.full.cell %>% st_union()
plot(mask.predgrid)
t2_sf26 <- t2_sf2_full[mask.predgrid,]
plot(t2_sf26[1])

# t2_sf26b <- t2_sf2_full[roms_cave,]
# #> dim(t2_sf26b)
# # > [1] 164454    325
# 
# # 2. use roms_buff to get haida gwaii outline and shore
# t2_sf26 <- t2_sf26b[roms_buff,]
# #dim(t2_sf26b)
# #[1] 161025    325

# # 3. use default surface roms_cave
# t2_sf26b <- t2_sf26b[sroms_cave,]
# # same dim
# # 4. use default surface roms_buff
# t2_sf26 <- t2_sf26b[sroms_buff,]
# same dim

# data should have 41,288 grid cells
# if(nrow(t2_sf26) != 41288){
#   out.msg <- paste0(as.symbol(t2_sf26), " nrows = ", nrow(get(obj_name)),
#                     ". nrows not equal to 13,377,312...wrangle to long format (or somethinig else) failed.")
#   stop(out.msg)
# }

# assign column names as year_month
if(length(t2_sf26) == 60) names(t2_sf26)[1:(ncol(t2_sf26) - 1)] <- cnames[1:(ncol(t2_sf26) - 1)]
if(!length(t2_sf26) == 60) names(t2_sf26)[1:(ncol(t2_sf26) - 1)] <- c(x,y, cnames[1:(ncol(t2_sf26) - 1)])

# covert to long format data - Don't do long format as it is too big
# t3_sf26 <- t2_sf26 %>%
#   tidyr::pivot_longer(cols = !last_col(), cols_vary = "slowest", names_to = "date", values_to = "value")  %>%
#   mutate(year = substr(date, 1, 4),
#          month = substr(date, 6, 7)) %>%
#   dplyr::select(-date) %>%
#   relocate(value, .after = last_col()) %>%
#   relocate(geometry, .after = last_col())

# round to 6 decimal places to reduce file size
# t3_sf26[, "value"] <- t3_sf26$value %>% # for long format
#   round(digits = 6)
t3_sf26 <- t2_sf26 %>%
  sf::st_drop_geometry() %>%
  round(digits = 6) %>%
  sf::st_as_sf(geometry = sf::st_geometry(t2_sf26))

# assign pacea class
class(t3_sf26) <- c("pacea_st", "sf", "tbl_df", "tbl", "data.frame")

# assign units attribute
attr(t3_sf26, "units") <- jvars_table[which(jvars_table[, 1] == j), 3]

attr(t3_sf26, "bccm_full") <- TRUE  # To then use to automatically
# extend the plotting

# name file and write data
tj <- jvars_table[which(jvars_table[, 1] == j), 2]
if(ti == "zInt"){
  obj_name <- paste("bccm", tj, "full", sep = "_")
} else {
  obj_name <- paste("bccm", ti, tj, "full", sep = "_")
}

filename <- paste0(pacea_data_dir,
                   obj_name,
                   "_",
                   version,
                   ".rds")

assign(obj_name, t3_sf26)

# Doesn't actually save as .rds file, but sticking with Travis's
# conventions.

do.call("save", list(as.name(obj_name), file = filename, compress = "xz"))

# filesize is now 150Mb for 1993-2024 (up from 120mb). Ugh. 4x the existing ones., took 2 hours to process (TODO
# close .nc files like Andrea said). sum(is.na(...)) is 0. So efficiently
# saved.

end <- Sys.time()
jtime <- end-start
print(jtime)
names(jtime) <- paste(ti, tj, sep="_")
proctimes <- c(proctimes, jtime)

# remove files
rm(dat, dat_sf, tdat_sf, roms_cave, roms_buff,
   output2, output6, t2_sf2, t2_sf6, t2_sf26,
   output2_full, t2_sf2_full,
   t2_sf26a, t2_sf26b, t3_sf26, nc_var, nc_varmat)
rm(list = obj_name)
gc()
}
ncdf4::nc_close(nc_dat)
}

parallel::stopCluster(cl = my_cluster)
